open Syntax
module T = Types
module C = TransformIR
open Scope
open Terms
open Exhaustive

type definition =
  { parameters : C.id list
  ; locals : (int * C.id list) list ref
  }

type ctx =
  { env : env
  ; level : int
  ; columns : T.row option
  ; missing : C.policy option
  ; definition : definition option
  ; pending : requirement list ref
  ; contextual : C.id list ref
  ; empty : T.presence_var
  ; enclosing : T.presence_var
  }

let same (a : C.id) (b : C.id) = a.stamp = b.stamp

let depends ctx (e : C.expr) =
  match ctx.definition with
  | None -> []
  | Some d ->
    let found = ref [] in
    let add (id : C.id) =
      if not (List.exists (same id) !found) then found := id :: !found
    in
    ignore
      (C.exists
         (fun x ->
            (match x.node with
             | Variable v ->
               List.iter (fun id -> if same id v then add id) d.parameters;
               Option.iter (List.iter add) (List.assoc_opt v.stamp !(d.locals))
             | _ -> ());
            false)
         e);
    List.rev !found
;;

let remember ctx (id : C.id) (value : C.expr) =
  match ctx.definition, depends ctx value with
  | Some d, (_ :: _ as sources) -> d.locals := (id.stamp, sources) :: !(d.locals)
  | _ -> ()
;;

let require ctx (r : requirement) =
  ctx.pending := r :: !(ctx.pending);
  C.Pending r.stamp
;;

let policy_message ?helper reduction =
  let name = Prelude.name (Reduction reduction) in
  (match helper with
   | Some h -> h ^ " reduces a column that can be missing, through " ^ name ^ ". "
   | None -> name ^ " reads a column that can be missing. ")
  ^ "Say what to do with missing values: missing = skip ignores them, missing = keep \
     makes the result missing, missing = error stops the run"
;;

let surely_present level t = T.presence_now (T.parts level t).presence = Some false

let decide_policy level policy reduced =
  C.Decided (if surely_present level reduced then C.Skip else policy)
;;

let reduction_policy ctx span reduction missing (v : C.expr) =
  match missing with
  | Some p -> decide_policy ctx.level p v.typ
  | None ->
    incr ctx.env.supply;
    require
      ctx
      { stamp = !(ctx.env.supply)
      ; reduced = v.typ
      ; depends = depends ctx v
      ; origin = span
      ; reduction
      ; via = None
      }
;;

let policy_of (x : Syntax.expr) =
  match x.form with
  | Name (_, n) when List.mem_assoc n C.policies -> List.assoc n C.policies
  | _ -> fail x.span Invalid_policy "A missing policy is skip, keep or error"
;;

let sources =
  [ "read_csv", "(String) -> Table; reads a CSV file"
  ; "read_tsv", "(String) -> Table; reads a TSV file"
  ; "read_parquet", "(String) -> Table; reads a Parquet file"
  ; "load", "(contract table) -> Table; reads a table declared in a contract"
  ]
;;

let rec substitute names (x : Syntax.expr) =
  match x.form with
  | Name (Bare, n) when List.mem_assoc n names -> List.assoc n names
  | Lambda (params, _) when List.exists (fun p -> List.mem_assoc p names) params -> x
  | _ -> Syntax.map (substitute names) x
;;

let uses_table_verb body =
  let found = ref false in
  let rec visit (x : Syntax.expr) =
    (match x.form with
     | Call ({ form = Name (Bare, n); _ }, _)
       when Verbs.mem n || List.mem_assoc n TransformIR.join_kinds -> found := true
     | _ -> ());
    ignore
      (Syntax.map
         (fun child ->
            visit child;
            child)
         x)
  in
  visit body;
  !found
;;

let rec deep f (e : C.expr) =
  let e = f e in
  let e = C.map (deep f) e in
  match e.node with
  | Table t -> { e with node = Table (deep_table f t) }
  | _ -> e

and deep_table f (t : C.table) =
  let step : C.step -> C.step = function
    | Filter x -> Filter (deep f x)
    | Mutate m -> Mutate { m with value = deep f m.value }
    | Summarize s ->
      Summarize { s with measures = List.map (fun (n, x) -> n, deep f x) s.measures }
    | Arrange keys -> Arrange (List.map (fun (x, d) -> deep f x, d) keys)
    | ( Select _
      | Rename _
      | Take _
      | Distinct _
      | Pivot_longer _
      | Pivot_wider _
      | Assert_key _ ) as s -> s
  in
  let source : C.source =
    match t.source with
    | Join j -> Join { j with left = deep_table f j.left; right = deep_table f j.right }
    | s -> s
  in
  { t with
    source
  ; stages = List.map (fun (s : C.stage) -> { s with step = step s.step }) t.stages
  }
;;

let iter_deep f e =
  ignore
    (deep
       (fun x ->
          f x;
          x)
       e)
;;

let retype copy = deep (fun (e : C.expr) -> { e with typ = copy e.typ })

let discharge decisions =
  deep (fun (e : C.expr) ->
    match e.node with
    | Reduce (r, Pending stamp, x) when List.mem_assoc stamp decisions ->
      { e with node = Reduce (r, List.assoc stamp decisions, x) }
    | _ -> e)
;;

let propagates (id : C.id) body =
  not
    (C.exists
       (fun (x : C.expr) ->
          C.mentions [ id ] x
          &&
          match x.node with
          | Variable _
          | Constant _
          | Unary _
          | Convert _
          | Field _
          | Lift _
          | Let _
          | Apply _ -> false
          | Binary (op, _, _) -> op = And || op = Or
          | Builtin (row, _) -> row = Present || row = Absent
          | _ -> true)
       body)
;;

let rec pattern_ids : C.pattern -> C.id list = function
  | Wildcard | Equals _ | Missing | Between _ -> []
  | Bind id -> [ id ]
  | Named (id, p) -> id :: pattern_ids p
  | Present p -> pattern_ids p
  | Fields fields -> List.map snd fields
  | Tag (_, ps) | Elements ps | Either ps -> List.concat_map pattern_ids ps
;;

let freshen env (e : C.expr) =
  let renamed = Hashtbl.create 8 in
  let bind (id : C.id) =
    if not (Hashtbl.mem renamed id.stamp)
    then Hashtbl.replace renamed id.stamp (fresh_id env id.name)
  in
  iter_deep
    (fun x ->
       match x.node with
       | Lift (bound, _) | Each (bound, _) -> List.iter (fun (id, _) -> bind id) bound
       | Let (id, _, _) -> bind id
       | Lambda (ids, _) -> List.iter bind ids
       | Match (_, arms) ->
         List.iter (fun (a : C.arm) -> List.iter bind (pattern_ids a.pattern)) arms
       | _ -> ())
    e;
  if Hashtbl.length renamed = 0
  then e
  else (
    let id (i : C.id) = Option.value (Hashtbl.find_opt renamed i.stamp) ~default:i in
    let rec pattern : C.pattern -> C.pattern = function
      | (Wildcard | Equals _ | Missing | Between _) as p -> p
      | Bind i -> Bind (id i)
      | Named (i, p) -> Named (id i, pattern p)
      | Present p -> Present (pattern p)
      | Fields fields -> Fields (List.map (fun (n, i) -> n, id i) fields)
      | Tag (t, ps) -> Tag (t, List.map pattern ps)
      | Elements ps -> Elements (List.map pattern ps)
      | Either ps -> Either (List.map pattern ps)
    in
    deep
      (fun (e : C.expr) ->
         let node : C.node =
           match e.node with
           | Variable v -> Variable (id v)
           | Lift (bound, body) -> Lift (List.map (fun (i, x) -> id i, x) bound, body)
           | Each (bound, body) -> Each (List.map (fun (i, x) -> id i, x) bound, body)
           | Let (i, v, body) -> Let (id i, v, body)
           | Lambda (ids, body) -> Lambda (List.map id ids, body)
           | Match (s, arms) ->
             Match
               ( s
               , List.map (fun (a : C.arm) -> { a with pattern = pattern a.pattern }) arms
               )
           | node -> node
         in
         { e with node })
      e)
;;

let is_list t =
  match T.repr t with
  | List _ -> true
  | _ -> false
;;

let list_element t =
  match T.repr t with
  | List e -> e
  | t -> t
;;

let rec static_length (x : C.expr) =
  match x.node with
  | List xs -> Some (List.length xs)
  | Each ((_, first) :: _, _) -> static_length first
  | _ -> None
;;

let each span bound (body : C.expr) =
  (match
     List.sort_uniq compare (List.filter_map (fun (_, x) -> static_length x) bound)
   with
   | [] | [ _ ] -> ()
   | lengths ->
     fail
       span
       Type_mismatch
       (Printf.sprintf
          "Vectors of lengths %s do not combine element by element; Rupam never recycles \
           the shorter one"
          (String.concat " and " (List.map string_of_int lengths))));
  make span (T.List body.typ) (Each (bound, body))
;;

let column_required name (p : parameter) (h : helper) span =
  fail
    span
    Column_required
    (Printf.sprintf
       "%s reduces %s, so it needs a column or a vector, not a single value. %s : %s"
       name
       p.name
       name
       (Scope.signature h))
;;

let single ctx (x : C.expr) =
  let p = parts x.span ctx.level x.typ in
  constrain x.span (fun () -> T.restrict ~at:x.span [ T.Scalar ] p.shape);
  p
;;

let shape_join ctx span shapes = constrain span (fun () -> T.join_shapes ctx.level shapes)
let row_shapes = [ T.Scalar; T.Column ]

let rec shape_of t =
  match T.repr t with
  | T.Shaped (s, _) -> Some s
  | Maybe (_, inner) -> shape_of inner
  | Column _ -> Some (T.known_shape Column)
  | List _ -> Some (T.known_shape Vector)
  | Var _ -> None
  | _ -> Some (T.known_shape Scalar)
;;

let reduction_presence ctx (input : T.parts) =
  let empty = T.fresh_presence ctx.level in
  T.select_presence empty ~by:input.shape ~column:ctx.empty ~other:(T.known_presence true);
  T.join_presence ctx.level [ input.presence; empty ]
;;

let helper_scope copy (h : helper) = copy (T.Maybe (h.empty, T.Bool))
let no_rows = "when there are no rows, and a summarize without by = may see none"

let reduction_in ~present level (e : C.expr) =
  let found = ref None in
  ignore
    (C.exists
       (fun (x : C.expr) ->
          match x.node with
          | Reduce (r, _, input)
            when (not present)
                 || (C.shape input = Columnar && surely_present level input.typ) ->
            found := Some (r, x.span);
            true
          | _ -> false)
       e);
  !found
;;

let reduces_here (r, at) = at, Prelude.name (Reduction r) ^ " reduces here"

let empty_rows span inside =
  Diagnostic.fail
    ~span
    ~related:
      (Option.to_list
         (Option.map reduces_here (List.find_map (reduction_in ~present:false 1) inside)))
    Empty_rows
    ("This needs a value from a reduction, which has none "
     ^ no_rows
     ^ ". Group with by =, or give the reduction a fallback with coalesce")
;;

let close_scope ctx span shape ~inside =
  try
    T.select_presence
      ctx.empty
      ~by:shape
      ~column:(T.known_presence false)
      ~other:ctx.enclosing
  with
  | T.Mismatch -> empty_rows span inside
;;

let enter_helper ctx span copy (h : helper) =
  try T.unify (helper_scope copy h) (T.Maybe (ctx.empty, T.Bool)) with
  | T.Mismatch -> empty_rows span [ h.body ]
;;

let missing_condition ctx (c : C.expr) ~what ~wrap =
  match T.presence_now ctx.empty, reduction_in ~present:true ctx.level c with
  | Some true, Some reduction ->
    Diagnostic.fail
      ~span:c.span
      ~related:[ reduces_here reduction ]
      Empty_rows
      ("This "
       ^ what
       ^ " has no value "
       ^ no_rows
       ^ ". Group with by =, or wrap it in "
       ^ wrap)
  | _ ->
    fail
      c.span
      Optional_condition
      ("This " ^ what ^ " is missing where its inputs are missing. Wrap it in " ^ wrap)
;;

let rec expr ctx (x : Syntax.expr) : C.expr =
  match x.form with
  | Literal _ | Name _ | Last -> node ctx x
  | _ ->
    let inner = { ctx with empty = T.fresh_presence ctx.level; enclosing = ctx.empty } in
    let e = node inner x in
    close_scope
      inner
      x.span
      (Option.value (shape_of e.typ) ~default:(T.known_shape Scalar))
      ~inside:[ e ];
    e

and node ctx (x : Syntax.expr) : C.expr =
  incr ctx.env.elaborated;
  let span = x.span in
  let make = make span in
  let here = expr ctx in
  match x.form with
  | Literal Absent -> make (T.Option (T.fresh ctx.level)) Absent
  | Literal (Int _ as l) ->
    make (T.fresh ~kind:Number ctx.level) (Constant (constant span l))
  | Literal l ->
    let c = constant span l in
    make
      (match c with
       | Float _ -> T.Float
       | Text _ -> T.String
       | Bool _ -> T.Bool
       | Date _ -> T.Date
       | Int _ | Number _ -> T.Int)
      (Constant c)
  | Name (reference, n) -> name ctx span reference n
  | Annotated (inner, a) ->
    let v = here inner in
    let t = annotation ctx.env [] ctx.level a in
    (match T.repr t, T.repr v.typ with
     | Option _, (Option _ | Var _) -> expect span t v.typ
     | Option inner, _ -> expect span inner (T.present v.typ)
     | _ -> expect span t v.typ);
    v
  | Call ({ form = Name (Bare, "Some"); _ }, [ (None, v) ]) ->
    let v = here v in
    { v with typ = T.optional v.typ }
  | Call ({ form = Field ({ form = Name (Bare, m); _ }, f); _ }, args)
    when match List.assoc_opt m ctx.env.names with
         | Some (Module _) -> true
         | _ -> false -> foreign ctx span m f args
  | Call (f, args) -> call ctx span f args
  | Pipe (v, { form = Call (f, args); _ }) -> call ctx span f ((None, v) :: args)
  | Pipe (v, f) -> call ctx span f [ None, v ]
  | Unary (op, v) -> unary ctx span op (here v)
  | Binary (And, a, b) ->
    let a = here a in
    binary ctx span And a (expr (present_after ctx a) b)
  | Binary (op, a, b) -> binary ctx span op (here a) (here b)
  | Chain (first, links) ->
    chain ctx span (here first) (List.map (fun (op, x) -> op, here x) links)
  | If (c, a, b) ->
    let c = here c in
    let pc = parts ~allowed:row_shapes c.span ctx.level c.typ in
    expect c.span T.Bool pc.value;
    let a, b, t = common ctx.level span (expr (present_after ctx c) a) (here b) in
    let pa = parts span ctx.level a.typ
    and pb = parts span ctx.level b.typ in
    let shape = shape_join ctx span [ pc.shape; pa.shape; pb.shape ] in
    close_scope ctx span shape ~inside:[ c; a; b ];
    (try T.set_presence pc.presence false with
     | T.Mismatch ->
       missing_condition
         ctx
         c
         ~what:"condition"
         ~wrap:"coalesce(condition, FALSE) or coalesce(condition, TRUE)");
    make
      (T.assemble
         { shape
         ; presence = T.join_presence ctx.level [ pc.presence; pa.presence; pb.presence ]
         ; value = t
         })
      (If (c, a, b))
  | Member (v, set) ->
    let v = here v
    and set = here set in
    let pv = parts ~allowed:row_shapes span ctx.level v.typ in
    expect span (T.List pv.value) set.typ;
    if ctx.columns <> None
    then (
      match set.node with
      | List _ -> ()
      | _ -> fail set.span Wrong_arguments "%in% needs a list of values");
    make (T.assemble { pv with value = T.Bool }) (Member (v, set))
  | Interpolate pieces -> interpolate ctx span pieces
  | List xs -> list ctx span (List.map here xs)
  | Tuple xs ->
    let xs = List.map here xs in
    make (T.Tuple (List.map (fun (x : C.expr) -> x.typ) xs)) (Tuple xs)
  | Record fields ->
    let names = List.map fst fields in
    if List.length names <> List.length (List.sort_uniq compare names)
    then fail span Duplicate_name "A record repeats a field name";
    let fields = List.map (fun (n, v) -> n, here v) fields in
    make
      (T.Record (T.closed (List.map (fun (n, (v : C.expr)) -> n, v.typ) fields)))
      (Record fields)
  | Field (v, n) ->
    let v = here v in
    let t = T.fresh ctx.level in
    expect span (T.Record { fields = [ n, t ]; rest = Some (T.fresh ctx.level) }) v.typ;
    make t (Field (v, n))
  | Local (n, v, body) ->
    (match ctx.columns with
     | Some _ ->
       let v = here v in
       expr { ctx with env = bind ctx.env n (Inline v) } body
     | None ->
       let v = expr { ctx with level = ctx.level + 1 } v in
       if C.shape v = Columnar
       then expr { ctx with env = bind ctx.env n (Inline v) } body
       else (
         let id = fresh_id ctx.env n in
         remember ctx id v;
         let body =
           expr
             { ctx with
               env = bind ctx.env n (Value { id; scheme = T.generalize ctx.level v.typ })
             }
             body
         in
         make body.typ (Let (id, v, body))))
  | Lambda (params, body) ->
    lambda ctx span params body (List.map (fun _ -> T.fresh ctx.level) params)
  | Match (subject, arms) -> match_ ctx span (here subject) arms
  | Match_present (subject, arms) ->
    let subject = here subject in
    match_ ctx span subject (present_arms span subject arms)
  | Fallback (a, b) -> fallback ctx span (here a) (here b)
  | Sequence r ->
    let a = lower_bound ctx (here r.first) r.first_closed in
    let b = upper_bound ctx (here r.last) r.last_closed in
    make (T.List T.Int) (Sequence (a, b))
  | Index (subject, selection) ->
    let subject = here subject in
    let p = parts subject.span ctx.level subject.typ in
    constrain subject.span (fun () -> T.restrict ~at:subject.span [ T.Vector ] p.shape);
    let element = T.assemble { p with shape = T.known_shape T.Scalar } in
    let bound (x : Syntax.expr) inclusive =
      match x.form with
      | Last -> None
      | _ -> Some (upper_bound ctx (here x) inclusive)
    in
    (match selection with
     | Element { form = Sequence r; _ } ->
       let low =
         match r.first.form with
         | Last -> None
         | _ -> Some (lower_bound ctx (here r.first) r.first_closed)
       in
       make subject.typ (Slice (subject, low, bound r.last r.last_closed))
     | Element { form = Last; _ } -> make element (Element (subject, None))
     | Element i -> make element (Element (subject, Some (position ctx (here i))))
     | From (i, closed) ->
       make subject.typ (Slice (subject, Some (lower_bound ctx (here i) closed), None))
     | Upto (i, inclusive) -> make subject.typ (Slice (subject, None, bound i inclusive)))
  | Last -> fail span Wrong_arguments "end refers to the last position inside x[...]"
  | Tap _ ->
    fail
      span
      Unsupported_feature
      "Inspections like !view() belong to interactive pipelines at the prompt, not to \
       functions or scripts"
  | Range _ -> fail span R_range "`a:b` selects columns. For integers write `a=..=b`"
  | Formula _ ->
    fail
      span
      Unsupported_feature
      "Formulas (y ~ x) are reserved for the model and graphics libraries"

and list ctx span (xs : C.expr list) =
  match xs with
  | [] -> make span (T.List (T.fresh ctx.level)) (List [])
  | first :: rest ->
    let value =
      List.fold_left
        (fun t (x : C.expr) ->
           let _, _, t = common ctx.level x.span { first with typ = t } x in
           t)
        (parts span ctx.level first.typ).value
        rest
    in
    let xs =
      List.map
        (fun (x : C.expr) ->
           match T.repr value, T.repr (parts span ctx.level x.typ).value with
           | Float, Int -> to_float ctx.level x
           | _ -> x)
        xs
    in
    let ps =
      List.map
        (fun (x : C.expr) -> parts ~allowed:[ T.Scalar; Vector ] x.span ctx.level x.typ)
        xs
    in
    let shape = (List.hd ps).shape in
    List.iter
      (fun (p : T.parts) -> constrain span (fun () -> T.merge_shapes shape p.shape))
      ps;
    let presence =
      T.join_presence ctx.level (List.map (fun (p : T.parts) -> p.presence) ps)
    in
    make span (T.List (T.assemble { shape; presence; value })) (List xs)

and name ctx span reference n =
  let make = make span in
  let as_column t = make (T.Column t) (C.Column n) in
  let lexical () =
    match List.assoc_opt n ctx.env.names with
    | Some (Value { id; scheme }) ->
      Some (make (T.instantiate ctx.level scheme) (Variable id))
    | Some (Inline v) -> Some v
    | Some (Table_value { id; table }) ->
      Some
        (make
           (T.Table (T.closed table.schema))
           (Table { table with source = Bound id; stages = [] }))
    | Some (Helper h) when h.shared ->
      Some (make (T.instantiate ctx.level h.scheme) (Variable h.id))
    | Some (Helper h) -> Some (expanded ctx span n h)
    | Some (Constructor { scheme; arity = 0 }) ->
      Some (make (T.instantiate ctx.level scheme) (Construct (n, [])))
    | Some (Table_function _ | Constructor _ | Contract _ | Module _) | None -> None
  in
  let known = Option.fold ~none:[] ~some:T.known ctx.columns in
  match reference, ctx.columns with
  | Column, Some row -> as_column (column ctx.level span row n)
  | Column, None -> fail span Unknown_column ("No table is in scope for $" ^ n)
  | Bare, Some _ when List.mem_assoc n known ->
    (match List.assoc_opt n ctx.env.names with
     | Some (Value _ | Inline _) ->
       fail
         span
         Ambiguous_name
         (n
          ^ " is both a column and a binding. Write $"
          ^ n
          ^ " for the column or ^"
          ^ n
          ^ " for the binding")
     | _ -> as_column (List.assoc n known))
  | (Bare | Lexical), _ ->
    (match lexical (), ctx.columns with
     | Some v, _ -> v
     | None, Some row when reference = Bare && Option.is_some (T.field ctx.level row n) ->
       as_column (Option.get (T.field ctx.level row n))
     | None, _ ->
       (match Prelude.find n with
        | Some b -> make (builtin_type ctx.level b) (Variable { name = n; stamp = 0 })
        | None when List.mem_assoc n ctx.env.names ->
          fail
            span
            Not_a_value
            (n
             ^ " reads its table's columns, so it can be called but not passed as a value"
            )
        | None when List.mem_assoc n Syntax.taps ->
          fail
            span
            Unknown_name
            (Printf.sprintf "Unknown name: %s. Did you mean the inspection !%s()?" n n)
        | None ->
          let columns = List.map fst known in
          let names =
            List.map fst ctx.env.names @ Verbs.names @ List.map fst Prelude.all
          in
          (match closest n (columns @ names) with
           | Some m when List.mem m columns ->
             fail span Unknown_column ("No column named " ^ n ^ did_you_mean (Some m))
           | hint -> fail span Unknown_name ("Unknown name: " ^ n ^ did_you_mean hint))))

and expanded ctx span n (h : helper) =
  let copy = T.instantiation ctx.level h.scheme in
  let params, _ = arrow (copy h.scheme.body) in
  let ids = List.map (fun (p : parameter) -> fresh_id ctx.env p.name) h.parameters in
  let args = List.map2 (fun (id : C.id) t -> make span t (Variable id)) ids params in
  let body : C.expr = instance ctx span n h copy args ~missing:ctx.missing in
  ctx.contextual := ids @ !(ctx.contextual);
  make span (T.Arrow (params, body.typ)) (Lambda (ids, body))

and arrow = function
  | T.Arrow (params, result) -> params, result
  | _ -> invalid_arg "A helper scheme is a function type"

and chain ctx span first links =
  let shared (x : C.expr) =
    match x.node with
    | Constant _ | Variable _ | Column _ -> None, x
    | _ ->
      let id = fresh_id ctx.env "middle" in
      Some (id, x), make x.span x.typ (Variable id)
  in
  let last = List.length links - 1 in
  let bound, links =
    List.mapi (fun i (op, x) -> if i = last then (None, x), op else shared x, op) links
    |> List.map (fun ((binding, x), op) -> binding, (op, x))
    |> List.split
  in
  let _, comparisons =
    List.fold_left
      (fun (left, acc) (op, right) -> right, binary ctx span op left right :: acc)
      (first, [])
      links
  in
  let conjunction =
    match List.rev comparisons with
    | [] -> assert false
    | c :: rest -> List.fold_left (fun a b -> binary ctx span And a b) c rest
  in
  List.fold_right
    (fun binding (body : C.expr) ->
       match binding with
       | None -> body
       | Some (id, value) -> make span body.typ (Let (id, value, body)))
    bound
    conjunction

and established (e : C.expr) =
  match e.node with
  | Builtin (Present, [ ({ node = Column _ | Variable _; _ } as x) ]) -> [ x ]
  | Binary (And, a, b) -> established a @ established b
  | _ -> []

and present_after ctx condition =
  List.fold_left
    (fun ctx (x : C.expr) ->
       match x.node, ctx.columns with
       | Column name, Some row ->
         let fields =
           List.map (fun (n, t) -> n, if n = name then T.present t else t) row.fields
         in
         { ctx with columns = Some { row with fields } }
       | Variable id, _ ->
         let refined = Inline { x with typ = T.present x.typ } in
         { ctx with env = { ctx.env with names = (id.name, refined) :: ctx.env.names } }
       | _ -> ctx)
    ctx
    (established condition)

and unary ctx span op (v : C.expr) =
  let allowed = if op = Negate then T.every else row_shapes in
  let p = parts ~allowed span ctx.level v.typ in
  let value =
    match op with
    | Not ->
      expect span T.Bool p.value;
      T.Bool
    | Negate ->
      expect span (T.fresh ~kind:Number ctx.level) p.value;
      p.value
  in
  make span (T.assemble { p with value }) (Unary (op, v))

and binary ctx span op (a : C.expr) (b : C.expr) =
  let level = ctx.level in
  let allowed = if vector_operator op then T.every else row_shapes in
  let pa = parts ~allowed a.span level a.typ
  and pb = parts ~allowed b.span level b.typ in
  let number t = expect span (T.fresh ~kind:Number level) t in
  let a, b, value =
    match op with
    | Div | Power ->
      number pa.value;
      number pb.value;
      to_float level a, to_float level b, T.Float
    | Approx ->
      number pa.value;
      number pb.value;
      to_float level a, to_float level b, T.Bool
    | (Add | Sub) when T.repr pa.value = Date || T.repr pb.value = Date ->
      let result =
        match op, T.repr pa.value, T.repr pb.value with
        | (Add | Sub), Date, (Duration | Period) -> T.Date
        | Sub, Date, Date -> T.Int
        | _ ->
          fail
            span
            Type_mismatch
            "Dates take + or - with days(), months() or years(), and - with another Date"
      in
      a, b, result
    | (Add | Sub) when List.mem (T.repr pa.value) [ T.Duration; T.Period ] ->
      common ~allowed level span a b
    | _ ->
      let a, b, t = common ~allowed level span a b in
      ( a
      , b
      , (match op with
         | And | Or ->
           expect span T.Bool t;
           T.Bool
         | Equal | Not_equal -> T.Bool
         | Less | Greater | Less_equal | Greater_equal ->
           (match T.repr t with
            | String | Date -> ()
            | _ -> number t);
           T.Bool
         | Add | Sub | Mul | Mod ->
           number t;
           t
         | Div | Power | Approx -> assert false) )
  in
  make
    span
    (T.assemble
       { shape = shape_join ctx span [ pa.shape; pb.shape ]
       ; presence = T.join_presence level [ pa.presence; pb.presence ]
       ; value
       })
    (Binary (op, a, b))

and arguments ctx span callee args =
  let missing =
    match List.assoc_opt (Some (Plain "missing")) args with
    | Some p -> Some (policy_of p)
    | None -> ctx.missing
  in
  ( missing
  , List.filter_map
      (function
        | Some (Plain "missing"), _ -> None
        | None, a -> Some a
        | Some label, _ ->
          fail
            span
            Unknown_option
            (callee ^ " takes no argument named " ^ label_name label))
      args )

and call ctx span (f : Syntax.expr) args =
  let make = make span in
  match f.form with
  | Name (Bare, n) when List.mem_assoc n TransformIR.join_kinds || Verbs.mem n ->
    (match args with
     | (None, input) :: rest -> make (T.fresh ctx.level) (verb ctx span n input rest)
     | _ -> fail span Wrong_arguments (n ^ " needs a table"))
    |> fun e -> retype_table e
  | Name (Bare, (("center" | "scale" | "standardize" | "rescale") as n))
    when not (List.mem_assoc n ctx.env.names) -> expr ctx (transform ctx span n args)
  | Name (Bare, n) when List.mem_assoc n sources ->
    retype_table (make (T.fresh ctx.level) (Table (source ctx span f args)))
  | Name (Bare, n)
    when (not (List.mem_assoc n ctx.env.names)) && Option.is_some (Prelude.find n) ->
    builtin ctx span n (Option.get (Prelude.find n)) args
  | Name (Bare, n) ->
    (match List.assoc_opt n ctx.env.names with
     | Some (Helper h) ->
       let missing, syntax = arguments ctx span n args in
       if List.length syntax <> List.length h.parameters
       then
         fail
           span
           Wrong_arguments
           (Printf.sprintf
              "%s takes %s"
              n
              (Display.count (List.length h.parameters) "argument"));
       let values = List.map (expr ctx) syntax in
       let copy = T.instantiation ctx.level h.scheme in
       let params, result = arrow (copy h.scheme.body) in
       let values =
         List.map2
           (fun (p, param) v -> pass ctx param v ~on_scalar:(column_required n p h))
           (List.combine h.parameters params)
           values
       in
       if h.shared
       then (
         enter_helper ctx span copy h;
         make result (Apply (make (copy h.scheme.body) (Variable h.id), values)))
       else instance ctx span n h copy values ~missing
     | Some (Table_function template) ->
       let _, syntax = arguments ctx span n args in
       if List.length syntax <> List.length template.params
       then
         fail
           span
           Wrong_arguments
           (Printf.sprintf
              "%s takes %s"
              n
              (Display.count (List.length template.params) "argument"));
       let tables = Scope.table_parameters template in
       let deferred, given =
         List.partition
           (fun (p, _) -> not (List.mem p tables))
           (List.combine template.params syntax)
       in
       let aliases = ref [] in
       let rec hygienic (x : Syntax.expr) =
         match x.form with
         | Name (Bare, n) when List.mem_assoc n ctx.env.names ->
           let alias = "\xc2\xb7" ^ n in
           if not (List.mem_assoc alias !aliases)
           then aliases := (alias, List.assoc n ctx.env.names) :: !aliases;
           { x with form = Name (Bare, alias) }
         | _ -> Syntax.map hygienic x
       in
       let deferred = List.map (fun (p, x) -> p, hygienic x) deferred in
       let values = List.map (fun (_, x) -> expr ctx x) given in
       let closure =
         List.fold_left
           (fun env (alias, binding) -> bind env alias binding)
           template.closure
           !aliases
       in
       let env =
         List.fold_left2
           (fun env p v -> bind env p (Inline v))
           closure
           (List.map fst given)
           values
       in
       let missing =
         match closure.missing with
         | Some p -> Some p
         | None ->
           (match List.assoc_opt (Some (Plain "missing")) args with
            | Some p -> Some (policy_of p)
            | None -> ctx.missing)
       in
       expr
         { ctx with
           env
         ; missing
         ; columns = Option.map (fun _ -> T.closed []) ctx.columns
         ; definition = None
         }
         (substitute deferred template.body)
     | Some (Constructor { scheme; arity }) ->
       let values = List.map (fun (_, a) -> expr ctx a) args in
       if List.length values <> arity
       then fail span Wrong_arguments (Printf.sprintf "%s takes %d fields" n arity);
       (match T.instantiate ctx.level scheme with
        | Arrow (params, result) ->
          List.iter2 (fun p (v : C.expr) -> expect v.span p v.typ) params values;
          make result (Construct (n, values))
        | t -> make t (Construct (n, [])))
     | _ ->
       let callee = expr ctx f in
       apply ctx span callee (List.map (fun (_, a) -> expr ctx a) args))
  | _ ->
    let callee = expr ctx f in
    apply ctx span callee (List.map (fun (_, a) -> expr ctx a) args)

and pass
      ctx
      ?(on_scalar =
        fun span ->
          fail
            span
            Column_required
            "This function reduces its argument, so it needs a column or a vector, not a \
             single value")
      param
      (v : C.expr)
  =
  match T.repr param with
  | Var { contents = Unbound { kind = Any; _ } } | Arrow _ ->
    expect v.span param v.typ;
    v
  | _ ->
    let pp = parts v.span ctx.level param
    and pv = parts v.span ctx.level v.typ in
    if T.shape_now pv.shape = Some T.Scalar && not (T.allows pp.shape T.Scalar)
    then on_scalar v.span;
    constrain v.span (fun () -> T.merge_shapes pp.shape pv.shape);
    let v =
      match T.repr pp.value, T.repr pv.value with
      | Float, Int -> to_float ctx.level v
      | _ ->
        expect v.span pp.value pv.value;
        v
    in
    (try T.at_most pv.presence pp.presence with
     | T.Mismatch ->
       fail
         v.span
         Type_mismatch
         (Printf.sprintf
            "Expected %s, found %s"
            (T.display param)
            (T.display (T.optional v.typ))));
    v

and lambda ctx span params body types =
  if List.length params <> List.length types
  then fail span Wrong_arguments "This function takes a different number of arguments";
  let ids = List.map (fresh_id ctx.env) params in
  let env =
    List.fold_left2
      (fun env (p, id) t -> bind env p (Value { id; scheme = T.mono t }))
      ctx.env
      (List.combine params ids)
      types
  in
  let body = expr { ctx with env } body in
  make span (T.Arrow (types, body.typ)) (Lambda (ids, body))

and transform ctx span n args =
  let node form : Syntax.expr = { form; span } in
  let name n = node (Name (Bare, n)) in
  let binary op a b = node (Binary (op, a, b)) in
  let policy = List.filter (fun (label, _) -> label = Some (Plain "missing")) args in
  let x =
    match List.filter (fun (label, _) -> label <> Some (Plain "missing")) args with
    | [ (None, x) ] -> x
    | _ -> fail span Wrong_arguments (n ^ " takes one column or vector and missing =")
  in
  let reduce f = node (Call (name f, (None, x) :: policy)) in
  let numerator, divisor =
    match n with
    | "center" -> [ "·mean", reduce "mean" ], None
    | "scale" -> [ "·sd", reduce "sd" ], Some (name "·sd")
    | "standardize" -> [ "·mean", reduce "mean"; "·sd", reduce "sd" ], Some (name "·sd")
    | _ ->
      ( [ "·min", reduce "min"; "·max", reduce "max" ]
      , Some (binary Sub (name "·max") (name "·min")) )
  in
  let shifted v =
    match n with
    | "scale" -> v
    | "rescale" -> binary Sub v (name "·min")
    | _ -> binary Sub v (name "·mean")
  in
  let value v =
    match divisor with
    | None -> shifted v
    | Some d ->
      node
        (If
           ( node
               (Call
                  ( name "coalesce"
                  , [ None, binary Not_equal d (node (Literal (Float "0.0")))
                    ; None, node (Literal (Bool false))
                    ] ))
           , binary Div (shifted v) d
           , node (Literal Absent) ))
  in
  let bind body =
    List.fold_right (fun (n, e) body -> node (Local (n, e, body))) numerator body
  in
  if ctx.columns <> None
  then bind (value x)
  else
    bind
      (node
         (Call (name "map", [ None, x; None, node (Lambda ([ "·v" ], value (name "·v"))) ])))

and apply ctx span (f : C.expr) values =
  match T.repr f.typ with
  | Arrow (params, result) when List.length params = List.length values ->
    make span result (Apply (f, List.map2 (pass ctx) params values))
  | Arrow (params, _) ->
    fail
      span
      Wrong_arguments
      (Printf.sprintf
         "Expected %s, got %d"
         (Display.count (List.length params) "argument")
         (List.length values))
  | _ ->
    let result = T.fresh ctx.level in
    expect span (T.Arrow (List.map (fun (v : C.expr) -> v.typ) values, result)) f.typ;
    make span result (Apply (f, values))

and instance ctx span name (h : helper) copy values ~missing =
  enter_helper ctx span copy h;
  let decisions =
    List.map
      (fun (r : requirement) ->
         let reduced = copy r.reduced in
         let decision =
           match missing with
           | Some p -> decide_policy ctx.level p reduced
           | None ->
             let sources =
               List.concat_map
                 (fun ((p : parameter), v) ->
                    if List.exists (same p.id) r.depends then depends ctx v else [])
                 (List.combine h.parameters values)
             in
             incr ctx.env.supply;
             require
               ctx
               { stamp = !(ctx.env.supply)
               ; reduced
               ; depends =
                   List.sort_uniq (fun (a : C.id) b -> compare a.stamp b.stamp) sources
               ; origin = r.origin
               ; reduction = r.reduction
               ; via = (if ctx.definition = None then Some (name, span) else None)
               }
         in
         r.stamp, decision)
      h.requirements
  in
  retype copy h.body
  |> freshen ctx.env
  |> C.replace (List.map2 (fun (p : parameter) v -> p.id, v) h.parameters values)
  |> discharge decisions

and lower_bound ctx (x : C.expr) closed =
  let x = position ctx x in
  if closed
  then x
  else make x.span T.Int (Binary (Add, x, make x.span T.Int (Constant (Int 1L))))

and upper_bound ctx (x : C.expr) inclusive =
  let x = position ctx x in
  if inclusive
  then x
  else make x.span T.Int (Binary (Sub, x, make x.span T.Int (Constant (Int 1L))))

and position ctx (x : C.expr) =
  let p = single ctx x in
  expect x.span T.Int p.value;
  (try T.set_presence p.presence false with
   | T.Mismatch -> fail x.span Type_mismatch "Expected Int, found Int?");
  x

and fallback ctx span (v : C.expr) alternative =
  let pv = parts span ctx.level v.typ
  and pa = parts span ctx.level alternative.typ in
  let v, alternative, t = common ctx.level span v alternative in
  make
    span
    (T.assemble
       { shape = shape_join ctx span [ pv.shape; pa.shape ]
       ; presence = pa.presence
       ; value = t
       })
    (Coalesce (v, alternative))

and present_arms span (subject : C.expr) arms =
  if not (T.is_optional subject.typ)
  then arms
  else (
    let absent = { Syntax.form = Literal Absent; span } in
    { Syntax.pattern = Pliteral Absent; guard = None; body = absent }
    :: List.map
         (fun (a : Syntax.arm) -> { a with pattern = Tag ("Some", [ a.pattern ]) })
         arms)

and builtin ctx span n b args =
  let missing, values = arguments ctx span n args in
  let element (xs : C.expr) =
    match T.repr xs.typ with
    | List e -> e
    | _ -> T.fresh ctx.level
  in
  let values =
    match b, values with
    | Row (Map_each | Retain), [ xs; ({ form = Lambda (ps, body); _ } as f) ] ->
      let xs = expr ctx xs in
      [ xs; lambda ctx f.span ps body [ element xs ] ]
    | Row Fold, [ xs; init; ({ form = Lambda (ps, body); _ } as f) ] ->
      let xs = expr ctx xs
      and init = expr ctx init in
      [ xs; init; lambda ctx f.span ps body [ init.typ; element xs ] ]
    | _ -> List.map (expr ctx) values
  in
  match b, values with
  | Prelude.Coalesce, (_ :: _ :: _ as values) ->
    let rec chain = function
      | [ last ] -> last
      | v :: rest -> fallback ctx span v (chain rest)
      | [] -> assert false
    in
    chain values
  | Row row, values ->
    let row, values =
      match row, values with
      | Round, [ _; _ ] -> Prelude.Round_digits, values
      | Floor_month, [ x; { node = Constant (Text unit); _ } ] ->
        ( (match unit with
           | "year" -> Prelude.Floor_year
           | "month" -> Floor_month
           | "week" -> Floor_week
           | _ ->
             fail
               span
               Wrong_arguments
               "floor_date takes unit \"year\", \"month\" or \"week\"")
        , [ x ] )
      | Floor_month, [ _; _ ] ->
        fail span Wrong_arguments "floor_date needs a literal unit"
      | row, _ -> row, values
    in
    let params, result = row_signature ctx.level row in
    if List.length params <> List.length values
    then fail span Wrong_arguments ("Wrong arguments to " ^ n);
    scalar_row ctx span row params result values
  | Reduction Count, [] ->
    if ctx.columns = None then fail span Column_required "n() counts the rows of a table";
    make span T.Int Count
  | Reduction r, [ v ] ->
    let pv =
      try T.parts ~at:span ~allowed:T.collection ctx.level v.typ with
      | T.Shapes (earlier, later) -> shape_failure span earlier later
      | T.Mismatch ->
        fail span Column_required (n ^ " needs a column or a vector, not a single value")
    in
    let policy = reduction_policy ctx span r missing v in
    let v =
      match r, T.repr pv.value with
      | (Sum | Mean), Bool ->
        let constant i = make span T.Int (Constant (Int (Int64.of_int i))) in
        make span (T.assemble { pv with value = T.Int }) (If (v, constant 1, constant 0))
      | _ -> v
    in
    let value = (T.parts ctx.level v.typ).value in
    let one_present t = T.Maybe (reduction_presence ctx pv, t) in
    let v, result =
      match r with
      | Sum | Min | Max ->
        expect span (T.fresh ~kind:Number ctx.level) value;
        v, one_present value
      | Mean | Median -> to_float ctx.level v, one_present T.Float
      | Var | Sd -> to_float ctx.level v, T.Option T.Float
      | Distinct | Count -> v, T.Int
      | First | Last -> v, one_present value
    in
    make span result (Reduce (r, policy, v))
  | _ -> fail span Wrong_arguments ("Wrong arguments to " ^ n)

and scalar_row ctx span row params result values =
  let values =
    match row, values with
    | (Pmin | Pmax), [ a; b ] ->
      let a, b, _ = common ctx.level span a b in
      [ a; b ]
    | _ -> values
  in
  let operands =
    List.map2
      (fun param (v : C.expr) ->
         if elementwise param
         then (
           let pv = parts v.span ctx.level v.typ in
           let v =
             match T.repr (T.present param), T.repr pv.value with
             | Float, Int -> to_float ctx.level v
             | target, _ ->
               expect v.span target pv.value;
               v
           in
           v, Some pv)
         else (
           expect v.span param v.typ;
           v, None))
      params
      values
  in
  let lifted = List.filter_map snd operands in
  let presence =
    match row with
    | Present | Absent -> T.known_presence false
    | _ ->
      T.join_presence
        ctx.level
        (T.known_presence (T.is_optional result)
         :: List.map (fun (p : T.parts) -> p.presence) lifted)
  in
  make
    span
    (T.assemble
       { shape = shape_join ctx span (List.map (fun (p : T.parts) -> p.shape) lifted)
       ; presence
       ; value = T.present (T.resolve result)
       })
    (Builtin (row, List.map fst operands))

and foreign ctx span m f args =
  let values = List.map (fun (_, a) -> expr ctx a) args in
  match m, f, values with
  | "polars", "sqrt", [ v ] ->
    let v = to_float ctx.level v in
    make span v.typ (Foreign ("polars", "sqrt", [ v ]))
  | _ -> fail span Unknown_name (Printf.sprintf "%s has no function %s" m f)

and interpolate ctx span pieces =
  let pieces =
    List.concat_map
      (function
        | Text_piece s -> [ `Fixed s ]
        | Slot { value; format; echo } ->
          let v = expr ctx value in
          let p = parts ~allowed:row_shapes v.span ctx.level v.typ in
          (match T.repr p.value, format with
           | (Int | Float), _ | Var _, None | (Bool | String), None -> ()
           | Var _, Some _ -> expect span (T.fresh ~kind:Number ctx.level) p.value
           | String, Some f
             when not (String.exists (fun c -> String.contains "dfeg%" c) f) -> ()
           | _, Some _ ->
             fail v.span Type_mismatch "A format spec like :.2f applies to numbers"
           | t, None ->
             fail
               v.span
               Type_mismatch
               ("Interpolation shows numbers, text and Bool, not " ^ T.display t));
          Option.to_list (Option.map (fun e -> `Fixed e) echo) @ [ `Shown (v, format, p) ])
      pieces
  in
  let shown =
    List.filter_map
      (function
        | `Shown (_, _, p) -> Some p
        | `Fixed _ -> None)
      pieces
  in
  make
    span
    (T.assemble
       { shape = shape_join ctx span (List.map (fun (p : T.parts) -> p.shape) shown)
       ; presence =
           T.join_presence ctx.level (List.map (fun (p : T.parts) -> p.presence) shown)
       ; value = T.String
       })
    (Text
       (List.map
          (function
            | `Fixed s -> C.Fixed s
            | `Shown (v, format, _) -> C.Shown (v, format))
          pieces))

and match_ ctx span (subject : C.expr) syntax_arms =
  let level = ctx.level in
  let result = T.fresh level in
  let ps = parts ~allowed:row_shapes span level subject.typ in
  let view = T.assemble { ps with shape = T.known_shape T.Scalar } in
  let shaped t = T.Shaped (ps.shape, t) in
  let presence_test t = expect span (T.Option (T.fresh level)) t in
  let rec pattern t = function
    | Syntax.Wildcard -> C.Wildcard, []
    | Bind n ->
      let id = fresh_id ctx.env n in
      C.Bind id, [ n, id, t ]
    | Pas (n, p) ->
      let id = fresh_id ctx.env n in
      let p, vars = pattern t p in
      C.Named (id, p), (n, id, t) :: vars
    | Pliteral Absent ->
      presence_test t;
      C.Missing, []
    | Pliteral l ->
      let c = constant span l in
      let value = (T.parts level t).value in
      (match c with
       | Number _ -> expect span (T.fresh ~kind:Number level) value
       | Float _ -> expect span T.Float value
       | Text _ -> expect span T.String value
       | Bool _ -> expect span T.Bool value
       | Date _ -> expect span T.Date value
       | Int _ -> ());
      C.Equals c, []
    | Prange { low; high } ->
      let value = (T.parts level t).value in
      expect span (T.fresh ~kind:Number level) value;
      List.iter
        (fun (b : Syntax.bound) ->
           match b.value with
           | Syntax.Float _ -> expect span T.Float value
           | _ -> ())
        (Option.to_list low @ Option.to_list high);
      let bound =
        Option.map (fun (b : Syntax.bound) -> constant span b.value, b.closed)
      in
      C.Between (bound low, bound high), []
    | Precord names ->
      let fields = List.map (fun n -> n, T.fresh level) names in
      expect span (T.Record { fields; rest = Some (T.fresh level) }) t;
      let ids = List.map (fun (n, ft) -> n, fresh_id ctx.env n, ft) fields in
      C.Fields (List.map (fun (n, id, _) -> n, id) ids), ids
    | Ptuple ps ->
      let ts = List.map (fun _ -> T.fresh level) ps in
      expect span (T.Tuple ts) t;
      let ps, vars = List.split (List.map2 pattern ts ps) in
      C.Elements ps, List.concat vars
    | Palt [] -> C.Either [], []
    | Palt (first :: rest) ->
      let p, vars = pattern t first in
      let others =
        List.map
          (fun alt ->
             let q, more = pattern t alt in
             if
               List.sort compare (List.map (fun (n, _, _) -> n) more)
               <> List.sort compare (List.map (fun (n, _, _) -> n) vars)
             then fail span Pattern_bindings "Every alternative must bind the same names";
             q)
          rest
      in
      C.Either (p :: others), vars
    | Tag ("Some", [ p ]) ->
      presence_test t;
      let p, vars = pattern (T.present t) p in
      C.Present p, vars
    | Tag ("None", []) ->
      presence_test t;
      C.Missing, []
    | Tag (tag, ps) ->
      let scheme =
        match List.assoc_opt tag ctx.env.names with
        | Some (Constructor { scheme; _ }) -> scheme
        | _ -> fail span Unknown_constructor ("Unknown constructor " ^ tag)
      in
      let fields, variant =
        match T.instantiate level scheme with
        | Arrow (fields, variant) -> fields, variant
        | variant -> [], variant
      in
      if List.length fields <> List.length ps
      then fail span Wrong_arguments (tag ^ " has a different number of fields");
      expect span variant t;
      let ps, vars = List.split (List.map2 pattern fields ps) in
      C.Tag (tag, ps), List.concat vars
  in
  let arms =
    List.map
      (fun (arm : Syntax.arm) ->
         let p, vars = pattern view arm.pattern in
         let names = List.map (fun (n, _, _) -> n) vars in
         if List.length names <> List.length (List.sort_uniq compare names)
         then fail span Pattern_bindings "A pattern binds a name twice";
         let env =
           List.fold_left
             (fun env (n, id, t) -> bind env n (Value { id; scheme = T.mono (shaped t) }))
             ctx.env
             vars
         in
         let inner = { ctx with env } in
         let guard =
           Option.map
             (fun g ->
                let g = expr inner g in
                let pg = parts ~allowed:row_shapes g.span level g.typ in
                expect g.span T.Bool pg.value;
                (try T.set_presence pg.presence false with
                 | T.Mismatch ->
                   missing_condition inner g ~what:"guard" ~wrap:"coalesce(guard, FALSE)");
                g)
             arm.guard
         in
         let body = expr inner arm.body in
         let pb = parts body.span level body.typ in
         expect body.span result pb.value;
         { C.pattern = p; guard; body }, pb)
      syntax_arms
  in
  (match uncovered ctx.env level view syntax_arms with
   | Some p ->
     fail
       span
       Nonexhaustive_match
       ("Non-exhaustive match. Missing case " ^ Format.pattern p)
   | None -> ());
  let bodies = List.map snd arms in
  make
    span
    (T.assemble
       { shape =
           shape_join ctx span (ps.shape :: List.map (fun (p : T.parts) -> p.shape) bodies)
       ; presence =
           T.join_presence level (List.map (fun (p : T.parts) -> p.presence) bodies)
       ; value = result
       })
    (Match (subject, List.map fst arms))

and retype_table (e : C.expr) =
  match e.node with
  | Table t -> { e with typ = T.Table (T.closed t.schema) }
  | _ -> e

and table ctx (x : Syntax.expr) : C.table =
  let e = expr { ctx with columns = None } x in
  match e.node with
  | Table t -> t
  | Variable id ->
    let rest = T.fresh ctx.level in
    (try T.unify e.typ (T.Table { fields = []; rest = Some rest }) with
     | T.Mismatch -> fail x.span Not_a_table ("Expected a table, found " ^ T.display e.typ));
    let row =
      match T.repr e.typ with
      | Table row -> T.resolve_row row
      | _ -> T.closed []
    in
    { source = Bound id
    ; stages = []
    ; schema = row.fields
    ; rest = row.rest
    ; keys = []
    ; order = None
    ; restricted = []
    }
  | _ -> fail x.span Not_a_table ("Expected a table, found " ^ T.display e.typ)

and source ctx span (f : Syntax.expr) args : C.table =
  let directory = ctx.env.directory in
  let plain path =
    if Filename.is_relative path then Filename.concat directory path else path
  in
  match f.form, args with
  | ( Name (_, (("read_csv" | "read_tsv" | "read_parquet") as reader))
    , [ (None, { form = Literal (Text path); _ }) ] ) ->
    let path = plain path in
    let format = Input.format path in
    let expected : Input.format =
      match reader with
      | "read_csv" -> Csv
      | "read_tsv" -> Tsv
      | _ -> Parquet
    in
    if format <> expected
    then fail span Unreadable_input (reader ^ " cannot read " ^ Filename.basename path);
    let columns =
      List.map
        (fun (c : Input.column) ->
           match c.typ with
           | Supported t -> c.name, if c.nullable then T.Option t else t
           | Unsupported other ->
             fail
               span
               Unsupported_column_type
               (Printf.sprintf "Column %s has unsupported type %s" c.name other))
        (Diagnostic.locate span (fun () -> ctx.env.inputs.columns path))
    in
    { source = Read { path; digest = ctx.env.inputs.digest path; format; columns }
    ; stages = []
    ; schema = columns
    ; rest = None
    ; keys = []
    ; order = None
    ; restricted = []
    }
  | Name (_, "load"), [ (None, { form = Field ({ form = Name (Bare, d); _ }, n); _ }) ] ->
    let contract =
      match List.assoc_opt d ctx.env.names with
      | Some (Contract c) -> c
      | _ -> fail span Unknown_name (d ^ " is not a contract")
    in
    let table =
      match List.find_opt (fun (t : Contract.table) -> t.name = n) contract.tables with
      | Some t -> t
      | None -> fail span Unknown_table ("Unknown contracted table " ^ n)
    in
    let path =
      match table.parquet with
      | Some p -> p
      | None ->
        fail span Wrong_arguments ("Contracted table " ^ n ^ " has no Parquet source")
    in
    let physical =
      List.map (fun (c : Input.column) -> c.name, c.typ) (ctx.env.inputs.columns path)
    in
    let columns =
      List.map
        (fun (c : Contract.column) ->
           let t =
             match List.assoc_opt c.name physical with
             | Some (Supported t) -> t
             | Some (Unsupported other) ->
               fail
                 span
                 Unsupported_column_type
                 (Printf.sprintf "Column %s has unsupported type %s" c.name other)
             | None ->
               fail
                 span
                 Unknown_column
                 ("Contract column " ^ c.name ^ " is missing from the file")
           in
           c.name, if c.required then t else T.Option t)
        table.columns
    in
    let flagged f =
      List.filter_map
        (fun (c : Contract.column) -> if f c then Some c.name else None)
        table.columns
    in
    let primary = flagged (fun c -> c.primary) in
    { source =
        Load
          { contract
          ; table
          ; file =
              { path; digest = ctx.env.inputs.digest path; format = Parquet; columns }
          }
    ; stages = []
    ; schema = columns
    ; rest = None
    ; keys =
        (if primary = [] then [] else [ primary ])
        @ List.map (fun n -> [ n ]) (flagged (fun c -> c.unique))
    ; order = None
    ; restricted = flagged (fun c -> c.restricted)
    }
  | _ -> fail span Wrong_arguments "A reader takes one file path"

and verb ctx span name input options : C.node =
  let t = table ctx input in
  Table (Verbs.apply (stage_context ctx) span name t options)

and rows_empty : Verbs.rows -> T.presence_var = function
  | Nonempty -> T.known_presence false
  | Possibly_empty -> T.known_presence true

and stage_context ctx : Verbs.context =
  { expression =
      (fun ?missing ~rows row x ->
        let missing =
          match missing with
          | Some p -> Some p
          | None -> ctx.env.missing
        in
        let empty = rows_empty rows in
        expr { ctx with columns = Some row; missing; empty; enclosing = empty } x)
  ; table = (fun x -> table ctx x)
  ; missing = ctx.env.missing
  ; group_missing = ctx.env.group_missing
  }
;;

let rec lower env (e : C.expr) : C.expr =
  let go = lower env in
  match e.node with
  | Constant _ | Absent | Variable _ | Column _ | Count -> e
  | Table t -> { e with node = Table (lower_table env t) }
  | Binary (op, a, b) ->
    let strict = op <> And && op <> Or in
    let vectors = vector_operator op in
    pointwise
      env
      e
      ~strict
      [ vectors, go a; vectors, go b ]
      (function
        | [ a; b ] -> Binary (op, a, b)
        | _ -> assert false)
  | Unary (op, x) ->
    pointwise
      env
      e
      ~strict:true
      [ op = Negate, go x ]
      (function
        | [ x ] -> Unary (op, x)
        | _ -> assert false)
  | Builtin (row, xs) ->
    let params, _ = row_signature 1 row in
    let flags =
      if List.length params = List.length xs
      then List.map elementwise params
      else List.map (fun _ -> false) xs
    in
    pointwise
      env
      e
      ~strict:(row <> Present && row <> Absent)
      (List.combine flags (List.map go xs))
      (fun xs -> Builtin (row, xs))
  | Member (v, set) ->
    let set = go set in
    pointwise
      env
      e
      ~strict:true
      [ false, go v ]
      (function
        | [ v ] -> Member (v, set)
        | _ -> assert false)
  | Text pieces ->
    let shown =
      List.filter_map
        (function
          | C.Shown (x, _) -> Some (false, go x)
          | Fixed _ -> None)
        pieces
    in
    pointwise env e ~strict:true shown (fun values ->
      let rec rebuild values = function
        | [] -> []
        | C.Fixed s :: rest -> C.Fixed s :: rebuild values rest
        | Shown (_, format) :: rest ->
          (match values with
           | v :: values -> C.Shown (v, format) :: rebuild values rest
           | [] -> assert false)
      in
      Text (rebuild values pieces))
  | Convert x ->
    let x = go x in
    if is_list x.typ
    then pointwise env e ~strict:false [ true, x ] (fun xs -> Convert (List.hd xs))
    else { e with node = Convert x }
  | If (c, a, b) ->
    let c = go c
    and a = go a
    and b = go b in
    if is_list c.typ
    then
      pointwise
        env
        e
        ~strict:false
        [ true, c ]
        (function
          | [ c ] -> If (c, a, b)
          | _ -> assert false)
    else if C.shape c = Columnar
    then (
      let guard selects (x : C.expr) =
        match x.node with
        | Guarded _ -> x
        | _ when C.reduces x -> { x with node = Guarded (selects, x) }
        | _ -> x
      in
      let a = guard c a
      and b = guard (make c.span c.typ (Unary (Not, c))) b in
      let chosen = { e with node = If (c, a, b) } in
      if T.is_optional c.typ
      then (
        let typ = T.optional e.typ in
        make
          e.span
          typ
          (If
             ( make c.span (T.Column T.Bool) (Builtin (Absent, [ c ]))
             , make e.span typ Absent
             , { chosen with typ } )))
      else chosen)
    else
      pointwise
        env
        e
        ~strict:true
        [ false, c ]
        (function
          | [ c ] -> If (c, a, b)
          | _ -> assert false)
  | Match (subject, arms) ->
    let subject = go subject in
    let columnar =
      C.shape subject = Columnar
      ||
      match subject.node with
      | Tuple xs -> List.exists (fun x -> C.shape x = Columnar) xs
      | _ -> false
    in
    if columnar
    then (
      let arms =
        List.map
          (fun (arm : C.arm) ->
             let bound = pattern_values subject arm.pattern in
             { arm with
               guard = Option.map (fun g -> go (C.replace bound g)) arm.guard
             ; body = go (C.replace bound arm.body)
             })
          arms
      in
      decide e.span subject arms e.typ ~columnar)
    else { e with node = Match (subject, C.map_arms go arms) }
  | Apply ({ node = Lambda (ids, body); _ }, args) when List.length ids = List.length args
    ->
    let args = List.map go args in
    go
      (List.fold_right2
         (fun id (arg : C.expr) (body : C.expr) ->
            make e.span body.typ (Let (id, arg, body)))
         ids
         args
         body)
  | Apply (f, args) ->
    let f = go f
    and args = List.map go args in
    (match f.node with
     | Variable id ->
       (match Scope.helper env id with
        | Some h when h.shared -> call_shared env e h f args
        | _ -> { e with node = Apply (f, args) })
     | _ -> { e with node = Apply (f, args) })
  | Let (id, v, body) ->
    let v = go v in
    if C.shape v = Columnar
    then go (C.replace [ id, v ] body)
    else { e with node = Let (id, v, go body) }
  | Reduce (r, d, x) ->
    let x =
      match go x with
      | { node = Convert inner; _ } when is_list inner.typ -> inner
      | x -> x
    in
    if C.shape x = Scalar && not (is_list x.typ)
    then
      fail
        e.span
        Column_required
        (Prelude.name (Reduction r)
         ^ " reduces a single value here, because the expression it reads does not \
            depend on any column");
    { e with node = Reduce (r, d, x) }
  | _ -> C.map go e

and lower_table env (lowered : C.table) =
  let step : C.step -> C.step = function
    | Filter x -> Filter (lower env x)
    | Mutate m -> Mutate { m with value = lower env m.value }
    | Summarize s ->
      Summarize { s with measures = List.map (fun (n, x) -> n, lower env x) s.measures }
    | Arrange keys -> Arrange (List.map (fun (x, d) -> lower env x, d) keys)
    | ( Select _
      | Rename _
      | Take _
      | Distinct _
      | Pivot_longer _
      | Pivot_wider _
      | Assert_key _ ) as s -> s
  in
  let source : C.source =
    match lowered.source with
    | Join j ->
      Join { j with left = lower_table env j.left; right = lower_table env j.right }
    | s -> s
  in
  { lowered with
    source
  ; stages = List.map (fun (s : C.stage) -> { s with step = step s.step }) lowered.stages
  }

and pointwise env (e : C.expr) ~strict operands (build : C.expr list -> C.node) =
  let vectors =
    List.exists (fun (flag, (x : C.expr)) -> flag && is_list x.typ) operands
  in
  let scalar (x : C.expr) = C.shape x = Scalar && not (is_list x.typ) in
  if vectors
  then (
    let bound, elements =
      List.map
        (fun (flag, (x : C.expr)) ->
           if flag && is_list x.typ
           then (
             let id = fresh_id env "element" in
             Some (id, x), (false, make x.span (list_element x.typ) (Variable id)))
           else None, (false, x))
        operands
      |> List.split
    in
    let body = pointwise env { e with typ = list_element e.typ } ~strict elements build in
    { (each e.span (List.filter_map Fun.id bound) body) with typ = e.typ })
  else if
    strict
    && C.shape e = Scalar
    && List.exists (fun (_, (x : C.expr)) -> scalar x && T.is_optional x.typ) operands
  then (
    let bound, values =
      List.map
        (fun (_, (x : C.expr)) ->
           if scalar x && T.is_optional x.typ
           then (
             let id = fresh_id env "v" in
             Some (id, x), make x.span (T.present x.typ) (C.Variable id))
           else None, x)
        operands
      |> List.split
    in
    make
      e.span
      (T.optional e.typ)
      (Lift
         ( List.filter_map Fun.id bound
         , { e with node = build values; typ = T.present e.typ } )))
  else { e with node = build (List.map snd operands) }

and call_shared env (e : C.expr) (h : helper) f args =
  if List.exists (fun x -> C.shape x = Columnar) args
  then (
    let copy = T.instantiation 1 h.scheme in
    let params, _ = arrow (copy h.scheme.body) in
    T.unify (helper_scope copy h) (T.Option T.Bool);
    List.iter2 (fun p (a : C.expr) -> T.unify p a.typ) params args;
    let body =
      retype copy h.body
      |> freshen env
      |> C.replace (List.map2 (fun (p : parameter) a -> p.id, a) h.parameters args)
    in
    iter_deep (fun x -> T.default x.typ) body;
    { (lower env body) with typ = e.typ })
  else (
    let operands =
      List.map2
        (fun (l : lift) (a : C.expr) -> l.over_vectors && is_list a.typ, a)
        h.lifts
        args
    in
    let lifted = List.map (fun (l : lift) -> l.over_absence) h.lifts in
    let apply values = C.Apply (f, values) in
    if List.exists fst operands
    then pointwise env e ~strict:false operands apply
    else if
      List.exists2
        (fun l (a : C.expr) -> l && C.shape a = Scalar && T.is_optional a.typ)
        lifted
        args
    then (
      let bound, values =
        List.map2
          (fun l (x : C.expr) ->
             if l && C.shape x = Scalar && T.is_optional x.typ
             then (
               let id = fresh_id env "v" in
               Some (id, x), make x.span (T.present x.typ) (C.Variable id))
             else None, x)
          lifted
          args
        |> List.split
      in
      make
        e.span
        (T.optional e.typ)
        (Lift
           ( List.filter_map Fun.id bound
           , { e with node = apply values; typ = T.present e.typ } )))
    else { e with node = apply args })

and pattern_values (subject : C.expr) (p : C.pattern) =
  match p with
  | Wildcard | Equals _ | Missing | Between _ | Tag _ -> []
  | Bind id -> [ id, subject ]
  | Named (id, p) -> (id, subject) :: pattern_values subject p
  | Present p -> pattern_values { subject with typ = T.present subject.typ } p
  | Fields fields ->
    List.map
      (fun (n, id) -> id, make subject.span (T.fresh max_int) (Field (subject, n)))
      fields
  | Elements ps ->
    (match subject.node with
     | Tuple xs when List.length xs = List.length ps ->
       List.concat (List.map2 pattern_values xs ps)
     | _ -> [])
  | Either (first :: _) -> pattern_values subject first
  | Either [] -> []

and decide span subject arms typ ~columnar =
  let column t = if columnar then T.Column t else t in
  let known (e : C.expr) =
    make e.span (column T.Bool) (Coalesce (e, make e.span T.Bool (Constant (Bool false))))
  in
  let both a b =
    match a, b with
    | None, t | t, None -> t
    | Some (a : C.expr), Some (b : C.expr) ->
      Some (make span (column T.Bool) (Binary (And, a, b)))
  in
  let compare (s : C.expr) op (c : C.constant) =
    let literal =
      make
        span
        (match c with
         | Text _ -> T.String
         | Bool _ -> T.Bool
         | _ -> T.scalar s.typ)
        (Constant c)
    in
    known (make span (column T.Bool) (Binary (op, s, literal)))
  in
  let rec test (s : C.expr) = function
    | C.Wildcard | Bind _ | Fields _ -> None
    | Named (_, p) -> test s p
    | Missing -> Some (make span (column T.Bool) (Builtin (Absent, [ s ])))
    | Present p ->
      both (Some (make span (column T.Bool) (Builtin (Present, [ s ])))) (test s p)
    | Equals c -> Some (compare s Equal c)
    | Between (low, high) ->
      both
        (Option.map
           (fun (c, closed) -> compare s (if closed then Greater_equal else Greater) c)
           low)
        (Option.map
           (fun (c, closed) -> compare s (if closed then Less_equal else Less) c)
           high)
    | Elements ps ->
      (match s.node with
       | Tuple xs when List.length xs = List.length ps ->
         List.fold_left2 (fun acc x p -> both acc (test x p)) None xs ps
       | _ ->
         fail
           span
           Unsupported_feature
           "Inside a table verb, match several values with match a, b { ... }")
    | Either ps ->
      let tests = List.map (test s) ps in
      if List.mem None tests
      then None
      else (
        match List.filter_map Fun.id tests with
        | t :: rest ->
          Some
            (List.fold_left
               (fun (a : C.expr) b -> make span (column T.Bool) (Binary (Or, a, b)))
               t
               rest)
        | [] -> None)
    | Tag _ ->
      fail
        span
        Unsupported_feature
        "This pattern is not available inside a table verb yet"
  in
  match List.rev arms with
  | [] -> fail span Wrong_arguments "match needs at least one branch"
  | (last : C.arm) :: earlier ->
    List.fold_left
      (fun (otherwise : C.expr) (arm : C.arm) ->
         match both (test subject arm.pattern) (Option.map known arm.guard) with
         | Some t -> make span typ (If (t, arm.body, otherwise))
         | None -> arm.body)
      last.body
      earlier
;;

let rec settle (e : C.expr) : C.expr =
  let typ = T.resolve e.typ in
  let node : C.node =
    match e.node with
    | Constant (Number s) ->
      (match T.repr (T.scalar typ) with
       | Int -> Constant (Int (Int64.of_string s))
       | Float -> Constant (Float (exact_float e.span s))
       | _ -> Constant (Number s))
    | (Constant _ | Absent | Variable _ | Column _ | Count) as node -> node
    | Builtin (row, xs) -> Builtin (row, List.map settle xs)
    | Reduce (r, p, x) -> Reduce (r, p, settle x)
    | Unary (op, x) -> Unary (op, settle x)
    | Binary (op, a, b) -> Binary (op, settle a, settle b)
    | Convert x ->
      let x = settle x in
      (match T.repr (T.scalar x.typ), T.repr (T.scalar typ) with
       | Int, Int | Float, Float -> x.node
       | _ -> Convert x)
    | Lift (bound, body) ->
      Lift (List.map (fun (id, x) -> id, settle x) bound, settle body)
    | Each (bound, body) ->
      Each (List.map (fun (id, x) -> id, settle x) bound, settle body)
    | If (c, a, b) -> If (settle c, settle a, settle b)
    | Coalesce (a, b) -> Coalesce (settle a, settle b)
    | Require x -> Require (settle x)
    | Guarded (s, v) -> Guarded (settle s, settle v)
    | Match (x, arms) ->
      Match
        ( settle x
        , List.map
            (fun (a : C.arm) ->
               { a with guard = Option.map settle a.guard; body = settle a.body })
            arms )
    | Lambda (ids, body) -> Lambda (ids, settle body)
    | Apply (f, xs) -> Apply (settle f, List.map settle xs)
    | Construct (n, xs) -> Construct (n, List.map settle xs)
    | Let (id, v, body) -> Let (id, settle v, settle body)
    | Tuple xs -> Tuple (List.map settle xs)
    | List xs -> List (List.map settle xs)
    | Record fs -> Record (List.map (fun (n, x) -> n, settle x) fs)
    | Field (x, n) -> Field (settle x, n)
    | Member (x, set) -> Member (settle x, settle set)
    | Sequence (a, b) -> Sequence (settle a, settle b)
    | Element (x, i) -> Element (settle x, Option.map settle i)
    | Slice (x, a, b) -> Slice (settle x, Option.map settle a, Option.map settle b)
    | Foreign (m, f, xs) -> Foreign (m, f, List.map settle xs)
    | Text pieces ->
      Text
        (List.map
           (function
             | C.Fixed s -> C.Fixed s
             | Shown (x, f) -> Shown (settle x, f))
           pieces)
    | Table t -> Table (settle_table t)
  in
  { e with node; typ }

and settle_table (t : C.table) =
  let step : C.step -> C.step = function
    | Filter x -> Filter (settle x)
    | Mutate m -> Mutate { m with value = settle m.value }
    | Summarize s ->
      Summarize { s with measures = List.map (fun (n, x) -> n, settle x) s.measures }
    | Arrange keys -> Arrange (List.map (fun (x, d) -> settle x, d) keys)
    | ( Select _
      | Rename _
      | Take _
      | Distinct _
      | Pivot_longer _
      | Pivot_wider _
      | Assert_key _ ) as s -> s
  in
  let source : C.source =
    match t.source with
    | Join j -> Join { j with left = settle_table j.left; right = settle_table j.right }
    | s -> s
  in
  { t with
    source
  ; stages = List.map (fun (s : C.stage) -> { s with step = step s.step }) t.stages
  ; schema = List.map (fun (n, typ) -> n, T.resolve (T.element typ)) t.schema
  }
;;

let resolve_pending (pending : requirement list) =
  List.map
    (fun (r : requirement) ->
       if T.is_optional r.reduced
       then (
         match r.via with
         | Some (helper, site) ->
           Diagnostic.fail
             ~span:site
             ~related:
               [ ( r.origin
                 , Prelude.name (Reduction r.reduction) ^ " reduces the column here" )
               ]
             Missing_policy_required
             (policy_message ~helper r.reduction)
         | None when is_list r.reduced ->
           fail
             r.origin
             Missing_policy_required
             (Prelude.name (Reduction r.reduction)
              ^ " reads a vector that can hold None. Say what to do with them: missing = \
                 skip, keep or error")
         | None -> fail r.origin Missing_policy_required (policy_message r.reduction))
       else r.stamp, C.Decided C.Skip)
    pending
;;

let finish ctx (e : C.expr) =
  iter_deep (fun x -> T.default_numbers x.typ) e;
  List.iter (fun (r : requirement) -> T.default r.reduced) !(ctx.pending);
  let e = discharge (resolve_pending (List.rev !(ctx.pending))) e in
  ctx.pending := [];
  let e = lower ctx.env e in
  if
    C.exists
      (fun x ->
         match x.node with
         | Lambda (ids, _) ->
           List.exists (fun id -> List.exists (same id) !(ctx.contextual)) ids
         | _ -> false)
      e
  then
    fail
      e.span
      Not_a_value
      "A function that reduces its argument as a column can be called, or passed to a \
       function that calls it, but not kept or shown as a value";
  settle e
;;

let parameter_type env (p : Syntax.parameter) =
  let shaped ?allowed t = T.Shaped (T.fresh_shape ?allowed 1, t) in
  match p.annotation with
  | None -> T.fresh 1
  | Some (Named ("Value", [ a ])) -> annotation env [] 1 a
  | Some (Named ("Column", [ a ])) -> shaped ~allowed:T.collection (annotation env [] 1 a)
  | Some (Named ("Key", [ _ ]) | Named ("Selector", [])) ->
    Diagnostic.fail
      Unsupported_feature
      (p.name
       ^ ": Key<T> and Selector describe parameters of table functions, whose bodies \
          pipe a table through verbs")
  | Some a -> shaped (annotation env [] 1 a)
;;

let types_of (e : C.expr) =
  let found = ref [] in
  iter_deep (fun x -> found := x.typ :: !found) e;
  !found
;;

let table_function env name (params : Syntax.parameter list) (body : Syntax.expr) =
  let body =
    List.fold_right
      (fun (p : Syntax.parameter) (body : Syntax.expr) ->
         match p.annotation with
         | None -> body
         | Some a ->
           let var = { body with form = Name (Bare, p.name) } in
           { body with
             form = Local (p.name, { body with form = Annotated (var, a) }, body)
           })
      params
      body
  in
  let template =
    { params = List.map (fun (p : Syntax.parameter) -> p.name) params
    ; body
    ; closure = env
    }
  in
  bind env name (Table_function template), []
;;

let rec mentions_arrow t =
  match T.repr t with
  | Arrow _ -> true
  | Option t | List t | Column t | Shaped (_, t) | Maybe (_, t) -> mentions_arrow t
  | Tuple ts | Variant (_, ts) -> List.exists mentions_arrow ts
  | Record row | Table row -> List.exists (fun (_, t) -> mentions_arrow t) row.fields
  | _ -> false
;;

let rec scalar_compatible t =
  match T.repr t with
  | Column _ -> false
  | Shaped (s, t) -> T.allows s T.Scalar && scalar_compatible t
  | Option t | List t | Maybe (_, t) -> scalar_compatible t
  | Tuple ts | Variant (_, ts) -> List.for_all scalar_compatible ts
  | Arrow (ts, t) -> List.for_all scalar_compatible (t :: ts)
  | Record row | Table row -> List.for_all (fun (_, t) -> scalar_compatible t) row.fields
  | _ -> true
;;

let compiled env (h : helper) =
  let copy = T.instantiation 1 h.scheme in
  let params, _ = arrow (copy h.scheme.body) in
  T.unify (helper_scope copy h) (T.Option T.Bool);
  let body = retype copy h.body in
  List.iter2
    (fun (l : lift) param ->
       match T.repr param with
       | Var _ | Arrow _ -> ()
       | _ ->
         let p = T.parts 1 param in
         if T.shape_now p.shape = None then T.restrict [ T.Scalar ] p.shape;
         if T.presence_now p.presence = None
         then T.set_presence p.presence (not l.over_absence))
    h.lifts
    params;
  iter_deep (fun x -> T.default ~numbers:false x.typ) body;
  let typ = T.Arrow (params, body.typ) in
  settle
    (make
       body.span
       typ
       (Lambda (List.map (fun (p : parameter) -> p.id) h.parameters, lower env body)))
;;

let function_ env name (params : Syntax.parameter list) body =
  if uses_table_verb body
  then table_function env name params body
  else (
    let declared =
      List.map
        (fun (p : Syntax.parameter) -> p, fresh_id env p.name, parameter_type env p)
        params
    in
    let definition =
      { parameters = List.map (fun (_, id, _) -> id) declared; locals = ref [] }
    in
    let inner =
      List.fold_left
        (fun env ((p : Syntax.parameter), id, t) ->
           bind env p.name (Value { id; scheme = T.mono t }))
        env
        declared
    in
    let scope = T.fresh_presence 1 in
    let ctx =
      { env = inner
      ; level = 1
      ; columns = None
      ; missing = env.missing
      ; definition = Some definition
      ; pending = ref []
      ; contextual = ref []
      ; empty = scope
      ; enclosing = scope
      }
    in
    let body = expr ctx body in
    let requirements = List.rev !(ctx.pending) in
    let types = List.map (fun (_, _, t) -> t) declared in
    let arrow = T.Arrow (types, body.typ) in
    let scheme =
      T.generalize_over
        0
        arrow
        ((T.Maybe (ctx.empty, T.Bool) :: types_of body)
         @ List.map (fun (r : requirement) -> r.reduced) requirements)
    in
    let id = fresh_id env name in
    let parameters =
      List.map (fun ((p : Syntax.parameter), id, _) -> { name = p.name; id }) declared
    in
    let converts_generically =
      C.exists
        (fun x ->
           match x.node with
           | Convert _ -> T.generic 0 x.typ
           | _ -> false)
        body
    in
    let lifts =
      List.map2
        (fun (p : parameter) t ->
           let over_vectors =
             match T.repr t with
             | Shaped (s, _) -> T.allows s T.Vector && T.allows s T.Scalar
             | _ -> false
           in
           { over_vectors; over_absence = propagates p.id body })
        parameters
        types
    in
    let shared =
      requirements = []
      && (not (List.exists mentions_arrow types))
      && scalar_compatible arrow
      && (not converts_generically)
      && !(ctx.contextual) = []
    in
    let helper =
      { id; parameters; scheme; body; requirements; empty = ctx.empty; shared; lifts }
    in
    let env = bind env name (Helper helper) in
    env, if shared then [ C.Define (id, compiled env helper) ] else [])
;;

let printed (x : Syntax.expr) =
  match x.form with
  | Call ({ form = Name (Bare, "print"); _ }, [ (None, t) ])
  | Pipe (t, { form = Call ({ form = Name (Bare, "print"); _ }, []); _ }) -> Some t
  | _ -> None
;;

let written (x : Syntax.expr) =
  match x.form with
  | Call
      ( { form = Name (Bare, "write_parquet"); _ }
      , [ (None, t); (None, { form = Literal (Text path); _ }) ] )
  | Pipe
      ( t
      , { form =
            Call
              ( { form = Name (Bare, "write_parquet"); _ }
              , [ (None, { form = Literal (Text path); _ }) ] )
        ; _
        } ) -> Some (t, path)
  | _ -> None
;;

let public span (t : C.table) =
  if t.restricted = []
  then t
  else (
    let visible = List.filter (fun n -> not (List.mem n t.restricted)) (C.names t) in
    if visible = []
    then
      fail
        span
        Restricted_output
        "Every column is restricted, so there is nothing to show";
    { t with
      stages = t.stages @ [ { step = Select visible; at = span } ]
    ; schema = List.filter (fun (n, _) -> List.mem n visible) t.schema
    })
;;

let table_expr span (t : C.table) =
  let t = public span t in
  make span (T.Table (T.closed t.schema)) (C.Table t)
;;

let declaration env (d : Syntax.declaration) =
  let ctx =
    { env
    ; level = 1
    ; columns = None
    ; missing = env.missing
    ; definition = None
    ; pending = ref []
    ; contextual = ref []
    ; empty = T.known_presence true
    ; enclosing = T.known_presence true
    }
  in
  match d with
  | Let (name, Some params, body) -> function_ env name params body
  | Let (name, None, { form = Lambda (params, body); _ }) ->
    function_
      env
      name
      (List.map (fun name -> { Syntax.name; annotation = None }) params)
      body
  | Let (name, None, x) ->
    let e = finish ctx (expr ctx x) in
    let id = fresh_id env name in
    (match e.node with
     | Table t -> bind env name (Table_value { id; table = t }), [ C.Define (id, e) ]
     | _ ->
       bind env name (Value { id; scheme = T.generalize 0 e.typ }), [ C.Define (id, e) ])
  | Evaluate x ->
    (match written x, printed x with
     | Some (t, path), _ ->
       env, [ C.Write (finish ctx (table_expr x.span (table ctx t)), path) ]
     | None, Some t -> env, [ C.Show (finish ctx (table_expr x.span (table ctx t))) ]
     | None, None ->
       let e = expr ctx x in
       (match e.node with
        | Table t -> env, [ C.Show (finish ctx (table_expr x.span t)) ]
        | _ -> env, [ C.Show (finish ctx e) ]))
  | Alias (name, params, body) ->
    if List.mem_assoc name env.types
    then Diagnostic.fail Duplicate_name ("Duplicate type " ^ name);
    let ps = List.map (fun n -> n, T.fresh 1) params in
    let t = annotation env ps 1 body in
    ( { env with
        types = (name, T.generalize 0 (T.Arrow (List.map snd ps, t))) :: env.types
      }
    , [] )
  | Type (name, params, constructors) ->
    if List.mem_assoc name env.types
    then Diagnostic.fail Duplicate_name ("Duplicate type " ^ name);
    let ps = List.map (fun n -> n, T.fresh 1) params in
    let t = T.Variant (name, List.map snd ps) in
    let env =
      { env with
        types =
          (name, T.generalize 0 (if ps = [] then t else T.Arrow (List.map snd ps, t)))
          :: env.types
      }
    in
    let tags =
      List.fold_left
        (fun tags (tag, fields) ->
           if
             List.exists (fun (_, cs) -> List.mem_assoc tag cs) env.variants
             || List.mem_assoc tag tags
           then Diagnostic.fail Duplicate_name ("Duplicate constructor " ^ tag);
           let args = List.map (fun (_, a) -> annotation env ps 1 a) fields in
           (tag, T.generalize 0 (if args = [] then t else T.Arrow (args, t))) :: tags)
        []
        constructors
      |> List.rev
    in
    let env =
      List.fold_left
        (fun env (tag, (scheme : T.scheme)) ->
           let arity =
             match scheme.body with
             | Arrow (args, _) -> List.length args
             | _ -> 0
           in
           bind env tag (Constructor { scheme; arity }))
        { env with variants = (name, tags) :: env.variants }
        tags
    in
    ( env
    , [ C.Variant
          (name, List.map (fun (tag, fields) -> tag, List.length fields) constructors)
      ] )
  | Import ("polars", alias) ->
    if env.strict
    then
      Diagnostic.fail
        Dialect_capability
        "import polars is target-specific. Set strict = false under [check] in \
         rupam.toml, or pass --no-strict";
    bind env alias (Module "polars"), []
  | Import (n, _) -> Diagnostic.fail Unknown_module ("Unknown module " ^ n)
  | Contract (path, n) ->
    let path =
      if Filename.is_relative path then Filename.concat env.directory path else path
    in
    bind env n (Contract (env.inputs.contract path)), []
  | Setting (name, value) ->
    let policy =
      match List.assoc_opt value C.policies with
      | Some p -> p
      | None -> Diagnostic.fail Invalid_policy "A missing policy is skip, keep or error"
    in
    (match name with
     | "missing" -> { env with missing = Some policy }, []
     | "group_missing" -> { env with group_missing = Some policy }, []
     | _ ->
       Diagnostic.fail
         Unknown_setting
         ("Unknown setting " ^ name ^ ". Expected missing or group_missing"))
;;

let item env (i : Syntax.item) =
  Diagnostic.locate i.span (fun () -> declaration env i.declaration)
;;

let program env declarations =
  List.fold_left
    (fun (env, items) d ->
       let env, more = item env d in
       env, items @ more)
    (env, [])
    declarations
;;

let builtins () =
  sources
  @ List.map
      (fun (n, b) ->
         ( n
         , match b with
           | Prelude.Coalesce ->
             "(a?, ..., a?, a) -> a; the first present argument, or a? when every \
              argument is optional"
           | b -> T.display (builtin_type 1 b) ))
      Prelude.all
;;
