open Syntax
module T = Types
module C = TransformIR
open Scope
open Terms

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

let context ?parameters env =
  let scope =
    match parameters with
    | None -> T.known_presence true
    | Some _ -> T.fresh_presence 1
  in
  { env
  ; level = 1
  ; columns = None
  ; missing = env.missing
  ; definition = Option.map (fun parameters -> { parameters; locals = ref [] }) parameters
  ; pending = ref []
  ; contextual = ref []
  ; empty = scope
  ; enclosing = scope
  }
;;

let requirements ctx = List.rev !(ctx.pending)
let contextual ctx = !(ctx.contextual)
let scope ctx = ctx.empty
let same (a : C.id) (b : C.id) = a.stamp = b.stamp

let depends ctx (e : C.expr) =
  match ctx.definition with
  | None -> []
  | Some d ->
    let found = ref [] in
    let add (id : C.id) =
      if not (List.exists (same id) !found) then found := id :: !found
    in
    C.iter
      (fun x ->
         match x.node with
         | Variable v ->
           List.iter (fun id -> if same id v then add id) d.parameters;
           Option.iter (List.iter add) (List.assoc_opt v.stamp !(d.locals))
         | _ -> ())
      e;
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

let stamp ctx =
  incr ctx.env.supply;
  !(ctx.env.supply)
;;

let surely_present t = T.presence_now t.T.presence = Some false

let decide_policy policy reduced =
  C.Decided (if surely_present reduced then Skip else policy)
;;

let reduction_requirements ctx span reduction missing (v : C.expr) =
  let raise kind =
    require
      ctx
      { stamp = stamp ctx
      ; kind
      ; reduced = v.typ
      ; depends = depends ctx v
      ; origin = span
      ; reduction
      ; via = None
      }
  in
  let policy =
    match missing with
    | Some p -> decide_policy p v.typ
    | None -> raise Policy
  in
  if Prelude.positional reduction then ignore (raise Order);
  if ctx.definition <> None && depends ctx v <> [] then ignore (raise Group);
  policy
;;

let discharge decisions =
  C.rewrite (fun (e : C.expr) ->
    match e.node with
    | Reduce (r, Pending stamp, x) when List.mem_assoc stamp decisions ->
      { e with node = Reduce (r, List.assoc stamp decisions, x) }
    | _ -> e)
;;

let rec substitute names (x : Syntax.expr) =
  match x.form with
  | Name (Bare, n) when List.mem_assoc n names -> List.assoc n names
  | Lambda (params, _) when List.exists (fun p -> List.mem_assoc p names) params -> x
  | _ -> Syntax.map (substitute names) x
;;

let table_value span (t : C.table) =
  make span (T.single (Table (T.closed t.schema))) (Table t)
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

let single (x : C.expr) =
  let p = parts x.span x.typ in
  constrain x.span (fun () -> T.restrict ~at:x.span [ T.Scalar ] p.shape);
  p
;;

let row_shapes = [ T.Scalar; T.Column ]

let none level =
  { T.base = T.fresh_base level
  ; shape = T.fresh_shape ~allowed:row_shapes level
  ; presence = T.known_presence true
  }
;;

let reduction_presence ctx (input : T.t) =
  let empty = T.fresh_presence ctx.level in
  T.select_presence empty ~by:input.shape ~column:ctx.empty ~other:(T.known_presence true);
  T.join_presence ctx.level [ input.presence; empty ]
;;

let no_rows = "when there are no rows, and a summarize without by = may see none"

let reduction_in ~present (e : C.expr) =
  let found = ref None in
  ignore
    (C.exists
       (fun (x : C.expr) ->
          match x.node with
          | Reduce (r, _, input)
            when (not present) || (C.shape input = Columnar && surely_present input.typ)
            ->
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
         (Option.map reduces_here (List.find_map (reduction_in ~present:false) inside)))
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
  try T.unify (Helper.scope copy h) (Helper.flag ctx.empty) with
  | T.Mismatch -> empty_rows span [ h.body ]
;;

type reason =
  | Condition
  | Guard
  | Position
  | Argument of
      { expected : T.t
      ; upper : T.presence_var
      }

let wrapping = function
  | Condition ->
    Some ("condition", "coalesce(condition, FALSE) or coalesce(condition, TRUE)")
  | Guard -> Some ("guard", "coalesce(guard, FALSE)")
  | Position | Argument _ -> None
;;

let demand ctx ~reason (x : C.expr) presence =
  try
    match reason with
    | Argument { upper; _ } -> T.at_most presence upper
    | Condition | Guard | Position -> T.set_presence presence false
  with
  | T.Mismatch ->
    let scope_empty = T.presence_now ctx.empty = Some true in
    (match scope_empty, reduction_in ~present:true x, wrapping reason, reason with
     | true, Some reduction, Some (what, wrap), _ ->
       Diagnostic.fail
         ~span:x.span
         ~related:[ reduces_here reduction ]
         Empty_rows
         ("This "
          ^ what
          ^ " has no value "
          ^ no_rows
          ^ ". Group with by =, or wrap it in "
          ^ wrap)
     | true, Some _, None, _ -> empty_rows x.span [ x ]
     | _, _, Some (what, wrap), _ ->
       fail
         x.span
         Optional_condition
         ("This " ^ what ^ " is missing where its inputs are missing. Wrap it in " ^ wrap)
     | _, _, None, Argument { expected; _ } ->
       fail
         x.span
         Type_mismatch
         (Printf.sprintf
            "Expected %s, found %s"
            (T.display expected)
            (T.display (T.optional x.typ)))
     | _, _, None, _ -> fail x.span Type_mismatch "Expected Int, found Int?")
;;

let standardizers = [ "center"; "scale"; "standardize"; "rescale" ]

let standardize ctx span n args =
  let node form : Syntax.expr = { form; span } in
  let name n = node (Name (Bare, n)) in
  let binary op a b = node (Binary (op, a, b)) in
  let policy, x =
    match List.partition (fun (label, _) -> label = Some (Plain "missing")) args with
    | policy, [ (None, x) ] -> policy, x
    | _ -> fail span Wrong_arguments (n ^ " takes one column or vector and missing =")
  in
  let reduce f = node (Call (name f, (None, x) :: policy)) in
  let locals, divisor =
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
      let nonzero =
        node
          (Call
             ( name "coalesce"
             , [ None, binary Not_equal d (node (Literal (Float "0.0")))
               ; None, node (Literal (Bool false))
               ] ))
      in
      node (If (nonzero, binary Div (shifted v) d, node (Literal Absent)))
  in
  let body =
    if ctx.columns <> None
    then value x
    else
      node
        (Call (name "map", [ None, x; None, node (Lambda ([ "·v" ], value (name "·v"))) ]))
  in
  List.fold_right (fun (n, e) body -> node (Local (n, e, body))) locals body
;;

let rec expr ctx (x : Syntax.expr) : C.expr =
  match x.form with
  | Literal _ | Name _ | Last -> node ctx x
  | _ ->
    let inner = { ctx with empty = T.fresh_presence ctx.level; enclosing = ctx.empty } in
    let e = node inner x in
    close_scope inner x.span e.typ.shape ~inside:[ e ];
    e

and node ctx (x : Syntax.expr) : C.expr =
  incr ctx.env.elaborated;
  let span = x.span in
  let make = make span in
  let here = expr ctx in
  match x.form with
  | Literal Absent -> make (none ctx.level) Absent
  | Literal l ->
    let c = constant span l in
    make (T.single (constant_base ctx.level c)) (Constant c)
  | Name (reference, n) -> name ctx span reference n
  | Annotated (inner, a) ->
    let v = here inner in
    let t = annotation ctx.env [] ctx.level a in
    (match T.option_value t with
     | Some inner when T.presence_now v.typ.presence = Some false ->
       expect span inner (T.present v.typ)
     | _ -> expect span t v.typ);
    v
  | Call ({ form = Name (Bare, "Some"); _ }, [ (None, v) ]) ->
    let v = here v in
    { v with typ = T.optional v.typ }
  | Call ({ form = Field ({ form = Name (Bare, m); _ }, f); _ }, args)
    when match lookup ctx.env m with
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
    let pc = parts ~allowed:row_shapes c.span c.typ in
    expect_base c.span T.Bool pc.base;
    let a, b, t = common span (expr (present_after ctx c) a) (here b) in
    let typ = pointwise span ctx.level [ pc; parts span a.typ; parts span b.typ ] t in
    close_scope ctx span typ.shape ~inside:[ c; a; b ];
    demand ctx ~reason:Condition c pc.presence;
    make typ (If (c, a, b))
  | Member (v, set) ->
    let v = here v
    and set = here set in
    let pv = parts ~allowed:row_shapes span v.typ in
    expect span (T.vector (T.single pv.base)) set.typ;
    (match ctx.columns, (C.inlined set).node with
     | None, _ | Some _, List _ -> ()
     | Some _, _ -> fail set.span Wrong_arguments "%in% needs a list of values");
    make (pointwise span ctx.level [ pv ] T.Bool) (Member (v, set))
  | Interpolate pieces -> interpolate ctx span pieces
  | List xs -> list ctx span (List.map here xs)
  | Tuple xs ->
    let xs = List.map here xs in
    make (T.single (Tuple (List.map (fun (x : C.expr) -> x.typ) xs))) (Tuple xs)
  | Record fields ->
    let names = List.map fst fields in
    if List.length names <> List.length (List.sort_uniq compare names)
    then fail span Duplicate_name "A record repeats a field name";
    let fields = List.map (fun (n, v) -> n, here v) fields in
    make
      (T.single (Record (T.closed (List.map (fun (n, (v : C.expr)) -> n, v.typ) fields))))
      (Record fields)
  | Field (v, n) ->
    let v = here v in
    let t = T.fresh ctx.level in
    expect
      span
      (T.single (Record { fields = [ n, t ]; rest = Some (T.fresh_base ctx.level) }))
      v.typ;
    make t (Field (v, n))
  | Local (n, v, body) -> local ctx span n v body
  | Lambda (params, body) ->
    lambda ctx span params body (List.map (fun _ -> T.fresh ctx.level) params)
  | Match (subject, arms) -> match_ ctx span (here subject) arms
  | Match_present (subject, arms) ->
    let subject = here subject in
    match_ ctx span subject (present_arms span subject arms)
  | Fallback (a, b) -> fallback ctx span (here a) (here b)
  | Sequence r ->
    let a = bound ctx Add (here r.first) r.first_closed in
    let b = bound ctx Sub (here r.last) r.last_closed in
    make (T.vector (T.single Int)) (Sequence (a, b))
  | Index (subject, selection) -> index ctx span (here subject) selection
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

and local ctx span n v body =
  let inline v = expr { ctx with env = bind ctx.env n (Inline v) } body in
  match ctx.columns with
  | Some _ -> inline (expr ctx v)
  | None ->
    let v = expr { ctx with level = ctx.level + 1 } v in
    if C.shape v = Columnar
    then inline v
    else (
      let id = fresh_id ctx.env n in
      remember ctx id v;
      let scheme = T.generalize ctx.level v.typ in
      let body = expr { ctx with env = bind ctx.env n (Value { id; scheme }) } body in
      make span body.typ (Let (id, v, body)))

and index ctx span (subject : C.expr) selection =
  let make = make span in
  let here = expr ctx in
  let p = parts subject.span subject.typ in
  constrain subject.span (fun () -> T.restrict ~at:subject.span [ T.Vector ] p.shape);
  let element = { p with shape = T.known_shape T.Scalar } in
  let low (x : Syntax.expr) closed = bound ctx Add (here x) closed in
  let high (x : Syntax.expr) inclusive =
    match x.form with
    | Last -> None
    | _ -> Some (bound ctx Sub (here x) inclusive)
  in
  match selection with
  | Element { form = Sequence r; _ } ->
    let first =
      match r.first.form with
      | Last -> None
      | _ -> Some (low r.first r.first_closed)
    in
    make subject.typ (Slice (subject, first, high r.last r.last_closed))
  | Element { form = Last; _ } -> make element (Element (subject, None))
  | Element i -> make element (Element (subject, Some (position ctx (here i))))
  | From (i, closed) -> make subject.typ (Slice (subject, Some (low i closed), None))
  | Upto (i, inclusive) -> make subject.typ (Slice (subject, None, high i inclusive))

and list ctx span (xs : C.expr list) =
  match xs with
  | [] -> make span (T.vector (T.fresh_element ctx.level)) (List [])
  | first :: rest ->
    let value =
      List.fold_left
        (fun t (x : C.expr) ->
           let _, _, t = common x.span { first with typ = T.single t } x in
           t)
        (parts span first.typ).base
        rest
    in
    let xs =
      List.map
        (fun (x : C.expr) ->
           match T.repr value, T.repr (parts span x.typ).base with
           | Float, Int -> to_float x
           | _ -> x)
        xs
    in
    let ps =
      List.map (fun (x : C.expr) -> parts ~allowed:[ T.Scalar; Vector ] x.span x.typ) xs
    in
    let shape = (List.hd ps).shape in
    List.iter
      (fun (p : T.t) -> constrain span (fun () -> T.merge_shapes shape p.shape))
      ps;
    let presence =
      T.join_presence ctx.level (List.map (fun (p : T.t) -> p.presence) ps)
    in
    make span (T.vector { T.shape; presence; base = value }) (List xs)

and name ctx span reference n =
  let make = make span in
  let as_column t = make (T.column t) (C.Column n) in
  let lexical () =
    match lookup ctx.env n with
    | Some (Value { id; scheme }) ->
      Some (make (T.instantiate ctx.level scheme) (Variable id))
    | Some (Inline v) -> Some v
    | Some (Table_value { id; table }) ->
      Some (table_value span { table with source = Bound id; stages = [] })
    | Some (Helper h) when h.shared ->
      Some (make (T.instantiate ctx.level h.scheme) (Variable h.id))
    | Some (Helper h) -> Some (passed ctx span n h)
    | Some (Constructor { scheme; arity = 0 }) ->
      Some (make (T.instantiate ctx.level scheme) (Construct (n, [])))
    | Some (Table_function _ | Constructor _ | Contract _ | Module _) | None -> None
  in
  let known = Option.fold ~none:[] ~some:T.known ctx.columns in
  match reference, ctx.columns with
  | Column, Some row -> as_column (column ctx.level span row n)
  | Column, None -> fail span Unknown_column ("No table is in scope for $" ^ n)
  | Bare, Some _ when List.mem_assoc n known ->
    (match lookup ctx.env n with
     | Some (Value _ | Inline _) ->
       fail
         span
         Ambiguous_name
         (Printf.sprintf
            "%s is both a column and a binding. Write $%s for the column or ^%s for the \
             binding"
            n
            n
            n)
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
            List.map fst ctx.env.names @ Verb.names @ List.map fst Prelude.all
          in
          (match closest n (columns @ names) with
           | Some m when List.mem m columns ->
             fail span Unknown_column ("No column named " ^ n ^ did_you_mean (Some m))
           | hint -> fail span Unknown_name ("Unknown name: " ^ n ^ did_you_mean hint))))

and passed ctx span n (h : helper) =
  let copy = T.instantiation ctx.level h.scheme in
  let params, _ = Helper.signature h copy in
  let ids = List.map (fun (p : parameter) -> fresh_id ctx.env p.name) h.parameters in
  let args = List.map2 (fun (id : C.id) t -> make span t (Variable id)) ids params in
  let body : C.expr = instance ctx span n h copy args ~missing:ctx.missing in
  ctx.contextual := ids @ !(ctx.contextual);
  make span (T.single (Arrow (params, body.typ))) (Lambda (ids, body))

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
    List.split
      (List.mapi
         (fun i (op, x) ->
            let binding, x = if i = last then None, x else shared x in
            binding, (op, x))
         links)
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
  match (C.inlined e).node with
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
         { ctx with env = bind ctx.env id.name (Inline { x with typ = T.present x.typ }) }
       | _ -> ctx)
    ctx
    (established condition)

and unary ctx span op (v : C.expr) =
  let allowed = if op = Negate then T.every else row_shapes in
  let p = parts ~allowed span v.typ in
  let value =
    match op with
    | Not ->
      expect_base span T.Bool p.base;
      T.Bool
    | Negate ->
      expect_base span (T.fresh_base ~kind:Number ctx.level) p.base;
      p.base
  in
  make span (pointwise span ctx.level [ p ] value) (Unary (op, v))

and binary ctx span op (a : C.expr) (b : C.expr) =
  let level = ctx.level in
  let allowed = if vector_operator op then T.every else row_shapes in
  let pa = parts ~allowed a.span a.typ
  and pb = parts ~allowed b.span b.typ in
  let number t = expect_base span (T.fresh_base ~kind:Number level) t in
  let a, b, value =
    match op, T.repr pa.base, T.repr pb.base with
    | (Div | Power | Approx), _, _ ->
      number pa.base;
      number pb.base;
      to_float a, to_float b, if op = Approx then T.Bool else T.Float
    | (Add | Sub), Date, (Duration | Period) -> a, b, T.Date
    | Sub, Date, Date -> a, b, T.Int
    | (Add | Sub), _, Date | (Add | Sub), Date, _ ->
      fail
        span
        Type_mismatch
        "Dates take + or - with days(), months() or years(), and - with another Date"
    | (Add | Sub), (Duration | Period), _ -> common ~allowed span a b
    | _ ->
      let a, b, t = common ~allowed span a b in
      ( a
      , b
      , (match op with
         | And | Or ->
           expect_base span T.Bool t;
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
  make span (pointwise span level [ pa; pb ] value) (Binary (op, a, b))

and arguments ctx span callee args =
  let missing =
    match List.assoc_opt (Some (Plain "missing")) args with
    | Some p -> Some (policy p)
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

and takes span n count given =
  if List.length given <> count
  then
    fail
      span
      Wrong_arguments
      (Printf.sprintf "%s takes %s" n (Display.count count "argument"))

and call ctx span (f : Syntax.expr) args =
  match f.form with
  | Name (Bare, n) ->
    (match Verb.find n, args with
     | Some verb, (None, input) :: rest ->
       table_value span (Verbs.apply (stage_context ctx) span verb (table ctx input) rest)
     | Some _, _ -> fail span Wrong_arguments (n ^ " needs a table")
     | None, _ when Source.mem n -> table_value span (Source.table ctx.env span n args)
     | None, _ -> named_call ctx span f n args)
  | _ -> apply_syntax ctx span f args

and named_call ctx span f n args =
  match lookup ctx.env n, Prelude.find n with
  | None, _ when List.mem n standardizers -> expr ctx (standardize ctx span n args)
  | None, Some b -> builtin ctx span n b args
  | Some (Helper h), _ ->
    let missing, syntax = arguments ctx span n args in
    takes span n (List.length h.parameters) syntax;
    helper_call ctx span n h (List.map (expr ctx) syntax) ~missing
  | Some (Table_function template), _ -> expand ctx span n template args
  | Some (Constructor { scheme; arity }), _ ->
    let values = List.map (fun (_, a) -> expr ctx a) args in
    if List.length values <> arity
    then fail span Wrong_arguments (Printf.sprintf "%s takes %d fields" n arity);
    (match T.instantiate ctx.level scheme with
     | { base = Arrow (params, result); _ } ->
       List.iter2 (fun p (v : C.expr) -> expect v.span p v.typ) params values;
       make span result (Construct (n, values))
     | t -> make span t (Construct (n, [])))
  | _ -> apply_syntax ctx span f args

and apply_syntax ctx span f args =
  let callee = expr ctx f in
  apply ctx span callee (List.map (fun (_, a) -> expr ctx a) args)

and helper_call ctx span n (h : helper) values ~missing =
  let copy = T.instantiation ctx.level h.scheme in
  let params, result = Helper.signature h copy in
  let values =
    List.map2
      (fun (p, param) v -> pass ctx param v ~on_scalar:(column_required n p h))
      (List.combine h.parameters params)
      values
  in
  if h.shared
  then (
    enter_helper ctx span copy h;
    make span result (Call { helper = h.id; args = values; body = None }))
  else instance ctx span n h copy values ~missing

and expand ctx span n (template : template) args =
  let given_missing, syntax = arguments ctx span n args in
  takes span n (List.length template.params) syntax;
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
    List.fold_left2 (fun env (p, _) v -> bind env p (Inline v)) closure given values
  in
  let missing =
    match closure.missing with
    | Some _ as fixed -> fixed
    | None -> given_missing
  in
  expr
    { ctx with
      env
    ; missing
    ; columns = Option.map (fun _ -> T.closed []) ctx.columns
    ; definition = None
    }
    (substitute deferred template.body)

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
  match T.repr param.base with
  | Var { contents = Unbound { kind = Any; _ } }
    when T.shape_now param.shape = None && T.presence_now param.presence = None ->
    expect v.span param v.typ;
    v
  | Arrow _ ->
    expect v.span param v.typ;
    v
  | _ ->
    let pp = parts v.span param
    and pv = parts v.span v.typ in
    if T.shape_now pv.shape = Some T.Scalar && not (T.allows pp.shape T.Scalar)
    then on_scalar v.span;
    constrain v.span (fun () -> T.merge_shapes pp.shape pv.shape);
    let v =
      match T.repr pp.base, T.repr pv.base with
      | Float, Int -> to_float v
      | _ ->
        expect_base v.span pp.base pv.base;
        v
    in
    demand ctx ~reason:(Argument { expected = param; upper = pp.presence }) v pv.presence;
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
  make span (T.single (Arrow (types, body.typ))) (Lambda (ids, body))

and apply ctx span (f : C.expr) values =
  match T.repr f.typ.base with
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
    expect
      span
      (T.single (Arrow (List.map (fun (v : C.expr) -> v.typ) values, result)))
      f.typ;
    make span result (Apply (f, values))

and instance ctx span name (h : helper) copy values ~missing =
  enter_helper ctx span copy h;
  let again (r : requirement) =
    let sources =
      List.concat_map
        (fun ((p : parameter), v) ->
           if List.exists (same p.id) r.depends then depends ctx v else [])
        (List.combine h.parameters values)
    in
    require
      ctx
      { r with
        stamp = stamp ctx
      ; reduced = copy r.reduced
      ; depends = List.sort_uniq (fun (a : C.id) b -> compare a.stamp b.stamp) sources
      ; via = (if ctx.definition = None then Some (name, span) else None)
      }
  in
  let decisions =
    List.filter_map
      (fun (r : requirement) ->
         match r.kind, missing with
         | Policy, Some p -> Some (r.stamp, decide_policy p (copy r.reduced))
         | Policy, None -> Some (r.stamp, again r)
         | Order, _ ->
           ignore (again r);
           None
         | Group, _ ->
           if ctx.definition <> None then ignore (again r);
           None)
      h.requirements
  in
  let body = discharge decisions (Helper.body ctx.env h copy values) in
  make span body.typ (Call { helper = h.id; args = values; body = Some body })

and bound ctx op (x : C.expr) closed =
  let x = position ctx x in
  if closed
  then x
  else (
    let int = T.single Int in
    make x.span int (Binary (op, x, make x.span int (Constant (Int 1L)))))

and position ctx (x : C.expr) =
  let p = single x in
  expect_base x.span T.Int p.base;
  demand ctx ~reason:Position x p.presence;
  x

and fallback ctx span (v : C.expr) alternative =
  let pv = parts span v.typ
  and pa = parts span alternative.typ in
  let v, alternative, t = common span v alternative in
  make span (pointwise ~shaped:[ pv ] span ctx.level [ pa ] t) (Coalesce (v, alternative))

and present_arms span (subject : C.expr) arms =
  if not (T.is_optional subject.typ)
  then arms
  else
    { Syntax.pattern = Pliteral Absent
    ; guard = None
    ; body = { Syntax.form = Literal Absent; span }
    }
    :: List.map
         (fun (a : Syntax.arm) -> { a with pattern = Tag ("Some", [ a.pattern ]) })
         arms

and builtin ctx span n b args =
  let missing, values = arguments ctx span n args in
  let element (xs : C.expr) =
    Option.value (T.vector_element xs.typ) ~default:(T.fresh_element ctx.level)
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
    make span (T.single Int) Count
  | Reduction r, [ v ] -> reduction ctx span n r missing v
  | _ -> fail span Wrong_arguments ("Wrong arguments to " ^ n)

and reduction ctx span n r missing (v : C.expr) =
  let pv =
    try T.parts ~at:span ~allowed:T.collection v.typ with
    | T.Shapes (earlier, later) -> shape_failure span earlier later
    | T.Mismatch ->
      fail span Column_required (n ^ " needs a column or a vector, not a single value")
  in
  let policy = reduction_requirements ctx span r missing v in
  let v =
    match r, T.repr pv.base with
    | (Sum | Mean), Bool ->
      let constant i = make span (T.single Int) (Constant (Int (Int64.of_int i))) in
      make span { pv with base = T.Int } (If (v, constant 1, constant 0))
    | _ -> v
  in
  let value = (T.parts v.typ).base in
  let one_present base = { (T.single base) with presence = reduction_presence ctx pv } in
  let v, result =
    match r with
    | Sum | Min | Max ->
      expect_base span (T.fresh_base ~kind:Number ctx.level) value;
      v, one_present value
    | Mean | Median -> to_float v, one_present T.Float
    | Var | Sd -> to_float v, T.optional (T.single Float)
    | Distinct | Count -> v, T.single Int
    | First | Last -> v, one_present value
  in
  make span result (Reduce (r, policy, v))

and scalar_row ctx span row params result values =
  let values =
    match row, values with
    | (Pmin | Pmax), [ a; b ] ->
      let a, b, _ = common span a b in
      [ a; b ]
    | _ -> values
  in
  let operands =
    List.map2
      (fun param (v : C.expr) ->
         if elementwise param
         then (
           let pv = parts v.span v.typ in
           let v =
             match T.scalar param, T.repr pv.base with
             | Float, Int -> to_float v
             | target, _ ->
               expect_base v.span target pv.base;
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
  let typ : T.t =
    match lifted, T.shape_now result.shape, row with
    | [], _, _ -> result
    | _, Some Vector, _ ->
      let held = pointwise span ctx.level lifted (Nested result) in
      if T.shape_now held.shape = Some Scalar && T.presence_now held.presence = Some false
      then result
      else held
    | _, _, (Present | Absent) ->
      pointwise
        span
        ctx.level
        (List.map (fun (p : T.t) -> { p with presence = T.known_presence false }) lifted)
        result.base
    | _ ->
      pointwise
        span
        ctx.level
        ({ result with shape = T.known_shape Scalar } :: lifted)
        result.base
  in
  make span typ (Builtin (row, List.map fst operands))

and foreign ctx span m f args =
  let values = List.map (fun (_, a) -> expr ctx a) args in
  match m, f, values with
  | "polars", "sqrt", [ v ] ->
    let v = to_float v in
    make span v.typ (Foreign ("polars", "sqrt", [ v ]))
  | _ -> fail span Unknown_name (Printf.sprintf "%s has no function %s" m f)

and interpolate ctx span pieces =
  let piece = function
    | Text_piece s -> [ C.Fixed s ], []
    | Slot { value; format; echo } ->
      let v = expr ctx value in
      let p = parts ~allowed:row_shapes v.span v.typ in
      (match T.repr p.base, format with
       | (Int | Float), _ | Var _, None | (Bool | String), None -> ()
       | Var _, Some _ -> expect_base span (T.fresh_base ~kind:Number ctx.level) p.base
       | String, Some f when not (String.exists (fun c -> String.contains "dfeg%" c) f) ->
         ()
       | _, Some _ ->
         fail v.span Type_mismatch "A format spec like :.2f applies to numbers"
       | t, None ->
         fail
           v.span
           Type_mismatch
           ("Interpolation shows numbers, text and Bool, not " ^ T.display_base t));
      ( Option.to_list (Option.map (fun e -> C.Fixed e) echo) @ [ C.Shown (v, format) ]
      , [ p ] )
  in
  let pieces, shown = List.split (List.map piece pieces) in
  make
    span
    (pointwise span ctx.level (List.concat shown) T.String)
    (Text (List.concat pieces))

and match_ ctx span (subject : C.expr) syntax_arms =
  let level = ctx.level in
  let result = T.fresh_base level in
  let ps = parts ~allowed:row_shapes span subject.typ in
  let view = { ps with shape = T.known_shape T.Scalar } in
  let shaped (t : T.t) =
    match T.shape_now t.shape, T.shape_now ps.shape with
    | (Some Scalar | None), _ -> { t with shape = ps.shape }
    | _, Some Scalar -> t
    | _ -> { T.base = Nested t; shape = ps.shape; presence = T.known_presence false }
  in
  let arms =
    List.map
      (fun (arm : Syntax.arm) ->
         let p, vars = Pattern.check ctx.env level span view arm.pattern in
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
                let pg = parts ~allowed:row_shapes g.span g.typ in
                expect_base g.span T.Bool pg.base;
                demand inner ~reason:Guard g pg.presence;
                g)
             arm.guard
         in
         let body = expr inner arm.body in
         let pb = parts body.span body.typ in
         expect_base body.span result pb.base;
         { C.pattern = p; guard; body }, pb)
      syntax_arms
  in
  (match Exhaustive.uncovered ctx.env level view syntax_arms with
   | Some p ->
     fail
       span
       Nonexhaustive_match
       ("Non-exhaustive match. Missing case " ^ Format.pattern p)
   | None -> ());
  make
    span
    (pointwise ~shaped:[ ps ] span level (List.map snd arms) result)
    (Match (subject, List.map fst arms))

and table ctx (x : Syntax.expr) : C.table =
  let e = expr { ctx with columns = None } x in
  match e.node with
  | Table t -> t
  | Variable id ->
    let rest = T.fresh_base ctx.level in
    (try T.unify e.typ (T.single (Table { fields = []; rest = Some rest })) with
     | T.Mismatch -> fail x.span Not_a_table ("Expected a table, found " ^ T.display e.typ));
    let row =
      match T.repr e.typ.base with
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

and stage_context ctx : Verbs.context =
  let rec since before = function
    | rs when rs == before -> []
    | r :: rest -> r :: since before rest
    | [] -> []
  in
  { expression =
      (fun ?missing ?ordered ~rows row x ->
        let empty =
          T.known_presence
            (match (rows : Verbs.rows) with
             | Nonempty -> false
             | Possibly_empty -> true)
        in
        let before = !(ctx.pending) in
        let e =
          expr
            { ctx with
              columns = Some row
            ; missing = (if missing = None then ctx.env.missing else missing)
            ; empty
            ; enclosing = empty
            }
            x
        in
        if
          ordered = Some false
          && List.exists
               (fun (r : requirement) -> r.kind = Order)
               (since before !(ctx.pending))
        then
          fail
            x.span
            Unordered_slice
            "first and last need a row order. arrange the table, or establish one with \
             assert_key";
        e)
  ; table = (fun x -> table ctx x)
  ; missing = ctx.env.missing
  ; group_missing = ctx.env.group_missing
  }
;;

let policy_message ?helper reduction =
  let name = Prelude.name (Reduction reduction) in
  (match helper with
   | Some h -> h ^ " reduces a column that can be missing, through " ^ name ^ ". "
   | None -> name ^ " reads a column that can be missing. ")
  ^ "Say what to do with missing values: missing = skip ignores them, missing = keep \
     makes the result missing, missing = error stops the run"
;;

let decide (r : requirement) =
  match r.via with
  | _ when not (T.is_optional r.reduced) -> r.stamp, C.Decided C.Skip
  | Some (helper, site) ->
    Diagnostic.fail
      ~span:site
      ~related:
        [ r.origin, Prelude.name (Reduction r.reduction) ^ " reduces the column here" ]
      Missing_policy_required
      (policy_message ~helper r.reduction)
  | None when T.shape_now r.reduced.shape = Some Vector ->
    fail
      r.origin
      Missing_policy_required
      (Prelude.name (Reduction r.reduction)
       ^ " reads a vector that can hold None. Say what to do with them: missing = skip, \
          keep or error")
  | None -> fail r.origin Missing_policy_required (policy_message r.reduction)
;;

let close ctx (e : C.expr) =
  C.iter (fun x -> T.default_numbers x.typ) e;
  List.iter (fun (r : requirement) -> T.default r.reduced) !(ctx.pending);
  discharge
    (List.map
       decide
       (List.filter (fun (r : requirement) -> r.kind = Policy) (requirements ctx)))
    e
;;
