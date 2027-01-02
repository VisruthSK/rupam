open Syntax
module T = Types
module C = Draft
open Scope
open Terms
module Names = Set.Make (String)

(* What a guard has refined, as it was before. A reduction reads rows that the
   guard did not select. *)
type whole =
  { rows : T.row option
  ; unassumed : Types.t Fact.t
  ; refined : (string * binding * binding) list
  }

type ctx =
  { env : env
  ; level : int
  ; columns : T.row option
  ; selected : (Syntax.expr -> string list) option
  ; facts : Types.t Fact.t
  ; stage : Rows.t
  ; whole : whole option
  ; parameters : C.id list
  ; obligations : Types.t Fact.obligation list ref
  ; locals : (C.id * C.expr) list
  ; missing : C.policy option
  ; ledger : Requirement.ledger
  ; contextual : C.id list ref
  ; constants : (C.id * Prelude.row) list ref
  ; reduced : bool ref
  ; empty : T.presence_var
  ; enclosing : T.presence_var
  }

let helpers_of env (id : C.id) =
  Option.map
    (fun (h : helper) -> List.map (fun (p : parameter) -> p.id) h.parameters, h.body)
    (Scope.helper env id)
;;

let known_facts env facts =
  Fact.with_known
    (fun (id : C.id) -> Scope.Stamps.find_opt id.stamp env.known)
    (Fact.with_helpers (helpers_of env) facts)
;;

let context ?parameters ?(facts = Fact.draft) env =
  let scope =
    match parameters with
    | None -> T.known_presence true
    | Some _ -> T.fresh_presence 1
  in
  { env
  ; level = 1
  ; columns = None
  ; selected = None
  ; stage = Rows.none
  ; whole = None
  ; facts = known_facts env facts
  ; parameters = Option.value parameters ~default:[]
  ; obligations = ref []
  ; locals = []
  ; missing = env.missing
  ; ledger =
      Requirement.ledger
        ?parameters
        ~stamp:(fun () ->
          incr env.supply;
          !(env.supply))
        ()
  ; contextual = ref []
  ; constants = ref []
  ; reduced = ref false
  ; empty = scope
  ; enclosing = scope
  }
;;

let requirements ctx = Requirement.raised ctx.ledger
let obligations ctx = List.rev !(ctx.obligations)
let facts ctx = ctx.facts
let contextual ctx = !(ctx.contextual)
let constants ctx = !(ctx.constants)

let promised ctx row (v : C.expr) =
  let same (a : C.id) (b : C.id) = a.stamp = b.stamp in
  match v.node with
  | Variable id when List.exists (same id) ctx.parameters ->
    constrain v.span (fun () ->
      T.restrict ~at:v.span [ T.Scalar ] v.typ.shape;
      T.set_presence v.typ.presence false);
    if not (List.exists (fun (known, _) -> same id known) !(ctx.constants))
    then ctx.constants := (id, row) :: !(ctx.constants);
    true
  | _ -> false
;;

let scope ctx = ctx.empty
let close ctx e = Requirement.close ctx.ledger e
let surely_present t = T.presence_now t.T.presence = Some false

let holds_stored_names { T.levels; _ } =
  List.for_all (fun (tag, literal) -> literal = Text tag) levels
;;

let table_value span (t : C.table) =
  make span (T.single (Table (T.closed t.schema))) (C.table t)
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

let rec reads_stage (e : C.expr) =
  match e.node with
  | Column _ | Count -> true
  | _ -> List.exists reads_stage (C.children e)
;;

let captured ctx span name (value : C.expr) rows =
  if (not (Rows.same rows ctx.stage)) && reads_stage value
  then
    fail
      span
      Row_domain_mismatch
      (Printf.sprintf
         "%s reads the rows of another table stage, so it has no value at the rows of \
          this one. Bring it in with a join, or use a single value"
         name)
  else value
;;

let single (x : C.expr) =
  let p = parts x.span x.typ in
  constrain x.span (fun () -> T.restrict ~at:x.span [ T.Scalar ] p.shape);
  p
;;

(* A table's columns share their rows, which [ctx.empty] already accounts for. *)
let beside_reductions ctx operands =
  if ctx.columns = None && !(ctx.reduced)
  then beside ctx.env.defined ctx.locals ctx.level operands
  else List.map snd operands
;;

let unguarded ctx =
  match ctx.whole with
  | None -> ctx
  | Some { rows; unassumed; refined } ->
    let env =
      List.fold_left
        (fun env (name, inside, before) ->
           match lookup env name with
           | Some current when current == inside -> bind env name before
           | _ -> env)
        ctx.env
        refined
    in
    { ctx with env; columns = rows; facts = unassumed; whole = None }
;;

let row_shapes = [ T.Scalar; T.Column ]

let none level =
  { T.base = T.fresh_base level
  ; shape = T.fresh_shape ~allowed:row_shapes level
  ; presence = T.known_presence true
  ; order = T.fresh_order level
  }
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

let reduces_here (r, at) = at, Prelude.reduction_name r ^ " reduces here"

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

let names_of (env : Scope.env) (id : C.id) =
  let stands_for = function
    | Value value -> value.id.stamp = id.stamp
    | Inline { value = { node = Variable v; _ }; _ } -> v.stamp = id.stamp
    | _ -> false
  in
  env.names
  |> List.fold_left
       (fun (seen, found) (name, binding) ->
          if Names.mem name seen
          then seen, found
          else Names.add name seen, if stands_for binding then name :: found else found)
       (Names.empty, [])
  |> snd
;;

type taken =
  | Takes of C.expr
  | Passes
  | Undecided

let rec taken (x : C.expr) (pattern : C.pattern) body =
  match pattern, (C.inlined x).node with
  | Wildcard, _ -> Takes body
  | Bind id, _ -> Takes (C.substitute id x body)
  | Level name, Construct (tag, _) -> if name = tag then Takes body else Passes
  | Tag (name, patterns), Construct (tag, xs) ->
    if name <> tag
    then Passes
    else
      List.fold_left2
        (fun found pattern x ->
           match found with
           | Takes body -> taken x pattern body
           | Passes | Undecided -> found)
        (Takes body)
        patterns
        xs
  | _ -> Undecided
;;

let rec known_arm subject = function
  | { C.pattern; guard = None; body } :: rest ->
    (match taken subject pattern body with
     | Takes body -> Some body
     | Passes -> known_arm subject rest
     | Undecided -> None)
  | _ -> None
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
  | Type_literal _ ->
    fail span Wrong_arguments "A record type is written only as a reader's schema ="
  | Annotated
      ( { form =
            Call
              ( { form = Name (Bare, "Table"); _ }
              , [ (None, ({ form = List []; _ } as rows)) ] )
        ; _
        }
      , a )
    when lookup ctx.env "Table" = None ->
    empty_table span rows (annotation ctx.env [] ctx.level a)
  | Annotated (inner, a) ->
    let v = here inner in
    let t = annotation ctx.env [] ctx.level a in
    (match T.option_value t with
     | Some inner when T.presence_now v.typ.presence = Some false ->
       expect span inner (T.present v.typ)
     | _ -> expect span t v.typ);
    Option.iter (require ctx span v) (requirement ctx.env [] ctx.level a);
    v
  | Call ({ form = Name (Bare, "Some"); _ }, [ (None, v) ]) ->
    let v = here v in
    C.retype (T.optional v.typ) v
  | Call ({ form = Field ({ form = Name (Bare, m); _ }, f); _ }, args)
    when match lookup ctx.env m with
         | Some (Module _) -> true
         | _ -> false -> foreign ctx span m f args
  | Call ({ form = Field ({ form = Name (Bare, owner); _ }, tag); _ }, args)
    when declares_constructors ctx owner ->
    constructed ctx span { owner = Some owner; tag } args
  | Call (f, args) -> call ctx span f args
  | Pipe (v, { form = Call (f, args); _ }) -> call ctx span f ((None, v) :: args)
  | Pipe (v, f) -> call ctx span f [ None, v ]
  | Unary (op, v) -> unary ctx span op (here v)
  | Binary (And, a, b) ->
    let a = here a in
    binary ctx span And a (expr (refine_operand ctx a true) b)
  | Binary (Or, a, b) ->
    let a = here a in
    binary ctx span Or a (expr (refine_operand ctx a false) b)
  | Binary (op, a, b) -> compared ctx span op (here a) (here b)
  | Chain (first, links) ->
    chain ctx span (here first) (List.map (fun (op, x) -> op, here x) links)
  | If (c, a, b) -> conditional ctx span c a (fun ctx (_ : C.expr) -> expr ctx b)
  | Assert (c, message, body) ->
    conditional ctx span c body (fun ctx body ->
      let text = expr ctx message in
      let pt = parts text.span text.typ in
      expect_base text.span T.String pt.base;
      demand ctx ~reason:Condition text pt.presence;
      if C.shape text = Columnar
      then
        fail
          text.span
          Unsupported_feature
          "This message reads a column, but an `assert` has one message for all rows for \
           now. Write the rule that the values break, without a column";
      C.draft text.span body.typ (Halt text))
  | Member (v, set) ->
    let v = here v
    and set = here set in
    let pv = parts ~allowed:row_shapes span v.typ in
    text_beside_enum ctx.env pv.base set;
    expect_alike span (Nested (T.vector (T.single pv.base))) (Nested set.typ);
    (match ctx.columns, (C.inlined set).node with
     | None, _ | Some _, List _ -> ()
     | Some _, _ -> fail set.span Wrong_arguments "%in% needs a list of values");
    make (pointwise span ctx.level [ pv ] T.Bool) (Member (v, set))
  | Interpolate pieces -> interpolate ctx span pieces
  | Path pieces -> make (T.single Path) (Constant (Path (path ctx pieces)))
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
  | Field ({ form = Name (Bare, owner); _ }, tag) when declares_constructors ctx owner ->
    constructed ctx span { owner = Some owner; tag } []
  | Field (v, n) ->
    let v = here v in
    let t = T.fresh ctx.level in
    expect
      span
      (T.single (Record { fields = [ n, t ]; rest = Some (T.fresh_base ctx.level) }))
      v.typ;
    make t (Field (v, n))
  | Local (n, v, body) -> local ctx span n v body
  | Set (name, value, body) ->
    let setting = setting ~span name value in
    let missing =
      match setting with
      | Missing policy -> Some policy
      | Group_missing _ -> ctx.missing
    in
    expr { ctx with env = with_setting ctx.env setting; missing } body
  | Others ->
    fail
      span
      Unsupported_feature
      "`...` is every other column of a table, but only `select` takes it. Name the \
       columns here"
  | Spread name ->
    fail
      span
      Unsupported_feature
      (Printf.sprintf
         "`...%s` passes on a pack, but it is not the pack of a function around it, or \
          this call does not take columns. Write it in a call such as `count(...%s)`, in \
          a function with the parameter `...%s`"
         name
         name
         name)
  | Lambda (params, body) ->
    lambda ctx span params body (List.map (fun _ -> T.fresh ctx.level) params)
  | Match (subject, arms) -> match_ ctx span (here subject) arms
  | Match_present (subject, arms) -> match_present ctx span (here subject) arms
  | Fallback (a, b) -> Builtins.fallback ctx.level span (here a) (here b)
  | Sequence r ->
    let a = bound ctx Add (here r.first) r.first_edge.closed in
    let b = bound ctx Sub (here r.last) r.last_edge.closed in
    make (T.vector (T.single Int)) (Sequence (a, b))
  | Index (subject, selection) -> index ctx span (here subject) selection
  | Last -> fail span Wrong_arguments "end refers to the last position inside x[...]"
  | Tap _ ->
    fail
      span
      Unsupported_feature
      "Inspections like !view() belong to interactive pipelines at the prompt, not to \
       functions or scripts"
  | Range _ -> fail span R_range "`a:b` selects columns. For integers write `a..b`"
  | Formula _ ->
    fail
      span
      Unsupported_feature
      "Formulas (y ~ x) are reserved for the model and graphics libraries"

and conditional ctx span c a otherwise =
  let c = expr ctx c in
  let pc = parts c.span c.typ in
  expect_base c.span T.Bool pc.base;
  let a = expr (refine ctx c true) a in
  let a, b, t = common span a (otherwise (refine ctx c false) a) in
  let branches = [ parts span a.typ; parts span b.typ ] in
  let typ = pointwise ~ordered_as:branches span ctx.level (pc :: branches) t in
  close_scope ctx span typ.shape ~inside:[ c; a; b ];
  demand ctx ~reason:Condition c pc.presence;
  make span typ (If (c, a, b))

and local ctx span n v_syntax body =
  match lookup ctx.env n, v_syntax.form with
  | Some (Wrapper _), Lambda (names, value) ->
    let name, value = deconstruct n names value in
    bound_locally ctx span name value body
  | _ -> bound_locally ctx span n v_syntax body

and bound_locally ctx span n v_syntax body =
  let assumed =
    match v_syntax.form with
    | Annotated (_, a) -> requirement ctx.env [] ctx.level a
    | _ -> None
  in
  let known facts subject =
    match subject, assumed with
    | Some subject, Some interval -> Fact.restrict facts subject interval
    | _ -> facts
  in
  let inline v =
    expr
      { ctx with
        env = bind ctx.env n (Inline { value = v; rows = ctx.stage })
      ; facts = known ctx.facts (Fact.subject_of Fact.draft v)
      }
      body
  in
  match ctx.columns with
  | Some _ -> inline (expr ctx v_syntax)
  | None ->
    let v = expr { ctx with level = ctx.level + 1 } v_syntax in
    let is_table =
      match v.node with
      | Embedded _ -> true
      | _ -> false
    in
    if C.shape v = Columnar || is_table
    then inline v
    else (
      let id = fresh_id ctx.env n in
      Requirement.remember ctx.ledger id v;
      let scheme = T.generalize ctx.level v.typ in
      let body =
        expr
          { ctx with
            env = bind ctx.env n (Value { id; scheme })
          ; facts = known ctx.facts (Some (Variable id))
          ; locals = (id, C.replace ctx.locals v) :: ctx.locals
          }
          body
      in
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
      | _ -> Some (low r.first r.first_edge.closed)
    in
    make subject.typ (Slice (subject, first, high r.last r.last_edge.closed))
  | Element { form = Last; _ } -> make element (Element (subject, None))
  | Element i -> make element (Element (subject, Some (position ctx (here i))))
  | From (i, edge) -> make subject.typ (Slice (subject, Some (low i edge.closed), None))
  | Upto (i, edge) -> make subject.typ (Slice (subject, None, high i edge.closed))

and list ctx span (xs : C.expr list) =
  match xs with
  | [] -> make span (T.vector (T.fresh_element ctx.level)) (List [])
  | first :: rest ->
    let value =
      List.fold_left
        (fun t (x : C.expr) ->
           let _, _, t = common x.span (C.retype (T.single t) first) x in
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
    let order = followed span ctx.level ps in
    make span (T.vector { T.shape; presence; base = value; order }) (List xs)

and match_present ctx span (subject : C.expr) arms =
  match T.presence_now subject.typ.presence, subject.typ with
  | Some false, _ -> match_ ctx span subject arms
  | Some true, _ -> match_ ctx span subject (present_arms span arms)
  | None, typ ->
    let view = C.retype (T.present typ) subject in
    let present = match_ ctx span view arms in
    let presence = typ.presence in
    let none = make span { present.typ with presence } Absent in
    let arms =
      match present.node with
      | Match (_, arms) ->
        List.map (fun (a : C.arm) -> { a with pattern = Present a.pattern }) arms
      | _ -> assert false
    in
    make
      span
      { present.typ with
        presence = T.join_presence ctx.level [ presence; present.typ.presence ]
      }
      (Match (subject, { pattern = Missing; guard = None; body = none } :: arms))

and declares_constructors ctx owner =
  List.mem_assoc owner ctx.env.variants
  &&
  match lookup ctx.env owner with
  | Some (Constructor _ | Shared_constructor _) | None -> true
  | Some _ -> false

and constructed ctx span named args =
  match constructor ctx.env span named with
  | Some (Constructor { scheme; arity }) ->
    let tag = Scope.unaliased named.tag in
    let values = List.map (fun (_, a) -> expr ctx a) args in
    if List.length values <> arity
    then fail span Wrong_arguments (Printf.sprintf "%s takes %d fields" tag arity);
    (match T.instantiate ctx.level scheme with
     | { base = Arrow (params, result); _ } ->
       List.iter2 (fun p (v : C.expr) -> expect v.span p v.typ) params values;
       make span result (Construct (tag, values))
     | t -> make span t (Construct (tag, [])))
  | _ -> fail span Unknown_constructor ("Unknown constructor " ^ named.tag)

and name ctx span reference n =
  let make = make span in
  let lexical () =
    match lookup ctx.env n with
    | Some (Value { id; scheme }) ->
      Some (make (T.instantiate ctx.level scheme) (Variable id))
    | Some (Inline { value; rows }) -> Some (captured ctx span n value rows)
    | Some (Table_value { id; table }) ->
      Some (table_value span { table with source = Bound id; stages_rev = [] })
    | Some (Helper h) when h.shared ->
      Some (make (T.instantiate ctx.level h.scheme) (Variable h.id))
    | Some (Helper { constants = _ :: _; _ }) ->
      fail
        span
        Needs_constant
        (n
         ^ " takes a constant, so it can be called but not passed as a value. Pass a \
            function that calls it with the constant")
    | Some (Helper h) -> Some (passed ctx span n h)
    | Some (Constructor { scheme; arity = 0 }) ->
      Some (make (T.instantiate ctx.level scheme) (Construct (Scope.unaliased n, [])))
    | Some (Shared_constructor _) ->
      Some (constructed ctx span { owner = None; tag = n } [])
    | Some (Wrapper _) ->
      fail
        span
        Not_a_value
        (Printf.sprintf "%s wraps one value. As a function, write fn(x) %s(x)" n n)
    | Some (Table_function _ | Constructor _ | Contract _ | Module _) | None -> None
  in
  let known = Option.fold ~none:[] ~some:T.known ctx.columns in
  let n =
    match reference with
    | (Bare | Column) when not (List.mem_assoc n known) ->
      Terms.written_column span (List.map fst known) n
    | Bare | Column | Lexical -> n
  in
  let as_column t = make (T.column t) (C.Column n) in
  match reference, ctx.columns with
  | Column, Some row -> as_column (column ctx.level span row n)
  | Column, None -> fail span Unknown_column ("No table is in scope for $" ^ n)
  | Bare, Some _ when List.mem_assoc n known ->
    (match lexical () with
     | Some _ ->
       fail
         span
         Ambiguous_name
         (Printf.sprintf
            "%s is both a column and a binding. Write $%s for the column or ^%s for the \
             binding"
            n
            n
            n)
     | None -> as_column (List.assoc n known))
  | (Bare | Lexical), _ ->
    (match lexical (), ctx.columns with
     | Some v, _ -> v
     | None, Some row when reference = Bare && Option.is_some (T.field ctx.level row n) ->
       as_column (Option.get (T.field ctx.level row n))
     | None, _ ->
       (match Prelude.find n with
        | Some (Row row as b) ->
          (match Builtins.constant_argument row with
           | Some (what, written) -> Diagnostic.needs_constant span ~what ~written
           | None ->
             make (Signature.builtin ctx.level b) (Variable { name = n; stamp = 0 }))
        | Some (Library f) when Scope.library_helper ctx.env n <> None ->
          let h = Option.get (Scope.library_helper ctx.env n) in
          let params, result = Helper.declared ctx.level h in
          make
            (T.single (Arrow (params, result)))
            (Variable { name = Function.name f; stamp = 0 })
        | Some b ->
          make (Signature.builtin ctx.level b) (Variable { name = n; stamp = 0 })
        | None
          when List.mem_assoc n ctx.env.names
               || List.mem_assoc n ctx.env.library
               || Source.column_names n ->
          (match List.assoc_opt n ctx.env.library with
           | Some (Helper h) when not (List.mem_assoc n ctx.env.names) ->
             passed ctx span n (Helper.at span h)
           | _ ->
             fail
               span
               Not_a_value
               (n
                ^ " reads its table's columns, so it can be called but not passed as a \
                   value"))
        | None when List.mem_assoc n Syntax.taps ->
          fail
            span
            Unknown_name
            (Printf.sprintf "Unknown name: %s. Did you mean the inspection !%s()?" n n)
        | None ->
          let columns = List.map fst known in
          let names =
            List.map fst ctx.env.names
            @ Verb.names
            @ List.map fst Prelude.all
            @ (Prelude.enum_reorder :: List.map fst Prelude.enum_makers)
            @ List.map fst ctx.env.library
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
  let elementwise (t : T.t) =
    T.allows t.shape Scalar
    &&
    match T.repr t.base with
    | Arrow _ -> false
    | _ -> true
  in
  if h.requirements <> [] || not (List.for_all elementwise params)
  then ctx.contextual := ids @ !(ctx.contextual);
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

and established ctx (e : C.expr) truth =
  let facts = Fact.assume (known_facts ctx.env Fact.draft) e truth in
  let present = Fact.present_subjects facts in
  let found = ref [] in
  C.iter
    (fun (x : C.expr) ->
       match Fact.subject_of Fact.draft x with
       | Some s when List.exists (Fact.same s) present && not (List.memq x !found) ->
         found := x :: !found
       | _ -> ())
    e;
  !found

and require ctx span (v : C.expr) required =
  let actual = Fact.interval ctx.facts v in
  if not (Interval.subset actual ~of_:required)
  then
    fail
      span
      Refinement_required
      (Printf.sprintf
         "This value needs to lie in %s, but it is only known to lie in %s. Filter or \
          branch on the condition first"
         (Interval.notation required)
         (Interval.notation actual))

and refine ctx condition truth =
  refine_present ctx condition truth (established ctx condition truth)

(* The right operand of `and` also runs where the left is None. Only the parts of
   the left that cannot be None establish presence there. *)
and refine_operand ctx left truth =
  let rec definite (e : C.expr) truth =
    match e.node, truth with
    | Binary (And, a, b), true | Binary (Or, a, b), false ->
      definite a truth @ definite b truth
    | Unary (Not, a), _ -> definite a (not truth)
    | _ when T.presence_now e.typ.presence = Some false -> established ctx e truth
    | _ -> []
  in
  refine_present ctx left truth (definite left truth)

and refine_present ctx condition truth present =
  let facts = Fact.assume ctx.facts condition truth in
  let whole =
    Option.value
      ctx.whole
      ~default:{ rows = ctx.columns; unassumed = ctx.facts; refined = [] }
  in
  List.fold_left
    (fun ctx (x : C.expr) ->
       match x.node, ctx.columns with
       | Column name, Some row ->
         let fields =
           List.map (fun (n, t) -> n, if n = name then T.present t else t) row.fields
         in
         { ctx with columns = Some { row with fields } }
       | Variable id, _ ->
         let inside = Inline { value = C.retype (T.present x.typ) x; rows = ctx.stage } in
         List.fold_left
           (fun ctx name ->
              let whole =
                match ctx.whole, lookup ctx.env name with
                | Some whole, Some before ->
                  Some { whole with refined = (name, inside, before) :: whole.refined }
                | whole, _ -> whole
              in
              { ctx with env = bind ctx.env name inside; whole })
           ctx
           (names_of ctx.env id)
       | _ -> ctx)
    { ctx with facts; whole = Some whole }
    present

and unary ctx span op (v : C.expr) =
  let p = parts span v.typ in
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

and compared ctx span op (a : C.expr) (b : C.expr) =
  match op with
  | Equal | Not_equal | Less | Greater | Less_equal | Greater_equal ->
    let base (x : C.expr) = (parts x.span x.typ).base in
    text_beside_enum ctx.env (base b) a;
    text_beside_enum ctx.env (base a) b;
    binary ctx span op a b
  | _ -> binary ctx span op a b

and binary ctx span op (a : C.expr) (b : C.expr) =
  let level = ctx.level in
  let allowed =
    match op with
    | And | Or -> T.every
    | _ when vector_operator op || single_valued a.typ || single_valued b.typ -> T.every
    | _ -> row_shapes
  in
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
    | (Add | Sub), Var { contents = Unbound _ }, ((Duration | Period) as step) ->
      let kind : T.kind =
        match step with
        | Duration -> Date_or_duration
        | _ -> Date_or_period
      in
      expect_base span (T.fresh_base ~kind level) pa.base;
      a, b, pa.base
    | Sub, Var { contents = Unbound _ }, Date ->
      expect_base span T.Date pa.base;
      a, b, T.Int
    | (Add | Sub), _, Date | (Add | Sub), Date, _ ->
      fail
        span
        Type_mismatch
        "Dates take + or - with days(), months() or years(), and - with another Date"
    | (Add | Sub), (Duration | Period), _ -> common ~allowed span a b
    | (Add | Sub | Mul | Mod), _, _ ->
      number pa.base;
      number pb.base;
      common ~allowed span a b
    | _ ->
      let alike = op = Equal || op = Not_equal in
      let a, b, t = common ~allowed ~alike span a b in
      ( a
      , b
      , (match op with
         | And | Or ->
           expect_base span T.Bool t;
           T.Bool
         | Equal | Not_equal -> T.Bool
         | Less | Greater | Less_equal | Greater_equal ->
           tied span (parts a.span a.typ) (parts b.span b.typ);
           expect_base span (T.fresh_base ~kind:Comparable level) t;
           T.Bool
         | Add | Sub | Mul | Mod | Div | Power | Approx -> assert false) )
  in
  obligate
    ctx
    span
    (make
       span
       (pointwise span level (beside_reductions ctx [ a, pa; b, pb ]) value)
       (Binary (op, a, b)))

and obligate ctx span (e : C.expr) =
  List.iter (discharge ctx span) (Fact.obligation e);
  e

and discharge ctx span obligation =
  let obligation =
    match Fact.check ctx.facts obligation with
    | Proven -> obligation
    | Invalid | Unknown -> Fact.map_obligation (C.replace ctx.locals) obligation
  in
  match Fact.check ctx.facts obligation with
  | Proven -> ()
  | Invalid ->
    fail
      span
      Refinement_required
      (Printf.sprintf
         "This operation needs %s, but its operand is %s here, so it can never succeed"
         (Fact.requirement_text ctx.facts obligation)
         (Fact.known_text ctx.facts obligation))
  | Unknown ->
    let operands = Fact.operands obligation in
    if List.exists (C.mentions ctx.parameters) operands
    then ctx.obligations := obligation :: !(ctx.obligations)
    else if
      List.exists
        (C.exists (fun (e : C.expr) ->
           match e.node with
           | Foreign _ -> true
           | _ -> false))
        operands
    then
      fail
        span
        Refinement_required
        (Printf.sprintf
           "This operation needs %s, and its operand comes from a foreign call, so no \
            data can establish it. Filter or branch on the condition first"
           (Fact.requirement_text ctx.facts obligation))

and policy_option span option args =
  let given, others =
    List.partition (fun (label, _) -> label = Some (Configures (Plain option))) args
  in
  match given with
  | [] -> None, others
  | [ (_, p) ] -> Some (policy p), others
  | _ -> fail span Wrong_arguments (option ^ " is given twice")

and arguments ctx span callee args =
  let given, args = policy_option span "missing" args in
  let missing = if given = None then ctx.missing else given in
  ( missing
  , List.filter_map
      (function
        | None, a -> Some a
        | Some (Defines label), _ ->
          fail
            span
            Wrong_arguments
            (Printf.sprintf
               "Only table verbs declare columns with :=; pass %s with %s = ..."
               (label_name label)
               (label_name label))
        | Some (Configures label), _ ->
          fail
            span
            Unknown_option
            (callee ^ " takes no argument named " ^ label_name label))
      args )

and invalid_text (b : Prelude.builtin) args : Prelude.builtin * _ =
  let given, args =
    List.partition (fun (label, _) -> label = Some (Configures (Plain "invalid"))) args
  in
  match b, given with
  | _, [] -> b, args
  | Row (Parse (parsed, _)), [ (_, { form = Name (Bare, "none"); _ }) ] ->
    Row (Parse (parsed, Is_missing)), args
  | Row (Parse (parsed, _)), [ (_, { form = Name (Bare, "error"); _ }) ] ->
    Row (Parse (parsed, Fails)), args
  | Row (Parse _), (_, (x : Syntax.expr)) :: _ ->
    fail x.span Wrong_arguments "invalid = takes error or none"
  | _ -> b, given @ args

and convert ctx span n (target : Prelude.conversion) args =
  match target, args with
  | To_string, [ (None, value) ] ->
    let text =
      interpolate ctx span [ Slot { value; format = None; echo = None; written = "" } ]
    in
    (match text.node with
     | Text [ Shown (({ node = Nominal _; typ; _ } as inner), None) ]
       when T.repr typ.base = String -> C.respan span inner
     | _ -> text)
  | (To_int | To_float | To_bool | To_date | To_time), [ (None, value) ] ->
    let x = expr ctx value in
    let result (converted : C.expr) = C.respan span converted in
    (match target, T.repr (parts x.span x.typ).base with
     | _, Newtype { holds; _ } when T.display_base holds = n -> result (unwrapped x)
     | _, Enum enumeration -> stored ctx span n x enumeration
     | _, (Newtype { holds; _ } as nominal) ->
       fail
         x.span
         Type_mismatch
         (Printf.sprintf
            "%s() cannot convert %s, which wraps %s. Write %s(...) first"
            n
            (T.display_base nominal)
            (T.display_base holds)
            (T.display_base holds))
     | (To_bool | To_date | To_time), Var _ ->
       fail
         x.span
         Type_mismatch
         (Printf.sprintf
            "%s() unwraps a newtype over %s; give this value a type annotation"
            n
            n)
     | (To_bool | To_date | To_time), other ->
       fail
         x.span
         Type_mismatch
         (Printf.sprintf
            "%s() unwraps a newtype over %s, and this value is %s"
            n
            n
            (T.display_base other))
     | To_float, (Float | Int | Var _) -> result (to_float x)
     | To_float, Bool -> result (converted x T.Float)
     | _, Int -> result x
     | _, Bool -> result (converted x T.Int)
     | _, Float -> result (whole ctx x)
     | _, (Var { contents = Unbound { kind = Number; _ } } as base) ->
       expect_base x.span T.Int base;
       result x
     | _, Var _ ->
       fail
         x.span
         Type_mismatch
         "Int() takes a Bool or a whole Float; give this value a type annotation"
     | _, String ->
       fail
         x.span
         Type_mismatch
         (Printf.sprintf
            "%s() does not read text; use parse_%s"
            n
            (String.lowercase_ascii n))
     | _, other ->
       fail
         x.span
         Type_mismatch
         (Printf.sprintf "%s() cannot convert %s" n (T.display_base other)))
  | _ -> fail span Wrong_arguments (n ^ " takes 1 argument")

and stored ctx span target (x : C.expr) (enumeration : T.enumeration) =
  let holds = T.display_base (T.stored_base enumeration) in
  if holds <> target
  then
    fail
      x.span
      Type_mismatch
      (Printf.sprintf
         "%s stores %s values, so %s() does not apply"
         (T.display_base (Enum enumeration))
         holds
         target);
  stored_values ctx span x enumeration

and stored_values ctx span x { name; levels; _ } =
  let arm (tag, value) : Syntax.arm =
    { pattern = Tag ({ owner = Some name; tag }, [])
    ; guard = None
    ; body = { form = Literal value; span }
    }
  in
  match_present ctx span x (List.map arm levels)

and as_enum ctx span n invalid args =
  let row, args = invalid_text (Row (Parse (Stored_value [], invalid))) args in
  match row, args with
  | ( Row (Parse (_, invalid))
    , [ (None, value); (None, { form = Name (_, name); span = at }) ] ) ->
    let named =
      Diagnostic.locate at (fun () ->
        Terms.annotation ctx.env [] ctx.level (Named (name, [])))
    in
    (match T.repr named.base with
     | Enum enumeration ->
       Builtins.recoded
         (builtins ctx)
         span
         ~taking:(T.stored_base enumeration)
         ~mapping:enumeration.levels
         invalid
         enumeration
         (expr ctx value)
     | _ -> fail at Type_mismatch (name ^ " is not an enum"))
  | _ -> fail span Wrong_arguments (Enum_declaration.advice ~called:n args)

and enum_reorder ctx span n args =
  let at, levels, value =
    match args with
    | [ (None, value)
      ; (Some (Configures (Plain "levels")), { form = List levels; span })
      ]
    | [ (Some (Configures (Plain "levels")), { form = List levels; span })
      ; (None, value)
      ] -> span, levels, value
    | _ ->
      fail span Wrong_arguments (n ^ " takes one enum and levels = [..], listed in order")
  in
  let x = expr ctx value in
  match T.repr (parts x.span x.typ).base with
  | Enum source as base ->
    let level (l : Syntax.expr) =
      let given = expr ctx l in
      text_beside_enum ctx.env base given;
      match given.node with
      | Construct (tag, []) ->
        expect_base l.span base given.typ.base;
        tag
      | _ ->
        fail l.span Type_mismatch ("A level here is a value of " ^ T.display_base base)
    in
    let listing = List.map level levels in
    distinct_levels at listing;
    List.iter
      (fun (name, _) ->
         if not (List.mem name listing)
         then
           fail
             at
             Nonexhaustive_match
             (Printf.sprintf "levels leaves out %s. List every level once" name))
      source.levels;
    let order =
      T.known_order { (T.declared_order source) with listing; reordered = Some at }
    in
    make span { x.typ with order } (Convert x)
  | base ->
    fail
      x.span
      Type_mismatch
      ("enum_reorder takes an enum, and this value is " ^ T.display_base base)

and distinct_levels span names =
  if names = [] then fail span Wrong_arguments "An enum needs at least one level";
  let rec repeated = function
    | [] -> None
    | name :: rest -> if List.mem name rest then Some name else repeated rest
  in
  Option.iter
    (fun name -> fail span Duplicate_name ("The level " ^ name ^ " is listed twice"))
    (repeated names)

and wrap ctx span (newtype : T.newtype) args =
  match args with
  | [ (None, value) ] ->
    let x = expr ctx value in
    let p = parts x.span x.typ in
    let x =
      if newtype.holds = Float
      then to_float x
      else (
        expect_base x.span newtype.holds p.base;
        x)
    in
    Option.iter (require ctx x.span x) newtype.within;
    C.respan span (wrapped x newtype)
  | _ -> fail span Wrong_arguments (newtype.name ^ " wraps 1 value")

and whole ctx (x : C.expr) =
  let known = Fact.interval ctx.facts x in
  if not (Interval.whole known)
  then
    fail
      x.span
      Type_mismatch
      "Int() takes a Float known to be whole; apply round, floor, ceiling or trunc first";
  match Interval.as_point known with
  | Some value when Float.abs value > Integer.to_float Integer.max ->
    fail
      x.span
      Conversion_range
      (Printf.sprintf
         "%s is outside the Int range, %s"
         (C.constant_text (Float value))
         Integer.range)
  | _ -> converted x T.Int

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
     | None, _ when Source.mem n ->
       table_value span (Source.table ctx.env span n ~location:(location ctx) args)
     | None, (None, rows) :: rest when n = "Table" -> rows_table ctx span rows rest
     | None, (None, t) :: rest when n = "lookup" -> lookup_row ctx span t rest
     | None, (None, t) :: rest when n = "pull" -> pulled_column ctx span t rest
     | None, _ when n = "across_row" -> across_row ctx span args
     | None, [ (None, t) ] when Source.column_names n && lookup ctx.env n = None ->
       column_names ctx span t
     | None, _ when Source.column_names n && lookup ctx.env n = None ->
       fail span Wrong_arguments (n ^ " takes a table, " ^ n ^ "(t)")
     | None, _ -> named_call ctx span f n args)
  | _ -> apply_syntax ctx span f args

and rows_table ctx span (rows : Syntax.expr) rest =
  if rest <> [] then fail span Wrong_arguments "Table takes one vector of records";
  let fields (row : Syntax.expr) =
    match row.form with
    | Record fields -> row.span, fields
    | _ -> fail row.span Unsupported_feature "Write each row as a record, {name = value}"
  in
  match rows.form with
  | List [] ->
    fail
      rows.span
      Wrong_arguments
      "A table with no records has no columns to infer. Give its row type, as in t: \
       Table<{id: Int}> := Table([])"
  | List items ->
    let items = List.map fields items in
    let names = List.map fst (snd (List.hd items)) in
    if List.length names <> List.length (List.sort_uniq compare names)
    then fail rows.span Duplicate_name "A record repeats a field name";
    if names = []
    then fail rows.span Wrong_arguments "A record needs a field to make a table";
    List.iter
      (fun (span, fields) ->
         if List.sort compare (List.map fst fields) <> List.sort compare names
         then
           fail
             span
             Type_mismatch
             ("Every record of a table has the same fields. The first has "
              ^ String.concat ", " names))
      items;
    let column name : C.literal_column =
      let cells = List.map (fun (_, fields) -> expr ctx (List.assoc name fields)) items in
      if List.for_all (fun (c : C.expr) -> c.node = Absent) cells
      then
        fail
          rows.span
          Wrong_arguments
          (Printf.sprintf "Every record holds None for %s, so its type is unknown" name);
      List.iter
        (fun (c : C.expr) ->
           ignore (single c);
           ignore (Verbs.storable c.span c))
        cells;
      match (list ctx rows.span cells).node with
      | List cells ->
        let first = (List.hd cells).typ in
        let order =
          followed rows.span ctx.level (List.map (fun (c : C.expr) -> c.typ) cells)
        in
        let single = { (T.single (T.scalar first)) with order } in
        let typ =
          if List.exists (fun (c : C.expr) -> T.is_optional c.typ) cells
          then T.optional single
          else single
        in
        { column = name; holds = typ; cells }
      | _ -> assert false
    in
    let columns = List.map column names in
    table_value
      span
      { source = Rows columns
      ; stages_rev = []
      ; schema = List.map (fun (c : C.literal_column) -> c.column, c.holds) columns
      ; rest = None
      ; keys = []
      ; order = None
      ; restricted = []
      ; refinements = []
      ; relations = []
      }
  | _ ->
    fail
      rows.span
      Unsupported_feature
      "Table takes the records themselves, [{a = 1}, {a = 2}], not a vector by name"

and across_row ctx span args =
  match args, ctx.selected with
  | [ (None, selectors); (None, f) ], Some selected ->
    let column name : Syntax.expr =
      { form = Name (Column, name); span = selectors.span }
    in
    let values = List.map (fun name -> expr ctx (column name)) (selected selectors) in
    let of_one_row (x : C.expr) = C.retype (T.element x.typ) x in
    let shared = list ctx selectors.span (List.map of_one_row values) in
    let value = T.element shared.typ in
    (match T.repr value.base with
     | Enum _ ->
       fail selectors.span Unsupported_feature "across_row does not take enum columns yet"
     | _ -> ());
    let values =
      List.map
        (fun (x : C.expr) ->
           match T.repr value.base, T.repr x.typ.base with
           | Float, Int -> to_float x
           | _ -> x)
        values
    in
    let facts = known_facts ctx.env Fact.draft in
    let body =
      expr
        { ctx with
          columns = Some (T.closed [ C.row_value, T.column value ])
        ; selected = None
        ; stage = Rows.fresh ()
        ; whole = None
        ; facts = Fact.with_rows ~nonempty:true facts
        ; reduced = ref false
        ; empty = T.known_presence false
        ; enclosing = T.known_presence false
        }
        ((Verbs.application ~taking:"across_row takes" f).apply (column C.row_value))
    in
    if T.shape_now body.typ.shape <> Some Scalar
    then
      fail
        f.span
        Scalar_required
        "across_row needs one value for each row, so its function must reduce, as mean \
         and fn(x) max(x) - min(x) do";
    let row = (List.hd values).typ in
    let typ = { row with base = body.typ.base; presence = body.typ.presence } in
    make span typ (Rowwise { values; body })
  | [ (None, _); (None, _) ], None ->
    fail
      span
      Column_required
      "across_row reads the columns of a table, so it belongs in a verb such as mutate"
  | _ ->
    fail
      span
      Wrong_arguments
      "across_row takes the columns and one function, as in \
       across_row(starts_with(\"quiz\"), mean)"

and empty_table span (rows : Syntax.expr) (t : T.t) =
  let fields =
    match T.repr t.base with
    | Table row -> T.known row
    | _ -> fail span Type_mismatch ("Table([]) is a table, not " ^ T.display t)
  in
  if fields = []
  then fail rows.span Wrong_arguments "A table needs a column. Name one in its row type";
  let column (name, (typ : T.t)) : C.literal_column =
    let holds = Verbs.storable rows.span (make rows.span typ Absent) in
    if not (single_valued holds)
    then
      fail
        rows.span
        Unsupported_column_type
        (T.display holds ^ " values cannot be stored in a column yet");
    { column = name; holds; cells = [] }
  in
  let columns = List.map column fields in
  table_value
    span
    { source = Rows columns
    ; stages_rev = []
    ; schema = List.map (fun (c : C.literal_column) -> c.column, c.holds) columns
    ; rest = None
    ; keys = []
    ; order = None
    ; restricted = []
    ; refinements = []
    ; relations = []
    }

and lookup_row ctx span t rest =
  let t = table ctx t in
  match rest with
  | [ ( Some (Configures (Plain key | Quoted key) | Defines (Plain key | Quoted key))
      , value )
    ] ->
    let key = Terms.written_column span (C.names t) key in
    let typ =
      match List.assoc_opt key t.schema with
      | Some typ -> typ
      | None -> fail span Unknown_column ("No column named " ^ key)
    in
    if not (C.unique t [ key ])
    then
      fail
        span
        Not_a_key
        (Printf.sprintf
           "lookup returns one row, and nothing shows that %s is a key of this table. \
            Check it first with assert_key(%s)"
           key
           key);
    if t.restricted <> []
    then
      fail
        span
        Restricted_output
        ("This row would show restricted columns: " ^ String.concat ", " t.restricted);
    let value = expr { ctx with columns = None } value in
    ignore (single value);
    expect_base value.span (T.scalar typ) (T.scalar value.typ);
    let column = make span (T.column typ) (Column key) in
    let optional = T.is_optional typ || T.is_optional value.typ in
    let same = T.column (T.single Bool) in
    let matches =
      make
        span
        (if optional then T.optional same else same)
        (Binary (Equal, column, value))
    in
    make
      span
      (T.optional (T.single (Record (T.closed t.schema))))
      (C.lookup (C.add_stage span (Filter matches) t))
  | _ ->
    fail span Wrong_arguments "lookup takes a table and one key, lookup(t, k = value)"

and column_names ctx span t =
  let t = table ctx t in
  if t.rest <> None
  then
    fail
      span
      Unsupported_feature
      "This table may have more columns than its type names, so col_names cannot list \
       them";
  let name n = make span (T.single String) (Constant (Text n)) in
  make span (T.vector (T.single String)) (List (List.map name (C.names t)))

and pulled_column ctx span t rest =
  match rest with
  | [ (None, column) ] ->
    let t = table ctx t in
    let column : Syntax.expr =
      match column.form with
      | Name (((Bare | Column) as reference), name) ->
        { column with
          form = Name (reference, Terms.written_column column.span (C.names t) name)
        }
      | _ -> column
    in
    let t = Verbs.pull (stage_context ctx) span t column in
    let typ = T.element (snd (List.hd t.schema)) in
    make span (T.vector typ) (C.pull t)
  | _ -> fail span Wrong_arguments "pull takes a table and one column, pull(t, column)"

and named_call ctx span f n args =
  let given_to (h : helper) =
    let names = List.map (fun (p : parameter) -> p.name) h.parameters in
    let missing, syntax = arguments ctx span n (Arguments.placed span n names args) in
    takes span n (List.length h.parameters) syntax;
    let ranged (t : T.t) (x : Syntax.expr) =
      match x.form, T.repr t.base with
      | Sequence r, Record { fields; _ } when Range.named (List.map fst fields) ->
        Range.written r x
      | _ -> x
    in
    missing, List.map2 ranged (Scope.parameter_types h) syntax
  in
  let helper (h : helper) =
    let missing, syntax = given_to h in
    let read (t : T.t) = expr (if T.allows t.shape Scalar then ctx else unguarded ctx) in
    helper_call ctx span n h (List.map2 read (Scope.parameter_types h) syntax) ~missing
  in
  match lookup ctx.env n, Prelude.find n, List.assoc_opt n ctx.env.library with
  | None, None, Some (Helper h) -> helper (Helper.at span h)
  | None, None, Some (Table_function template) ->
    expand ctx span n (Template.at span template) args
  | None, None, None when Builtins.window n <> None ->
    let given, args =
      List.partition (fun (label, _) -> label = Some (Configures (Plain "missing"))) args
    in
    let kind = Option.get (Builtins.window n) in
    let missing =
      match kind, given with
      | (Rank | Cumulative _), (_, p) :: _ -> Some (policy p)
      | (Rank | Cumulative _), [] -> ctx.missing
      | (Lag | Lead | Row_number), [] -> None
      | (Lag | Lead | Row_number), _ :: _ ->
        fail span Unknown_option (n ^ " takes no argument named missing")
    in
    Builtins.windowed (builtins (unguarded ctx)) span n kind ~missing args
  | None, None, None when Prelude.conversion n <> None ->
    convert ctx span n (Option.get (Prelude.conversion n)) args
  | None, None, None when Prelude.enum_maker n <> None ->
    obligate ctx span (as_enum ctx span n (Option.get (Prelude.enum_maker n)) args)
  | None, None, None when n = Prelude.enum_reorder -> enum_reorder ctx span n args
  | None, Some b, _ ->
    let b, args = invalid_text b args in
    let missing, values =
      match b, Scope.library_helper ctx.env n with
      | Library f, Some h
        when Function.signature f = None && List.length args = List.length h.parameters ->
        given_to h
      | _ -> arguments ctx span n args
    in
    let values =
      match b with
      | Row Absolute -> List.map path_literal values
      | _ -> values
    in
    let read =
      match b with
      | Reduction _ -> unguarded ctx
      | Row _ | Library _ | Coalesce -> ctx
    in
    obligate ctx span (Builtins.apply (builtins read) span n b ~missing values)
  | Some (Helper h), _, _ -> helper h
  | Some (Table_function template), _, _ -> expand ctx span n template args
  | Some (Wrapper newtype), _, _ -> wrap ctx span newtype args
  | Some (Constructor _ | Shared_constructor _), _, _ ->
    constructed ctx span { owner = None; tag = n } args
  | _ -> apply_syntax ctx span f args

and apply_syntax ctx span f args =
  let callee = expr ctx f in
  apply ctx span callee (List.map (fun (_, a) -> expr ctx a) args)

and helper_call ctx span n (h : helper) values ~missing =
  let values = List.map2 (constant_passed ctx h) h.parameters values in
  let copy = T.instantiation ctx.level h.scheme in
  let params, result = Helper.signature h copy in
  let arguments =
    List.mapi (fun i argument -> i, argument) (List.combine h.parameters params)
  in
  let integer i = T.repr (List.nth values i : C.expr).typ.base = Int in
  let promoted, others = List.partition (fun (i, _) -> integer i) arguments in
  let values =
    List.map
      (fun (i, (p, param)) ->
         i, pass ctx param (List.nth values i) ~on_scalar:(column_required n p h))
      (others @ promoted)
    |> List.sort (fun (i, _) (j, _) -> Int.compare i j)
    |> List.map snd
  in
  List.iter
    (fun ((required_id : C.id), required) ->
       List.iter2
         (fun (p : parameter) (argument : C.expr) ->
            if p.id.stamp = required_id.stamp
            then require ctx argument.span argument required)
         h.parameters
         values)
    h.requires;
  let bound = List.combine (List.map (fun (p : parameter) -> p.id) h.parameters) values in
  List.iter
    (fun o -> discharge ctx span (Fact.map_obligation (C.replace bound) o))
    h.obligations;
  if h.shared
  then (
    enter_helper ctx span copy h;
    make span result (Use { used = h.id; given = values; instance = None }))
  else instance ctx span n h copy values ~missing

and constant_passed ctx h p (v : C.expr) =
  match Scope.constant_role h p with
  | None -> v
  | Some row ->
    let constant c base = C.remake ~typ:(T.single base) v (Constant c) in
    (match constant_value ctx v, row with
     | Some (Text s), Detect -> constant (Regex (Regex.exactly s)) T.Regex
     | Some (Text s), Absolute -> constant (Path s) T.Path
     | Some c, _ -> C.remake v (Constant c)
     | None, _ when promised ctx row v -> v
     | None, _ ->
       (match Builtins.constant_argument row with
        | Some (what, written) -> Diagnostic.needs_constant v.span ~what ~written
        | None -> invalid_arg "Infer.constant_passed: a row without a constant"))

and expand ctx span n (template : template) args =
  let given_group, args =
    if template.pack = None then None, args else policy_option span "group_missing" args
  in
  let fixed = List.length template.params in
  let declares = function
    | Some (Defines _), _ -> template.pack <> None
    | _ -> false
  in
  let given_missing, syntax =
    arguments ctx span n (List.filter (fun a -> not (declares a)) args)
  in
  let packed =
    let rec after n = function
      | (None, _) :: rest when n > 0 -> after (n - 1) rest
      | ((None, _) as a) :: rest -> a :: after n rest
      | a :: rest when declares a -> a :: after n rest
      | _ :: rest -> after n rest
      | [] -> []
    in
    after fixed args
  in
  let syntax = List.filteri (fun i _ -> template.pack = None || i < fixed) syntax in
  if template.pack = None
  then takes span n fixed syntax
  else if List.length syntax < fixed
  then
    fail
      span
      Wrong_arguments
      (Printf.sprintf
         "`%s` is given %s, but it takes at least %d before its columns. Give it the \
          others"
         n
         (Display.count (List.length syntax) "argument")
         fixed);
  (match template.pack with
   | Some { columns = Named_columns; _ } ->
     List.iter
       (function
         | None, (x : Syntax.expr) ->
           fail
             x.span
             Wrong_arguments
             (Printf.sprintf
                "`%s` has no new name, but `%s` takes only named columns. Write \
                 `new_name := %s`"
                (Format.expression x)
                n
                (Format.expression x))
         | Some _, _ -> ())
       packed
   | Some { columns = Any_columns; _ } | None -> ());
  if given_group <> None && packed = []
  then
    fail
      span
      Group_missing_without_by
      (Printf.sprintf
         "`group_missing` says what happens to missing groups, but `%s` has no column to \
          group by. Add a column, or leave `group_missing` out"
         n);
  let expansion = Template.expand ctx.env template syntax packed in
  let missing =
    match expansion.closure.missing with
    | Some _ as set -> set
    | None -> given_missing
  in
  let env =
    List.fold_left
      (fun env (p, x) -> bind env p (Inline { value = expr ctx x; rows = ctx.stage }))
      { expansion.closure with
        inputs = ctx.env.inputs
      ; supply = ctx.env.supply
      ; elaborated = ctx.env.elaborated
      ; missing
      ; group_missing =
          (match expansion.closure.group_missing, given_group with
           | (Some _ as set), _ | None, (Some _ as set) -> set
           | None, None -> ctx.env.group_missing)
      ; binding = ctx.env.binding
      ; pending_rev = ctx.env.pending_rev
      }
      expansion.tables
  in
  expr
    { ctx with
      env
    ; missing
    ; columns = Option.map (fun _ -> T.closed []) ctx.columns
    ; ledger = Requirement.outside ctx.ledger
    }
    expansion.body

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
    tied v.span pp pv;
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
  let discharge =
    Requirement.instantiate
      ctx.ledger
      ~via:(name, span)
      ~parameters:(List.map (fun (p : parameter) -> p.id) h.parameters)
      ~arguments:values
      ~copy
      ~missing
      h.requirements
  in
  if h.requirements <> [] then ctx.reduced := true;
  let body = discharge (Helper.body ctx.env h copy values) in
  let body = if h.constants = [] then body else Builtins.settle (builtins ctx) body in
  make span body.typ (Use { used = h.id; given = values; instance = Some body })

and bound ctx op (x : C.expr) closed =
  let x = position ctx x in
  if closed
  then x
  else (
    let int = T.single Int in
    make x.span int (Binary (op, x, make x.span int (Constant (Int Integer.one)))))

and position ctx (x : C.expr) =
  let p = single x in
  expect_base x.span T.Int p.base;
  demand ctx ~reason:Position x p.presence;
  x

and present_arms span arms =
  { Syntax.pattern = Pliteral Absent
  ; guard = None
  ; body = { Syntax.form = Literal Absent; span }
  }
  :: List.map
       (fun (a : Syntax.arm) ->
          { a with pattern = Tag ({ owner = None; tag = "Some" }, [ a.pattern ]) })
       arms

and foreign ctx span m f args =
  let values = List.map (fun (_, a) -> expr ctx a) args in
  match m, f, values with
  | "polars", "sqrt", [ v ] ->
    let v = to_float v in
    make span v.typ (Foreign ("polars", "sqrt", [ v ]))
  | _ -> fail span Unknown_name (Printf.sprintf "%s has no function %s" m f)

and path_literal (x : Syntax.expr) =
  match x.form with
  | Literal (Text s) -> { x with form = Path [ Text_piece s ] }
  | Interpolate pieces -> { x with form = Path pieces }
  | _ -> x

and location ctx (x : Syntax.expr) =
  match x.form with
  | Literal (Text s) -> s
  | Interpolate pieces | Path pieces -> path ctx pieces
  | _ ->
    let e = expr ctx x in
    expect x.span (T.single Path) e.typ;
    (match constant_value ctx e with
     | Some c -> C.constant_text c
     | None -> Diagnostic.needs_constant e.span ~what:"A file path" ~written:"p\"...\"")

and path ctx pieces =
  String.concat
    ""
    (List.map
       (function
         | Syntax.Text_piece s -> s
         | Placeholder _ -> invalid_arg "Infer.path: the frontend rejects placeholders"
         | Slot { value; format = Some _; _ } ->
           fail
             value.span
             Unsupported_feature
             "A path piece takes no format spec; compute the text before the path"
         | Slot { value; echo; format = None; _ } ->
           let e = expr ctx value in
           (match constant_value ctx e with
            | Some c -> Option.value echo ~default:"" ^ C.constant_text c
            | None ->
              Diagnostic.needs_constant
                e.span
                ~what:"A piece of a path"
                ~written:"text or a number"))
       pieces)

and constant_value ctx (e : C.expr) : C.constant option =
  match (C.inlined e).node with
  | Constant c -> Some c
  | _ -> Option.bind (known_value ctx e) (Constant.literal e.typ)

and known_value ctx (e : C.expr) : Constant.value option =
  match Scope.evaluate ctx.env e with
  | Value v -> Some v
  | Fails d -> raise (Diagnostic.Error d)
  | Unknown when C.shape e = Columnar -> None
  | Unknown ->
    (match T.repr (T.scalar e.typ), Interval.as_point (Fact.interval ctx.facts e) with
     | Int, Some f -> Some (Int (Integer.of_int (Float.to_int f)))
     | Float, Some f -> Some (Float f)
     | _ -> None)

and interpolate ctx span pieces =
  let piece = function
    | Placeholder _ -> invalid_arg "Infer.interpolate: the frontend rejects placeholders"
    | Text_piece s -> [ C.Fixed s ], []
    | Slot { value; format; echo; _ } ->
      let v = unwrapped (expr ctx value) in
      let p = parts ~allowed:row_shapes v.span v.typ in
      let number = Option.map (fun f -> C.Number_format f) format in
      let format : C.format option =
        match T.repr p.base, format with
        | (Int | Float), _ -> number
        | (Var _ | Bool | String | Path | Date | Time | Regex | Enum _), None -> None
        | Var _, Some _ ->
          expect_base span (T.fresh_base ~kind:Number ctx.level) p.base;
          number
        | String, Some f when not (String.exists (fun c -> String.contains "dfeg%" c) f)
          -> number
        | Date, Some f ->
          (match Date_format.parse f with
           | Ok picture -> Some (Date_picture picture)
           | Error problem -> fail v.span Bad_interpolation problem)
        | _, Some _ ->
          fail v.span Type_mismatch "A format spec like ::.2f applies to numbers"
        | t, None -> fail v.span Type_mismatch ("Cannot interpolate " ^ T.display_base t)
      in
      ( Option.to_list (Option.map (fun e -> C.Fixed e) echo) @ [ C.Shown (v, format) ]
      , [ p ] )
  in
  let pieces, shown = List.split (List.map piece pieces) in
  make
    span
    (pointwise span ctx.level (List.concat shown) T.String)
    (Text (List.concat pieces))

and pattern_interval ~integral (p : C.pattern) =
  let value = function
    | C.Int i | Number i -> Some (Integer.to_float i)
    | Float f -> Some f
    | _ -> None
  in
  match p with
  | Between (low, high) ->
    let side make = function
      | None -> Some (Interval.top ~integral)
      | Some (c, closed) -> Option.map (fun v -> make ~integral ~closed v) (value c)
    in
    (match
       ( side (fun ~integral ~closed v -> Interval.above ~integral ~closed v) low
       , side (fun ~integral ~closed v -> Interval.below ~integral ~closed v) high )
     with
     | Some l, Some h -> Some (Interval.meet l h)
     | _ -> None)
  | Equals c -> Option.map (Interval.point ~integral) (value c)
  | Named (_, p) | Present p | Unwrapped p -> pattern_interval ~integral p
  | _ -> None

and pattern_exclusions ~integral (p : C.pattern) =
  match p with
  | Either ps -> List.concat_map (pattern_exclusions ~integral) ps
  | Named (_, p) | Present p | Unwrapped p -> pattern_exclusions ~integral p
  | _ -> Option.bind (pattern_interval ~integral p) Interval.complement |> Option.to_list

and bound_whole subject (p : C.pattern) =
  match p with
  | Bind id | Named (id, _) -> Some (id, subject)
  | Present p -> bound_whole subject p
  | Unwrapped p -> bound_whole (unwrapped subject) p
  | _ -> None

and restrict_subject facts (subject : C.expr) interval =
  match Fact.subject_of Fact.draft subject with
  | Some s -> Fact.restrict facts s interval
  | None -> facts

and match_ ctx span (subject : C.expr) syntax_arms =
  let level = ctx.level in
  let result = T.fresh_base level in
  let ps =
    match subject.node with
    | Tuple xs ->
      (* Several subjects lift together, each seen one element at a time. *)
      let each = List.map (fun (x : C.expr) -> parts x.span x.typ) xs in
      let seen = List.map (fun p -> { p with T.shape = T.known_shape T.Scalar }) each in
      { (T.single (Tuple seen)) with shape = (pointwise span level each result).shape }
    | _ -> parts span subject.typ
  in
  let view = { ps with shape = T.known_shape T.Scalar } in
  let shaped (t : T.t) =
    match T.shape_now t.shape, T.shape_now ps.shape with
    | (Some Scalar | None), _ -> { t with shape = ps.shape }
    | _, Some Scalar -> t
    | _ -> { (T.single (Nested t)) with shape = ps.shape }
  in
  let integral = T.representation (T.scalar subject.typ) = Int in
  let excluded = ref [] in
  let arms =
    List.map
      (fun (arm : Syntax.arm) ->
         let p, vars = Pattern.check ctx.env level span view arm.pattern in
         let within = pattern_interval ~integral p in
         let ctx =
           let assumed =
             List.fold_left
               (fun facts i -> restrict_subject facts subject i)
               ctx.facts
               (Option.to_list within @ !excluded)
           in
           let ctx = { ctx with facts = assumed } in
           match bound_whole subject p with
           | Some (id, value) ->
             { ctx with
               facts =
                 Fact.restrict ctx.facts (Variable id) (Fact.interval ctx.facts subject)
             ; locals = (id, C.replace ctx.locals value) :: ctx.locals
             }
           | None -> ctx
         in
         if arm.guard = None then excluded := pattern_exclusions ~integral p @ !excluded;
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
                let pg = parts g.span g.typ in
                expect_base g.span T.Bool pg.base;
                demand inner ~reason:Guard g pg.presence;
                g)
             arm.guard
         in
         let body =
           expr
             (match guard with
              | Some g -> refine inner g true
              | None -> inner)
             arm.body
         in
         let pb = parts body.span body.typ in
         expect_base body.span result pb.base;
         { C.pattern = p; guard; body }, pb)
      syntax_arms
  in
  let uncovered =
    Exhaustive.uncovered
      ~within:(Fact.interval ctx.facts subject)
      ctx.env
      level
      view
      syntax_arms
  in
  match uncovered, List.map fst arms with
  | Some p, _ ->
    fail
      span
      Nonexhaustive_match
      ("Non-exhaustive match. Missing case " ^ Format.pattern p)
  | ( None
    , [ { C.pattern = Unwrapped (Bind id); guard = None; body = { node = Variable v; _ } }
      ] )
    when id.stamp = v.stamp -> C.respan span (unwrapped subject)
  | None, matched ->
    let chosen =
      match T.repr result with
      | Table _ -> known_arm subject matched
      | _ -> None
    in
    (match chosen with
     | Some table -> C.respan span table
     | None ->
       make
         span
         (let bodies = List.map snd arms in
          pointwise ~shaped:[ ps ] ~ordered_as:bodies span level bodies result)
         (Match (subject, matched)))

and table ctx (x : Syntax.expr) : C.table =
  let e = expr { ctx with columns = None; stage = Rows.none } x in
  match e.node with
  | Embedded (Transform (Table t)) -> t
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
    ; stages_rev = []
    ; schema = row.fields
    ; rest = Option.map T.single row.rest
    ; keys = []
    ; order = None
    ; restricted = []
    ; refinements = []
    ; relations = []
    }
  | (Match _ | If _)
    when match T.repr e.typ.base with
         | Table _ -> true
         | _ -> false ->
    fail
      x.span
      Unsupported_feature
      "This chooses between two tables by a value that is known only when the program \
       runs. Choose by a constant or by an option of the call, or put the condition in \
       `filter`"
  | _ -> fail x.span Not_a_table ("Expected a table, found " ^ T.display e.typ)

and builtins ctx : Builtins.context =
  { level = ctx.level
  ; in_table = ctx.columns <> None
  ; ledger = ctx.ledger
  ; empty = ctx.empty
  ; expr = expr ctx
  ; lambda = lambda ctx
  ; locals = ctx.locals
  ; reduced = ctx.reduced
  ; defined = ctx.env.defined
  ; library = Scope.library_helper ctx.env
  ; constant = constant_value ctx
  ; promised = promised ctx
  }

and stage_context ctx : Verbs.context =
  { expression =
      (fun ?missing ?(hidden = []) ?(earlier = []) ~rows (table : C.table) x ->
        let empty =
          T.known_presence
            (match (rows : Verbs.rows) with
             | Nonempty -> false
             | Possibly_empty -> true)
        in
        let stage = Rows.fresh () in
        let env =
          List.fold_left
            (fun env (name, value) -> bind env name (Inline { value; rows = stage }))
            ctx.env
            (List.rev earlier)
        in
        expr
          { ctx with
            env
          ; columns = Some (Draft.row table)
          ; selected = Some (Verbs.row_columns (stage_context ctx) ~hidden table)
          ; stage
          ; whole = None
          ; facts =
              Fact.with_rows
                ~nonempty:(rows = Nonempty)
                (known_facts ctx.env (Fact.of_table table))
          ; missing = (if missing = None then ctx.env.missing else missing)
          ; empty
          ; enclosing = empty
          }
          x)
  ; facts = (fun table -> known_facts ctx.env (Fact.of_table table))
  ; table = (fun x -> table ctx x)
  ; missing = ctx.env.missing
  ; group_missing = ctx.env.group_missing
  ; scalar = (fun x -> expr { ctx with columns = None } x)
  ; constant = (fun x -> constant_value ctx (expr { ctx with columns = None } x))
  ; levels =
      (fun t name ->
        match C.table_of (close ctx (table_value (C.table_span t) t)) with
        | Some t -> ctx.env.inputs.levels ctx.env (Lower.table ctx.env t) name
        | None -> assert false)
  }
;;

let stored_columns ctx span (t : C.table) =
  List.fold_left
    (fun (t : C.table) (name, (typ : T.t)) ->
       match T.repr (T.present typ).base with
       | Enum enumeration when not (holds_stored_names enumeration) ->
         let column = make span (T.column typ) (Column name) in
         let within = { ctx with columns = Some (Draft.row t) } in
         let value = stored_values within span column enumeration in
         Verbs.assign (stage_context ctx) span t ~by:[] name value
       | _ -> t)
    t
    t.schema
;;
