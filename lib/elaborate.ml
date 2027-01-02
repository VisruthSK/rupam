open Syntax
module T = Types
module D = Draft
module C = Program
open Scope
open Terms

let settled env ctx e =
  let e = Lower.expr env e in
  let contextual = Infer.contextual ctx in
  let kept (x : C.expr) =
    match x.node with
    | Lambda (ids, _) ->
      List.exists
        (fun (id : C.id) -> List.exists (fun (c : C.id) -> c.stamp = id.stamp) contextual)
        ids
    | _ -> false
  in
  if contextual <> [] && C.exists kept e
  then
    fail
      e.span
      Not_a_value
      "A function that reduces its argument as a column can be called, or passed to a \
       function that calls it, but not kept or shown as a value";
  e
;;

let finish env ctx e = settled env ctx (Infer.close ctx e)

let parameter_type env (p : Syntax.parameter) =
  let shaped ?allowed (t : T.t) =
    if T.shape_now t.shape = Some Scalar
    then { t with shape = T.fresh_shape ?allowed 1 }
    else t
  in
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

let rec mentions_arrow (t : T.t) =
  match T.repr t.base with
  | Arrow _ -> true
  | Nested t -> mentions_arrow t
  | Tuple ts | Variant (_, ts) -> List.exists mentions_arrow ts
  | Record row | Table row -> List.exists (fun (_, t) -> mentions_arrow t) row.fields
  | Int
  | Float
  | Bool
  | String
  | Path
  | Date
  | Time
  | Regex
  | Duration
  | Period
  | Enum _
  | Newtype _
  | Var _ -> false
;;

let rec scalar_compatible (t : T.t) =
  (match T.shape_now t.shape with
   | Some Column -> false
   | Some (Scalar | Vector) -> true
   | None -> T.allows t.shape Scalar)
  &&
  match T.repr t.base with
  | Nested t -> scalar_compatible t
  | Tuple ts | Variant (_, ts) -> List.for_all scalar_compatible ts
  | Arrow (ts, t) -> List.for_all scalar_compatible (t :: ts)
  | Record row | Table row -> List.for_all (fun (_, t) -> scalar_compatible t) row.fields
  | Int
  | Float
  | Bool
  | String
  | Path
  | Date
  | Time
  | Regex
  | Duration
  | Period
  | Enum _
  | Newtype _
  | Var _ -> true
;;

let helper env name (params : Syntax.parameter list) body =
  let declared =
    List.map
      (fun (p : Syntax.parameter) -> p.name, fresh_id env p.name, parameter_type env p)
      params
  in
  let inner =
    List.fold_left
      (fun env (n, id, t) -> bind env n (Value { id; scheme = T.mono t }))
      env
      declared
  in
  let requires =
    List.filter_map
      (fun ((p : Syntax.parameter), (_, id, _)) ->
         Option.bind p.annotation (fun a ->
           Option.map (fun interval -> id, interval) (requirement env [] 1 a)))
      (List.combine params declared)
  in
  let facts =
    List.fold_left
      (fun facts (id, interval) -> Fact.restrict facts (Variable id) interval)
      Fact.draft
      requires
  in
  let ctx =
    Infer.context ~parameters:(List.map (fun (_, id, _) -> id) declared) ~facts inner
  in
  let body = Infer.expr ctx body in
  let requirements = Infer.requirements ctx in
  let types = List.map (fun (_, _, t) -> t) declared in
  let arrow = T.single (Arrow (types, body.typ)) in
  let scope = Helper.flag (Infer.scope ctx) in
  let reduced = List.map (fun (r : Requirement.t) -> r.reduced) requirements in
  let results =
    List.filter_map
      (fun (r : Requirement.t) -> Option.map Helper.flag r.result)
      requirements
  in
  T.simplify_presences 0 ~kept:((arrow :: scope :: reduced) @ results);
  let inside = ref [] in
  D.iter (fun (x : D.expr) -> inside := x.typ :: !inside) body;
  let scheme = T.generalize_over 0 arrow ((scope :: !inside) @ reduced) in
  let id = fresh_id env name in
  let needs_specialization =
    D.exists
      (fun (x : D.expr) ->
         match x.node with
         | Convert inner -> T.generic 0 x.typ || T.generic 0 inner.typ
         | Text pieces ->
           List.exists
             (function
               | D.Shown (value, _) -> T.generic 0 value.typ
               | Fixed _ -> false)
             pieces
         | Construct (_, fields) ->
           List.exists (fun (field : D.expr) -> T.generic 0 field.typ) fields
         | Binary ((Equal | Not_equal), a, _) -> T.generic 0 a.typ
         | If (c, a, b) ->
           (* The branches may be whole vectors that one condition picks from. *)
           let tested = entries [] c in
           List.exists (fun id -> not (List.mem id tested)) (entries [] a @ entries [] b)
         | _ -> false)
      (Helper.host_promoted body)
  in
  let shifts_generically =
    List.exists
      (fun v ->
         match !v with
         | T.Unbound { kind = Date_or_duration | Date_or_period; _ } -> true
         | Unbound _ | Link _ -> false)
      scheme.quantified
  in
  let shared =
    (not
       (List.exists (fun (r : Requirement.t) -> r.kind = Requirement.Policy) requirements))
    && (not (List.exists mentions_arrow types))
    && scalar_compatible arrow
    && (not needs_specialization)
    && (not shifts_generically)
    && Infer.contextual ctx = []
    && Infer.constants ctx = []
  in
  let helper =
    { id
    ; parameters = List.map (fun (name, id, _) -> { name; id }) declared
    ; scheme
    ; body
    ; requirements
    ; requires
    ; constants = Infer.constants ctx
    ; obligations = Infer.obligations ctx
    ; empty = Infer.scope ctx
    ; shared
    }
  in
  let env = bind env name (Helper helper) in
  env, if shared then [ C.Define (id, Lower.helper env helper) ] else []
;;

let function_ env name params body =
  if Template.defines env params body
  then bind env name (Table_function (Template.define env params body)), []
  else helper env name params body
;;

let piped verb (x : Syntax.expr) =
  match x.form with
  | Call ({ form = Name (Bare, v); _ }, (None, t) :: rest) when v = verb -> Some (t, rest)
  | Pipe (t, { form = Call ({ form = Name (Bare, v); _ }, rest); _ }) when v = verb ->
    Some (t, rest)
  | _ -> None
;;

let public span (t : D.table) =
  if t.restricted = []
  then t
  else (
    let visible = List.filter (fun n -> not (List.mem n t.restricted)) (D.names t) in
    if visible = []
    then
      fail
        span
        Restricted_output
        "Every column is restricted, so there is nothing to show";
    { (D.add_stage span (Select visible) t) with
      schema = List.filter (fun (n, _) -> List.mem n visible) t.schema
    ; order =
        D.project_order t (List.map (fun name -> Option.get (D.column_id t name)) visible)
    })
;;

let evaluate env (x : Syntax.expr) =
  let ctx = Infer.context env in
  let shown t = Infer.table_value x.span (public x.span t) in
  let finish = finish env ctx in
  match piped (Verb.output Write_parquet).name x, piped (Verb.output Print).name x with
  | Some (t, [ (None, target) ]), _ ->
    let table = Infer.stored_columns ctx x.span (Infer.table ctx t) in
    [ C.Write (finish (shown table), Infer.location ctx target) ]
  | _, Some (t, []) -> [ C.Show (finish (shown (Infer.table ctx t))) ]
  | _ ->
    let e = Infer.expr ctx x in
    (match e.node with
     | Embedded (Transform (Table t)) -> [ C.Show (finish (shown t)) ]
     | _ -> [ C.Show (finish e) ])
;;

let type_parameters params = List.map (fun n -> n, T.fresh_element 1) params

let fresh_type env name =
  if List.mem_assoc name env.types
  then Diagnostic.fail Duplicate_name ("Duplicate type " ^ name)
;;

let declare_type env name t = { env with types = (name, T.generalize 0 t) :: env.types }

let constructor_owners env tag =
  List.rev env.variants
  |> List.filter_map (fun (owner, tags) ->
    if List.mem_assoc tag tags then Some owner else None)
;;

let duplicate_constructor name =
  Diagnostic.fail Duplicate_name ("Duplicate constructor " ^ name)
;;

let fresh_constructor env name =
  let wraps = function
    | n, Wrapper _ -> n = name
    | _ -> false
  in
  if List.exists wraps env.names then duplicate_constructor name
;;

let derives_comparable constraints =
  List.iter
    (fun c ->
       if c <> "comparable"
       then Diagnostic.fail Wrong_arguments ("deriving takes only comparable, not " ^ c))
    constraints;
  constraints <> []
;;

let newtype env name body constraints =
  fresh_type env name;
  fresh_constructor env name;
  if constructor_owners env name <> [] then duplicate_constructor name;
  if Prelude.conversion name <> None
  then Diagnostic.fail Duplicate_name (name ^ " is a built-in type");
  let t = annotation env [] 1 body in
  let holds = T.repr t.base in
  let plain = T.shape_now t.shape = Some Scalar && not (T.is_optional t) in
  if not (plain && List.mem holds Source.column_bases)
  then
    Diagnostic.fail
      Wrong_arguments
      "A newtype wraps one required Int, Float, Bool, String, Date or Time";
  let wrapped : T.newtype =
    { name
    ; holds
    ; comparable = derives_comparable constraints
    ; within = requirement env [] 1 body
    }
  in
  bind (declare_type env name (T.single (Newtype wrapped))) name (Wrapper wrapped)
;;

let stored_constant : Syntax.literal -> D.constant = function
  | Int s ->
    (match Integer.of_string s with
     | Some i -> Number i
     | None ->
       Diagnostic.fail
         Int_range
         ("Integer literal is outside the Int range " ^ Integer.range))
  | literal -> constant (Lexing.dummy_pos, Lexing.dummy_pos) literal
;;

let levels name (constructors : Syntax.variant list) =
  let value (c : Syntax.variant) =
    Option.value c.stored ~default:(Syntax.Text c.constructor)
  in
  let values = List.map (fun c -> stored_constant (value c)) constructors in
  let same_type a b =
    match (a : D.constant), (b : D.constant) with
    | Number _, Number _ | Float _, Float _ | Text _, Text _ | Bool _, Bool _ -> true
    | _ -> false
  in
  let rec distinct = function
    | [] -> true
    | v :: rest -> (not (List.mem v rest)) && distinct rest
  in
  if not (List.for_all (same_type (List.hd values)) values)
  then
    Diagnostic.fail
      Type_mismatch
      (Printf.sprintf
         "The stored values of %s have different types. A constructor without one stores \
          its name"
         name);
  if not (distinct values)
  then Diagnostic.fail Duplicate_name ("Two constructors of " ^ name ^ " store one value");
  List.map (fun (c : Syntax.variant) -> c.constructor, value c) constructors
;;

let variant env name params (constructors : Syntax.variant list) constraints =
  fresh_type env name;
  let ps = type_parameters params in
  let enumerated =
    ps = [] && List.for_all (fun (c : Syntax.variant) -> c.fields = []) constructors
  in
  if
    (not enumerated)
    && List.exists (fun (c : Syntax.variant) -> c.stored <> None) constructors
  then
    Diagnostic.fail
      Wrong_arguments
      "Stored values belong to an enum, whose constructors have no fields";
  let ordered = derives_comparable constraints in
  if ordered && not enumerated
  then
    Diagnostic.fail
      Wrong_arguments
      "deriving (comparable) belongs to an enum, whose constructors have no fields, or \
       to a newtype";
  let t =
    T.single
      (if enumerated
       then Enum { name; levels = levels name constructors; ordered }
       else Variant (name, List.map snd ps))
  in
  let env =
    declare_type env name (if ps = [] then t else T.single (Arrow (List.map snd ps, t)))
  in
  let tags =
    List.fold_left
      (fun tags { Syntax.constructor = tag; fields; _ } ->
         fresh_constructor env tag;
         if List.mem_assoc tag tags then duplicate_constructor tag;
         let args = List.map (fun (_, a) -> annotation env ps 1 a) fields in
         (tag, T.generalize 0 (if args = [] then t else T.single (Arrow (args, t))))
         :: tags)
      []
      constructors
    |> List.rev
  in
  let constructor env tag scheme arity =
    match constructor_owners env tag with
    | [] -> Constructor { scheme; arity }
    | owners -> Shared_constructor (owners @ [ name ])
  in
  let bound =
    List.fold_left2
      (fun inner (tag, scheme) (c : Syntax.variant) ->
         bind inner tag (constructor env tag scheme (List.length c.fields)))
      env
      tags
      constructors
  in
  ( { bound with variants = (name, tags) :: env.variants }
  , [ C.Variant
        ( name
        , List.map
            (fun (c : Syntax.variant) -> c.constructor, List.length c.fields)
            constructors )
    ] )
;;

let rec declaration env (d : Syntax.declaration) =
  let unwraps name =
    match lookup env name with
    | Some (Wrapper _) -> true
    | _ -> false
  in
  let taken_apart name names value =
    let name, value = deconstruct name names value in
    declaration env (Let (name, None, value))
  in
  match d with
  | Let (name, Some params, body) when unwraps name ->
    if List.exists (fun (p : Syntax.parameter) -> p.annotation <> None) params
    then fail body.span Wrong_arguments "A pattern names values without their types";
    taken_apart name (List.map (fun (p : Syntax.parameter) -> p.name) params) body
  | Let (name, None, { form = Lambda (names, body); _ }) when unwraps name ->
    taken_apart name names body
  | Let (name, Some params, body) -> function_ env name params body
  | Let (name, None, { form = Lambda (params, body); _ }) ->
    function_
      env
      name
      (List.map (fun name -> { Syntax.name; annotation = None }) params)
      body
  | Let (name, None, ({ form = Local _ | Set _; _ } as block)) ->
    let inner, items = block_items env name block in
    let binding =
      match lookup inner name with
      | Some binding -> binding
      | None -> Diagnostic.fail Unknown_name ("Unknown name: " ^ name)
    in
    ( { (bind env name binding) with known = inner.known; constants = inner.constants }
    , items )
  | Let (name, None, x) ->
    let ctx = Infer.context { env with binding = Some name } in
    let draft = Infer.close ctx (Infer.expr ctx x) in
    let e = settled env ctx draft in
    let id = fresh_id env name in
    let binding =
      match D.table_of (D.inlined draft) with
      | Some table ->
        let schema =
          List.map (fun (name, typ) -> name, T.resolve (T.element typ)) table.schema
        in
        Table_value { id; table = { table with schema } }
      | None -> Value { id; scheme = T.generalize 0 (T.resolve draft.typ) }
    in
    let interval = Fact.interval (Infer.facts ctx) draft in
    let env =
      if
        Fact.numeric Fact.draft draft.typ
        && D.shape draft <> Columnar
        && not (Interval.is_top interval)
      then { env with known = Scope.Stamps.add id.stamp interval env.known }
      else env
    in
    let env =
      match Infer.constant_value ctx draft with
      | Some c -> { env with constants = Scope.Stamps.add id.stamp c env.constants }
      | None -> env
    in
    bind env name binding, [ C.Define (id, e) ]
  | Evaluate x -> env, evaluate env x
  | Alias (name, params, body) ->
    fresh_type env name;
    let ps = type_parameters params in
    let env =
      declare_type env name (T.single (Arrow (List.map snd ps, annotation env ps 1 body)))
    in
    let env = { env with aliases = (name, (params, body)) :: env.aliases } in
    ( (match requirement env ps 1 body with
       | Some interval -> { env with refined = (name, interval) :: env.refined }
       | None -> env)
    , [] )
  | Type (name, params, constructors, constraints) ->
    variant env name params constructors constraints
  | Newtype (name, body, constraints) -> newtype env name body constraints, []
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
    let path = Location.absolute ~root:env.directory path in
    bind env n (Contract (env.inputs.contract path)), []
  | Setting (name, value) -> with_setting env (setting name value), []

and block_items env name (x : Syntax.expr) =
  match x.form with
  | Local (local, value, rest) ->
    let env, items = declaration env (Let (local, None, value)) in
    let env, more =
      block_items
        { env with pending_rev = List.rev_append items env.pending_rev }
        name
        rest
    in
    env, items @ more
  | Set (setting_name, value, rest) ->
    block_items (with_setting env (setting ~span:x.span setting_name value)) name rest
  | _ -> declaration env (Let (name, None, x))
;;

let item env (i : Syntax.item) =
  Work.record Items_elaborated;
  Diagnostic.locate i.span (fun () -> declaration env i.declaration)
;;

let program env declarations =
  List.fold_left
    (fun (env, items) d ->
       let env, more = item env d in
       { env with pending_rev = List.rev_append more env.pending_rev }, items @ more)
    (env, [])
    declarations
;;

let reading env (p : Syntax.parameter) body element =
  let id = fresh_id env p.name in
  let env = bind env p.name (Value { id; scheme = T.mono (T.vector element) }) in
  let ctx = Infer.context env in
  id, finish env ctx (Infer.expr ctx body)
;;

let reads env p body element =
  match reading env p body element with
  | (_ : C.id * C.expr) -> true
  | exception Diagnostic.Error _ -> false
;;

let defined env params body (h : helper) : Scope.defined =
  let copy = T.instantiation 1 h.scheme in
  let inputs, result = Helper.signature h copy in
  List.iter (fun input -> T.unify input (T.column (T.single Float))) inputs;
  T.unify (Helper.scope copy h) (T.single Bool);
  { base = T.repr result.base
  ; of_one_value = T.presence_now result.presence = Some false
  ; counts_truth = List.for_all (fun p -> reads env p body (T.single Bool)) params
  }
;;

let library =
  let rec unplaced (x : Syntax.expr) =
    { (Syntax.map unplaced x) with span = Lexing.dummy_pos, Lexing.dummy_pos }
  in
  let define (env : Scope.env) (i : Syntax.item) =
    match i.declaration with
    | Let (name, Some _, _) when Builtins.window name <> None -> env
    | Let (name, Some params, body) ->
      let body = unplaced body in
      let bound = lookup (fst (function_ env name params body)) name in
      (match bound, Prelude.find name with
       | _, Some (Reduction (Defined d)) when Definition.positional d -> env
       | Some (Helper h), Some (Reduction _) ->
         let h = { h with shared = false } in
         { env with defined = (name, defined env params body h) :: env.defined }
       | Some (Helper h), (Some (Library _) | None) ->
         { env with library = (name, Helper { h with shared = false }) :: env.library }
       | Some (Table_function _ as f), None ->
         { env with library = (name, f) :: env.library }
       | _, Some (Row _ | Coalesce) ->
         invalid_arg ("Elaborate.library: " ^ name ^ " is built in")
       | _ -> invalid_arg "Elaborate.library: a function binds its name")
    | _ -> invalid_arg "Elaborate.library: the library defines functions"
  in
  lazy
    (let env = Scope.empty ~library:[] ~defined:[] ~directory:"." ~strict:true () in
     (* A program's stamps count up from 0, so these never meet them. *)
     env.supply := -0x4000_0000;
     let env =
       List.fold_left define env (Frontend.read ~file:"library.rp" Standard.source)
     in
     List.rev env.library, env.defined)
;;

let environment ?inputs ~directory ~strict () =
  let library, defined = Lazy.force library in
  Scope.empty ?inputs ~library ~defined ~directory ~strict ()
;;

let definition name policy =
  let items = Frontend.read ~file:"library.rp" Standard.source in
  List.find_map
    (fun (i : Syntax.item) ->
       match i.declaration with
       | Let (n, Some [ p ], body) when n = name ->
         let env = environment ~directory:"." ~strict:true () in
         Some
           (reading
              { env with missing = Some policy }
              p
              body
              (T.optional (T.single Float)))
       | _ -> None)
    items
;;

let window_definition f ~element policy =
  let found (i : Syntax.item) =
    match i.declaration with
    | Let (name, Some (p :: rest), body) when name = Window_function.name f ->
      let env = environment ~directory:"." ~strict:true () in
      let env = { env with missing = Some policy } in
      let value = T.optional (T.single element) in
      let given =
        List.mapi
          (fun i (p : Syntax.parameter) ->
             p.name, fresh_id env p.name, if i = 0 then T.single T.Int else value)
          rest
      in
      let env =
        List.fold_left
          (fun env (name, id, typ) -> bind env name (Value { id; scheme = T.mono typ }))
          env
          given
      in
      let ids = List.map (fun (_, id, _) -> id) given in
      let ctx = Infer.context ~parameters:ids env in
      let typ = T.optional (T.column (T.single element)) in
      Some (ids, finish env ctx (Infer.window_body ctx p.name typ body))
    | _ -> None
  in
  List.find_map found (Frontend.read ~file:"library.rp" Standard.source) |> Option.get
;;

let builtins () =
  let library = fst (Lazy.force library) in
  Source.names
  @ List.filter_map
      (fun (n, b) ->
         match b with
         | Prelude.Coalesce ->
           Some
             ( n
             , "(a?, ..., a?, a) -> a; the first present argument, or a? when every \
                argument is optional" )
         | _ when List.mem_assoc n library -> None
         | b -> Some (n, T.display (Signature.builtin 1 b)))
      Prelude.all
  @ List.filter_map
      (fun (n, b) ->
         match b with
         | Helper h -> Some (n, Scope.signature h)
         | _ -> Option.map (fun shown -> n, shown) (Scope.describe b))
      library
;;
