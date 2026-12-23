open Syntax
module T = Types
module C = TransformIR
open Scope
open Terms

let is_list (t : T.t) = T.shape_now t.shape = Some Vector

let element_base (t : T.t) =
  (if is_list t then Option.value (T.vector_element t) ~default:t else t).base
;;

let list_element t = Option.value (T.vector_element t) ~default:t
let scalar (x : C.expr) = C.shape x = Scalar && not (is_list x.typ)

let seal (e : C.expr) : C.expr =
  let typ = T.resolve e.typ in
  let node : C.node =
    match e.node with
    | Constant (Number i) ->
      (match T.repr (T.scalar typ) with
       | Int -> Constant (Int i)
       | Float -> Constant (Float (Integer.to_float i))
       | _ -> Constant (Number i))
    | Convert x ->
      (match T.repr (T.scalar x.typ), T.repr (T.scalar typ) with
       | Int, Int | Float, Float -> x.node
       | _ -> e.node)
    | Table t ->
      Table
        { t with
          schema = List.map (fun (n, typ) -> n, T.resolve (T.element typ)) t.schema
        }
    | node -> node
  in
  { e with node; typ }
;;

let sealed span typ node = seal (make span typ node)

let rec static_length (x : C.expr) =
  match (C.inlined x).node with
  | List xs -> Some (List.length xs)
  | Each ((_, first) :: _, _) -> static_length first
  | Let (_, _, body) -> static_length body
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
  make span (T.vector body.typ) (Each (bound, body))
;;

(* The bindings around a loop over elements, and the loop. *)
let rec outside (e : C.expr) =
  match e.node with
  | Let (id, v, body) ->
    (match outside body with
     | lets, ({ C.node = Each _; _ } as loop) -> (id, v) :: lets, loop
     | _ -> [], e)
  | _ -> [], e
;;

type operand =
  { value : C.expr
  ; vectors : bool
  ; strict : bool
  }

let operands (e : C.expr) =
  let one vectors strict value = { value; vectors; strict } in
  match e.node with
  | Binary (op, a, b) ->
    let vectors = vector_operator op || is_list e.typ
    and strict = op <> And && op <> Or in
    Some
      ( [ one vectors strict a; one vectors strict b ]
      , function
        | [ a; b ] -> C.Binary (op, a, b)
        | _ -> assert false )
  | Unary (op, x) ->
    Some
      ( [ one true true x ]
      , function
        | [ x ] -> C.Unary (op, x)
        | _ -> assert false )
  | Builtin (row, xs) ->
    let params, _ = Builtins.signature 1 row in
    let flags =
      if List.length params = List.length xs
      then List.map Builtins.elementwise params
      else List.map (fun _ -> false) xs
    in
    let strict = row <> Present && row <> Absent in
    Some
      ( List.map2 (fun vectors x -> one vectors strict x) flags xs
      , fun xs -> C.Builtin (row, xs) )
  | Member (v, set) ->
    Some
      ( [ one false true v ]
      , function
        | [ v ] -> C.Member (v, set)
        | _ -> assert false )
  | Text pieces ->
    let shown =
      List.filter_map
        (function
          | C.Shown (x, _) -> Some (one false true x)
          | Fixed _ -> None)
        pieces
    in
    let rec rebuild values = function
      | [] -> []
      | C.Fixed s :: rest -> C.Fixed s :: rebuild values rest
      | Shown (_, format) :: rest ->
        (match values with
         | v :: values -> C.Shown (v, format) :: rebuild values rest
         | [] -> assert false)
    in
    Some (shown, fun values -> C.Text (rebuild values pieces))
  | Convert x ->
    Some
      ( [ one true true x ]
      , function
        | [ x ] -> C.Convert x
        | _ -> assert false )
  | If (c, a, b) ->
    let vector = T.shape_now c.typ.shape = Some Vector in
    Some
      ( [ one vector true c; one vector false a; one vector false b ]
      , function
        | [ c; a; b ] -> C.If (c, a, b)
        | _ -> assert false )
  | Coalesce (a, b) ->
    Some
      ( [ one true false a; one true false b ]
      , function
        | [ a; b ] -> C.Coalesce (a, b)
        | _ -> assert false )
  | _ -> None
;;

let without_missing (arms : C.arm list) =
  List.filter_map
    (fun (arm : C.arm) ->
       match arm.pattern with
       | Missing -> None
       | Present pattern -> Some { arm with pattern }
       | _ -> Some arm)
    arms
;;

let rec expr env (e : C.expr) : C.expr =
  let go = expr env in
  match e.node with
  | Variable id ->
    (match Scope.helper env id, T.repr e.typ.base with
     | Some h, Arrow (params, result) when h.shared ->
       let ids = List.map (fun (p : parameter) -> fresh_id env p.name) h.parameters in
       let args =
         List.map2 (fun (id : C.id) typ -> sealed e.span typ (C.Variable id)) ids params
       in
       let body = call_shared env { e with typ = result } h e args in
       if C.integer_arithmetic body
       then seal { e with node = Lambda (ids, body) }
       else seal e
     | _ -> seal e)
  | Constant _ | Absent | Column _ | Count -> seal e
  | Table t -> seal { e with node = Table (C.map_table go t) }
  | Lookup t -> seal { e with node = Lookup (C.map_table go t) }
  | Convert x when T.repr (element_base x.typ) = T.repr (element_base e.typ) -> go x
  | Binary _ | Unary _ | Builtin _ | Member _ | Text _ | Convert _ | If _ | Coalesce _ ->
    let e = C.map go e in
    (match e.node with
     | If (c, a, b) when (not (is_list c.typ)) && C.shape c = Columnar -> guarded e c a b
     | _ ->
       (match operands e with
        | Some (operands, build) -> lift env e operands build
        | None -> seal e))
  | Match (subject, arms) ->
    let subject = go subject in
    let arms =
      if T.presence_now subject.typ.presence = Some false
      then without_missing arms
      else arms
    in
    let columnar =
      C.shape subject = Columnar
      ||
      match subject.node with
      | Tuple xs -> List.exists (fun x -> C.shape x = Columnar) xs
      | _ -> false
    in
    let subjects =
      match subject.node with
      | Tuple xs -> xs
      | _ -> [ subject ]
    in
    if
      (not columnar)
      && is_list e.typ
      && List.exists (fun (x : C.expr) -> is_list x.typ) subjects
    then vector_match env e subject subjects arms
    else if columnar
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
      decide e.span subject arms e.typ)
    else seal { e with node = Match (subject, C.map_arms go arms) }
  | Call { body = Some body; _ } -> go body
  | Call { helper; args; body = None; _ } ->
    let args = List.map go args in
    (match Scope.helper env helper with
     | Some h ->
       let f =
         sealed
           e.span
           (T.single (Arrow (List.map (fun (a : C.expr) -> a.typ) args, e.typ)))
           (Variable helper)
       in
       call_shared env e h f args
     | None -> invalid_arg "A helper call names a helper that is not in scope")
  | Apply ({ node = Lambda (ids, body); _ }, args) when List.length ids = List.length args
    ->
    let args = List.map go args in
    go
      (List.fold_right2
         (fun id (arg : C.expr) (body : C.expr) ->
            sealed e.span body.typ (Let (id, arg, body)))
         ids
         args
         body)
  | Apply (f, args) ->
    let f =
      match f.node with
      | Variable _ -> seal f
      | _ -> go f
    and args = List.map go args in
    (match f.node with
     | Variable id ->
       (match Scope.helper env id with
        | Some h when h.shared -> call_shared env e h f args
        | _ -> seal { e with node = Apply (f, args) })
     | _ -> seal { e with node = Apply (f, args) })
  | Let (id, v, body) ->
    let v = go v in
    if C.shape v = Columnar || C.columns v <> []
    then go (C.replace [ id, v ] body)
    else seal { e with node = Let (id, v, go body) }
  | Reduce (r, d, x) ->
    let x =
      match go x with
      | { node = Convert inner; _ } when is_list inner.typ -> inner
      | x -> x
    in
    if scalar x
    then
      fail
        e.span
        Column_required
        (Prelude.reduction_name r
         ^ " reduces a single value here, because the expression it reads does not \
            depend on any column");
    seal { e with node = Reduce (r, d, x) }
  | _ -> seal (C.map go e)

and guarded (e : C.expr) c a b =
  let guard selects (x : C.expr) =
    match x.node with
    | Guarded _ -> x
    | _ when C.reduces x -> seal { x with node = Guarded (selects, x) }
    | _ -> x
  in
  let a = guard c a
  and b = guard (sealed c.span c.typ (Unary (Not, c))) b in
  let chosen = seal { e with node = If (c, a, b) } in
  if T.is_optional c.typ
  then (
    let typ = T.optional e.typ in
    sealed
      e.span
      typ
      (If
         ( sealed c.span (T.column (T.single Bool)) (Builtin (Absent, [ c ]))
         , sealed e.span typ Absent
         , seal { chosen with typ } )))
  else chosen

and lift env (e : C.expr) operands (build : C.expr list -> C.node) =
  let over_vector o = o.vectors && is_list o.value.typ in
  let over_absence o = o.strict && scalar o.value && T.is_optional o.value.typ in
  let bind test name retype operands =
    let bound, operands =
      List.split
        (List.map
           (fun o ->
              if test o
              then (
                match o.value.node with
                | C.Each (bound, element) -> bound, { o with value = element }
                | _ ->
                  let id = fresh_id env name in
                  ( [ id, o.value ]
                  , { o with
                      value = sealed o.value.span (retype o.value.typ) (C.Variable id)
                    } ))
              else [], o)
           operands)
    in
    List.concat bound, operands
  in
  let values = List.map (fun o -> o.value) in
  if List.exists over_vector operands
  then (
    (* A reduction runs once, outside the loop over elements. *)
    let once o =
      if over_vector o
      then (
        let lets, value = outside o.value in
        lets, { o with value })
      else if o.strict && scalar o.value && C.reduces o.value && C.columns o.value = []
      then (
        let id = fresh_id env "reduced" in
        [ id, o.value ], { o with value = { o.value with node = Variable id } })
      else [], o
    in
    (* None is one value for every element, whatever shape its context gave it. *)
    let single o =
      match o.value.node with
      | Absent when is_list o.value.typ ->
        { o with value = { o.value with typ = list_element o.value.typ } }
      | _ -> o
    in
    let operands = List.map single operands in
    let lets, operands = List.split (List.map once operands) in
    let bound, elements = bind over_vector "element" list_element operands in
    let elements = List.map (fun o -> { o with vectors = false }) elements in
    let body = lift env { e with typ = list_element e.typ } elements build in
    List.fold_right
      (fun (id, v) (body : C.expr) -> { body with node = C.Let (id, v, body) })
      (List.concat lets)
      (seal { (each e.span bound body) with typ = e.typ }))
  else if C.shape e = Scalar && T.is_optional e.typ && List.exists over_absence operands
  then (
    let bound, operands = bind over_absence "v" T.present operands in
    sealed
      e.span
      (T.optional e.typ)
      (Lift (bound, seal { e with node = build (values operands); typ = T.present e.typ })))
  else seal { e with node = build (values operands) }

and call_shared env (e : C.expr) (h : helper) f args =
  let instance args =
    let copy, params = Helper.closed h in
    List.iter2
      (fun p (a : C.expr) ->
         T.unify p (if T.is_optional p then T.optional a.typ else a.typ))
      params
      args;
    let body = Helper.body env h copy args in
    C.iter (fun x -> T.default x.typ) body;
    seal { (expr env body) with typ = e.typ }
  in
  if List.exists (fun x -> C.shape x = Columnar) args
  then instance args
  else
    lift
      env
      e
      (List.map2
         (fun (vectors, strict) value -> { value; vectors; strict })
         (Helper.lifts h)
         args)
      (fun values ->
         match f.C.node with
         | Variable helper ->
           let named, operands =
             List.split
               (List.map
                  (fun (value : C.expr) ->
                     match value.node with
                     | Constant _ | Variable _ | Absent -> None, value
                     | _ ->
                       let id = fresh_id env "argument" in
                       Some (id, value), { value with node = Variable id })
                  values)
           in
           let inline =
             List.fold_right
               (fun (id, value) (body : C.expr) ->
                  sealed e.span body.typ (Let (id, value, body)))
               (List.filter_map Fun.id named)
               (instance operands)
           in
           C.Call { helper; args = values; body = None; inline = Some inline }
         | _ -> C.Apply (f, values))

(* A match over vectors becomes the same decisions as one over columns, taken at
   each element. A computed subject is evaluated once. *)
and vector_match env (e : C.expr) subject subjects arms =
  let rec takes_apart (x : C.expr) = function
    | C.Tag _ | Fields _ -> true
    | Elements ps ->
      (match x.node with
       | Tuple xs when List.length xs = List.length ps -> List.exists2 takes_apart xs ps
       | _ -> true)
    | Named (_, p) | Present p -> takes_apart x p
    | Either ps -> List.exists (takes_apart x) ps
    | Wildcard | Bind _ | Equals _ | Missing | Between _ -> false
  in
  if List.exists (fun (arm : C.arm) -> takes_apart subject arm.pattern) arms
  then
    fail
      e.span
      Unsupported_feature
      "A match over a vector cannot take each item apart yet. Match one item at a time \
       with map(xs, fn(x) match x { ... })";
  let named =
    List.map
      (fun (x : C.expr) ->
         match x.node with
         | Variable _ | Constant _ -> None, x
         | _ ->
           let id = fresh_id env "subject" in
           Some (id, x), { x with node = Variable id })
      subjects
  in
  let subject =
    match subject.node with
    | Tuple _ -> { subject with node = C.Tuple (List.map snd named) }
    | _ -> snd (List.hd named)
  in
  let arms =
    List.map
      (fun (arm : C.arm) ->
         let bound = pattern_values subject arm.pattern in
         { arm with
           guard = Option.map (C.replace bound) arm.guard
         ; body = C.replace bound arm.body
         })
      arms
  in
  let chosen = decide e.span subject arms e.typ in
  List.fold_right
    (fun (id, x) (body : C.expr) -> sealed e.span e.typ (Let (id, x, body)))
    (List.filter_map fst named)
    (expr env chosen)

and pattern_values (subject : C.expr) (p : C.pattern) =
  match p with
  | Wildcard | Equals _ | Missing | Between _ | Tag _ -> []
  | Bind id -> [ id, subject ]
  | Named (id, p) -> (id, subject) :: pattern_values subject p
  | Present p -> pattern_values { subject with typ = T.present subject.typ } p
  | Fields fields ->
    List.map
      (fun (n, id) -> id, sealed subject.span (T.fresh max_int) (Field (subject, n)))
      fields
  | Elements ps ->
    (match subject.node with
     | Tuple xs when List.length xs = List.length ps ->
       List.concat (List.map2 pattern_values xs ps)
     | _ -> [])
  | Either (first :: _) -> pattern_values subject first
  | Either [] -> []

and decide span subject arms typ =
  let vector =
    List.find_opt
      (fun (x : C.expr) -> is_list x.typ)
      (match subject.C.node with
       | Tuple xs -> xs
       | _ -> [ subject ])
  in
  let one = T.single Bool in
  let test node =
    let each =
      match node with
      | C.Binary (_, a, b) | Coalesce (a, b) -> is_list a.typ || is_list b.typ
      | Builtin (_, xs) -> List.exists (fun (x : C.expr) -> is_list x.typ) xs
      | _ -> false
    in
    sealed span (if each then T.vector one else T.column one) node
  in
  let known (e : C.expr) =
    { (test (Coalesce (e, sealed e.span one (Constant (Bool false))))) with
      span = e.span
    }
  in
  (* Beside a vector, a test of a single value still decides at each element. *)
  let at_each t =
    match vector with
    | Some v when not (is_list t.C.typ) ->
      let always = sealed span one (Constant (Bool true)) in
      let position = test (Binary (Or, test (Builtin (Present, [ v ])), always)) in
      test (Binary (And, position, t))
    | _ -> t
  in
  let both a b =
    match a, b with
    | None, t | t, None -> t
    | Some a, Some b -> Some (test (Binary (And, a, b)))
  in
  let compare (s : C.expr) op (c : C.constant) =
    let base : T.base =
      match c with
      | Text _ -> String
      | Bool _ -> Bool
      | _ -> T.scalar s.typ
    in
    let holds = test (Binary (op, s, sealed span (T.single base) (Constant c))) in
    (* Comparing a missing item gives None, which matches no literal or range. *)
    match T.vector_element holds.typ with
    | Some each when s.typ.presence |> T.presence_now <> Some false ->
      known { holds with typ = T.vector (T.optional each) }
    | _ -> known holds
  in
  (* Inside a vector match, a subject that is never missing needs no test. *)
  let surely (s : C.expr) =
    vector <> None && T.presence_now s.typ.presence = Some false
  in
  let rec matches (s : C.expr) = function
    | C.Wildcard | Bind _ | Fields _ -> None
    | Named (_, p) -> matches s p
    | Missing when surely s -> Some (sealed span one (Constant (Bool false)))
    | Present p when surely s -> matches s p
    | Missing -> Some (test (Builtin (Absent, [ s ])))
    | Present p -> both (Some (test (Builtin (Present, [ s ])))) (matches s p)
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
         List.fold_left2 (fun acc x p -> both acc (matches x p)) None xs ps
       | _ ->
         fail
           span
           Unsupported_feature
           "Inside a table verb, match several values with match a, b { ... }")
    | Either ps ->
      let tests = List.map (matches s) ps in
      if List.mem None tests
      then None
      else (
        match List.filter_map Fun.id tests with
        | t :: rest -> Some (List.fold_left (fun a b -> test (Binary (Or, a, b))) t rest)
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
    let last_body =
      match last.body.node with
      | _ when vector = None || is_list last.body.typ -> last.body
      | _ ->
        (* No arm tests anything after this one, so its value repeats. *)
        let always = sealed span one (Constant (Bool true)) in
        sealed span typ (If (at_each always, last.body, last.body))
    in
    List.fold_left
      (fun (otherwise : C.expr) (arm : C.arm) ->
         match both (matches subject arm.pattern) (Option.map known arm.guard) with
         | Some t -> sealed span typ (If (at_each t, arm.body, otherwise))
         | None -> arm.body)
      last_body
      earlier
;;

let helper env (h : helper) =
  let copy, params = Helper.closed h in
  let body = Helper.host_promoted (Helper.retype copy h.body) in
  List.iter2
    (fun (_, absence) (param : T.t) ->
       match T.repr param.base with
       | Arrow _ -> ()
       | Var _ when T.shape_now param.shape = None && T.presence_now param.presence = None
         -> if not absence then T.set_presence param.presence true
       | _ ->
         if T.shape_now param.shape = None then T.restrict [ T.Scalar ] param.shape;
         if T.presence_now param.presence = None
         then T.set_presence param.presence (not absence))
    (Helper.lifts h)
    params;
  C.iter (fun x -> T.default ~numbers:false x.typ) body;
  sealed
    body.span
    (T.single (Arrow (params, body.typ)))
    (Lambda (List.map (fun (p : parameter) -> p.id) h.parameters, expr env body))
;;
