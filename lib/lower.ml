open Syntax
module T = Types
module D = Draft
module C = Program
open Scope
open Terms

type context =
  { env : Scope.env
  ; bound : (int * C.expr) list
  ; known : (int * C.constant) list
  ; rows : Rows.t
  ; parameters : (int, T.base) Hashtbl.t
  ; open_numbers : bool
  }

let context ?(open_numbers = false) env =
  { env
  ; bound = []
  ; known = []
  ; rows = Rows.none
  ; parameters = Hashtbl.create 4
  ; open_numbers
  }
;;

let settle ctx body =
  D.iter (fun (x : D.expr) -> T.default ~numbers:(not ctx.open_numbers) x.typ) body
;;

let ground ctx t =
  Ground.of_solved
    ~parameter:(fun stamp base -> Hashtbl.replace ctx.parameters stamp base)
    ~rows:ctx.rows
    t
;;

let solver ctx =
  Ground.to_solver ~parameter:(fun stamp kind ->
    match Hashtbl.find_opt ctx.parameters stamp with
    | Some base -> base
    | None ->
      let base = T.fresh_base ~kind max_int in
      Hashtbl.add ctx.parameters stamp base;
      base)
;;

let make = C.solved
let is_list = Ground.is_vector
let list_element t = Option.value (Ground.vector_element t) ~default:t
let scalar (x : C.expr) = C.shape x = Scalar && not (is_list x.typ)

let literal (typ : Ground.t) : C.constant -> C.constant = function
  | Number i ->
    (match typ.base with
     | Int -> Int i
     | Float -> Float (Integer.to_float i)
     | _ -> Number i)
  | c -> c
;;

let decision : T.t C.decision -> Ground.t C.decision = function
  | Decided policy -> Decided policy
  | Pending _ -> invalid_arg "A reduction reached lowering with an undischarged policy"
;;

let window f : D.window -> C.window = function
  | Shift { positions; input; default } ->
    Shift { positions; input = f input; default = Option.map f default }
  | Position -> Position
  | Rank -> Rank
  | Ranking { ties; input; decision = d } ->
    Ranking { ties; input = f input; decision = decision d }
  | Running { average; input; decision = d } ->
    Running { average; input = f input; decision = decision d }
;;

let piece f : D.piece -> C.piece = function
  | Fixed s -> Fixed s
  | Shown (x, format) -> Shown (f x, format)
;;

let rec static_length (x : C.expr) =
  match x.node with
  | List xs -> Some (List.length xs)
  | Each ((_, first) :: _, _) -> static_length first
  | Let (_, _, body) -> static_length body
  | _ -> None
;;

let rec doing (body : C.expr) =
  match body.node with
  | Binary (op, _, _) -> Syntax.binary_verb op
  | Lift (_, body) | Let (_, _, body) -> doing body
  | _ -> "combine"
;;

let each span typ bound body =
  let operands =
    List.filter_map
      (fun (_, (x : C.expr)) ->
         Option.map
           (fun length : Diagnostic.operand -> { name = None; length; at = x.span })
           (static_length x))
      bound
  in
  Diagnostic.same_length span ~doing:(doing body) operands;
  make span typ (C.Each (bound, body))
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

let operands typ (node : C.node) =
  let one vectors strict value = { value; vectors; strict } in
  match node with
  | Binary (op, a, b) ->
    let vectors = vector_operator op || is_list typ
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
    let params, _ = Signature.row 1 row in
    let flags =
      if List.length params = List.length xs
      then List.map Builtins.elementwise params
      else List.map (fun _ -> false) xs
    in
    let strict = row <> Present && row <> Absent in
    Some
      ( List.map2 (fun vectors x -> one vectors strict x) flags xs
      , fun xs -> C.Builtin (row, xs) )
  | Invoke (f, definition, xs) ->
    let elementwise =
      match definition with
      | None -> List.map (fun _ -> true) xs
      | Some { parameters; _ } -> List.map (fun (_, typ) -> not (is_list typ)) parameters
    in
    Some
      ( List.map2 (fun vectors x -> one vectors true x) elementwise xs
      , fun xs -> C.Invoke (f, definition, xs) )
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
    let vector = is_list c.typ in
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

let without_missing arms =
  List.filter_map
    (fun (arm : D.arm) ->
       match arm.pattern with
       | Missing -> None
       | Present pattern -> Some { arm with pattern }
       | _ -> Some arm)
    arms
;;

let choice span typ (c : C.expr) a b =
  if Ground.is_optional c.typ
  then (
    let typ = Ground.optional typ
    and known = C.retype (Ground.present c.typ) c in
    let absent =
      make c.span (Ground.beside c.typ (Ground.single Bool)) (C.Builtin (Absent, [ c ]))
    in
    make
      span
      typ
      (C.If (absent, make span typ C.Absent, make span typ (C.If (known, a, b)))))
  else make span typ (C.If (c, a, b))
;;

let rec lift env span typ operands (build : C.expr list -> C.node) =
  let over_vector o = o.vectors && is_list o.value.typ in
  let over_absence o = o.strict && scalar o.value && Ground.is_optional o.value.typ in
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
                      value = make o.value.span (retype o.value.typ) (C.Variable id)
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
        [ id, o.value ], { o with value = C.remake o.value (Variable id) })
      else [], o
    in
    (* None is one value for every element, whatever shape its context gave it. *)
    let single o =
      match o.value.node with
      | Absent when is_list o.value.typ ->
        { o with value = C.retype (list_element o.value.typ) o.value }
      | _ -> o
    in
    let operands = List.map single operands in
    let lets, operands = List.split (List.map once operands) in
    let bound, elements = bind over_vector "element" list_element operands in
    let elements = List.map (fun o -> { o with vectors = false }) elements in
    let body = lift env span (list_element typ) elements build in
    List.fold_right
      (fun (id, v) (body : C.expr) -> C.remake body (C.Let (id, v, body)))
      (List.concat lets)
      (each span typ bound body))
  else if
    Ground.rows typ = None && Ground.is_optional typ && List.exists over_absence operands
  then (
    let bound, operands = bind over_absence "v" Ground.present operands in
    make
      span
      (Ground.optional typ)
      (C.Lift (bound, make span (Ground.present typ) (build (values operands)))))
  else make span typ (build (values operands))
;;

let combine env span typ node =
  match node with
  | C.If (c, a, b) when (not (is_list c.typ)) && C.shape c = Columnar ->
    choice span typ c a b
  | _ ->
    (match operands typ node with
     | Some (operands, build) -> lift env span typ operands build
     | None -> make span typ node)
;;

let rec relisted env (onto : Ground.t) (x : C.expr) =
  match Ground.payload onto, x.typ.base with
  | (Enum { levels; _ } as base), Enum held when held.levels <> levels ->
    let typ = { x.typ with base } in
    (match x.node with
     | Construct _ | Absent -> C.retype typ x
     | List xs -> C.remake ~typ x (List (List.map (relisted env onto) xs))
     | _ -> combine env x.span typ (Convert x))
  | _ -> x
;;

let unwrapped (x : C.expr) =
  C.remake ~typ:{ x.typ with base = Ground.scalar x.typ } x (Nominal x)
;;

let rec pattern_values (subject : C.expr) (p : C.pattern) =
  match p with
  | Wildcard | Equals _ | Missing | Between _ | Tag _ | Level _ -> []
  | Bind id -> [ id, subject ]
  | Named (id, p) -> (id, subject) :: pattern_values subject p
  | Unwrapped p -> pattern_values (unwrapped subject) p
  | Present p -> pattern_values (C.retype (Ground.present subject.typ) subject) p
  | Fields fields ->
    let typ name =
      match subject.typ.base with
      | Record { fields; _ } when List.mem_assoc name fields -> List.assoc name fields
      | _ -> invalid_arg "A record pattern names a field that its subject lacks"
    in
    List.map
      (fun (name, id) -> id, make subject.span (typ name) (C.Field (subject, name)))
      fields
  | Elements ps ->
    (match subject.node with
     | Tuple xs when List.length xs = List.length ps ->
       List.concat (List.map2 pattern_values xs ps)
     | _ -> [])
  | Either (first :: _) -> pattern_values subject first
  | Either [] -> []
;;

let decide
      ~make:(build : Syntax.span -> Ground.t -> C.node -> C.expr)
      span
      subject
      arms
      typ
  =
  let subjects =
    match subject.C.node with
    | Tuple xs -> xs
    | _ -> [ subject ]
  in
  let vector = List.find_opt (fun (x : C.expr) -> is_list x.typ) subjects
  and rows = List.find_map (fun (x : C.expr) -> Ground.rows x.typ) subjects in
  let one = Ground.single Bool in
  let truth value = make span one (C.Constant (Bool value)) in
  let test ?(at = span) ?(missing = false) node =
    let one = if missing then Ground.optional one else one in
    let each =
      match node with
      | C.Binary (_, a, b) | Coalesce (a, b) -> is_list a.typ || is_list b.typ
      | Builtin (_, xs) | Invoke (_, _, xs) ->
        List.exists (fun (x : C.expr) -> is_list x.typ) xs
      | _ -> false
    in
    let typ =
      match rows with
      | _ when each -> Ground.vector one
      | Some rows -> Ground.column rows one
      | None when vector = None -> one
      | None -> Ground.column Rows.none one
    in
    build at typ node
  in
  let known (e : C.expr) =
    let absent = make e.span one (C.Constant (Bool false)) in
    test ~at:e.span (Coalesce (e, absent))
  in
  (* Beside a vector, a test of a single value still decides at each element. *)
  let at_each t =
    match vector with
    | Some v when not (is_list t.C.typ) ->
      let position = test (Binary (Or, test (Builtin (Present, [ v ])), truth true)) in
      test (Binary (And, position, t))
    | _ -> t
  in
  let both a b =
    match a, b with
    | None, t | t, None -> t
    | Some a, Some b -> Some (test (Binary (And, a, b)))
  in
  let compare (s : C.expr) op (c : C.constant) =
    let base : Ground.base =
      match c with
      | Text _ -> String
      | Bool _ -> Bool
      | _ -> s.typ.base
    in
    let against = Ground.single base in
    let missing = is_list s.typ && not (Ground.never_optional s.typ) in
    known
      (test ~missing (Binary (op, s, make span against (C.Constant (literal against c)))))
  in
  (* Inside a vector match, a subject that is never missing needs no test. *)
  let surely (s : C.expr) = vector <> None && Ground.never_optional s.typ in
  let rec matches ?(present = false) (s : C.expr) = function
    | C.Wildcard | Bind _ | Fields _ -> None
    | Named (_, p) -> matches ~present s p
    | Unwrapped p -> matches (unwrapped s) p
    | Missing when surely s -> Some (truth false)
    | Present p when surely s -> matches ~present:true s p
    | Missing -> Some (test (Builtin (Absent, [ s ])))
    | Present p ->
      both (Some (test (Builtin (Present, [ s ])))) (matches ~present:true s p)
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
      let tests = List.map (matches ~present s) ps in
      if List.mem None tests
      then None
      else (
        match List.filter_map Fun.id tests with
        | t :: rest -> Some (List.fold_left (fun a b -> test (Binary (Or, a, b))) t rest)
        | [] -> None)
    | Level tag ->
      let level = make span (Ground.required s.typ) (C.Construct (tag, [])) in
      let missing = is_list s.typ && not (Ground.never_optional s.typ) in
      let decided = test ~missing (Binary (Equal, s, level)) in
      Some (if present || Ground.never_optional s.typ then decided else known decided)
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
        build span typ (If (at_each (truth true), last.body, last.body))
    in
    List.fold_left
      (fun (otherwise : C.expr) (arm : C.arm) ->
         match both (matches subject arm.pattern) (Option.map known arm.guard) with
         | Some t -> build span typ (If (at_each t, arm.body, otherwise))
         | None -> arm.body)
      last_body
      earlier
;;

let rec takes_apart (x : C.expr) = function
  | C.Tag _ | Fields _ -> true
  | Elements ps ->
    (match x.node with
     | Tuple xs when List.length xs = List.length ps -> List.exists2 takes_apart xs ps
     | _ -> true)
  | Named (_, p) | Present p | Unwrapped p -> takes_apart x p
  | Either ps -> List.exists (takes_apart x) ps
  | Wildcard | Bind _ | Equals _ | Missing | Level _ | Between _ -> false
;;

let within ctx (values : (C.id * C.expr) list) =
  { ctx with
    bound = List.map (fun ((id : C.id), value) -> id.stamp, value) values @ ctx.bound
  }
;;

let elementwise (t : C.table) =
  { t with schema = List.map (fun (name, typ) -> name, Ground.element typ) t.schema }
;;

let constant_of ctx (e : C.expr) =
  match e.node with
  | Constant c -> Some c
  | Variable id ->
    (match List.assoc_opt id.stamp ctx.known with
     | Some c -> Some c
     | None ->
       Option.bind
         (Scope.Stamps.find_opt id.stamp ctx.env.constants)
         (Constant.literal (Ground.solver () e.typ)))
  | _ -> None
;;

let rec sampled ctx (t : C.table) =
  let whole ~what ~written ~upto (e : C.expr) =
    match constant_of ctx e with
    | Some (Int i | Number i)
      when Integer.compare i Integer.zero >= 0 && Integer.compare i upto <= 0 ->
      C.remake e (C.Constant (Int i))
    | Some _ -> fail e.span Wrong_arguments (what ^ " is " ^ written)
    | None -> Diagnostic.needs_constant e.span ~what ~written
  in
  let step : C.step -> C.step = function
    | Sample { n; seed; by } ->
      Sample
        { n =
            whole
              n
              ~what:"The n of slice_sample"
              ~written:"a whole number from 0"
              ~upto:Integer.max
        ; seed =
            whole
              seed
              ~what:"The seed of slice_sample"
              ~written:"a whole number from 0 to 2147483647"
              ~upto:(Integer.of_int 0x7fffffff)
        ; by
        }
    | step -> step
  in
  let source : C.source =
    match t.source with
    | Join j -> Join { j with left = sampled ctx j.left; right = sampled ctx j.right }
    | Bind_rows tables -> Bind_rows (List.map (sampled ctx) tables)
    | (Read _ | Load _ | Bound _ | Rows _) as source -> source
  in
  { t with
    source
  ; stages_rev =
      List.map (fun (s : C.stage) -> { s with step = step s.step }) t.stages_rev
  }
;;

let holds_table typ =
  match Ground.payload typ with
  | Table { fields; _ } ->
    List.exists
      (fun (_, field) ->
         match Ground.payload field with
         | Table _ -> true
         | _ -> false)
      fields
  | _ -> false
;;

let rec path (e : C.expr) =
  match e.node with
  | Column _ -> true
  | Field (record, _) -> path record
  | _ -> false
;;

module Visited = Hashtbl.Make (struct
    type t = C.expr

    let equal = ( == )
    let hash (e : t) = Hashtbl.hash e.span
  end)

let tests_presence (e : C.expr) =
  match e.node with
  | Builtin (Present, [ cell ]) -> path cell
  | _ -> false
;;

let reads_cells_by_field e =
  let visited = Visited.create 16 in
  let rec visit (e : C.expr) =
    if not (path e || tests_presence e || Visited.mem visited e)
    then (
      Visited.add visited e ();
      List.iter
        (fun (part : C.expr) ->
           if Ground.held part.typ && Ground.rows part.typ <> None
           then
             fail
               part.span
               Unsupported_feature
               (Printf.sprintf
                  "This reads the whole %s of each row, which is not supported yet. Only \
                   a path to one of its fields, such as owner.name, can be used in a \
                   computation"
                  (Ground.display (Ground.position part.typ)));
           visit part)
        (C.children e))
  in
  visit e
;;

let checked_operand (e : C.expr) =
  if Ground.held e.typ
  then
    fail
      e.span
      Unsupported_feature
      (Printf.sprintf
         "This gives each row a computed %s, which cannot be stored in a column yet. \
          Give each part a column of its own"
         (Ground.display (Ground.position e.typ)));
  reads_cells_by_field e
;;

let checked_cells (t : C.table) =
  List.iter
    (fun (s : C.stage) ->
       match s.step with
       | Mutate { value; _ } when path value -> ()
       | step -> List.iter checked_operand (TransformIR.operands step))
    (C.stages t);
  t
;;

let rec expr ctx (e : D.expr) : C.expr =
  let go = expr ctx in
  let typ = ground ctx e.typ in
  if holds_table typ then table_in_cell e.span;
  let here = make e.span typ in
  let combined node = combine ctx.env e.span typ node in
  let listed = relisted ctx.env typ in
  match e.node with
  | Variable id ->
    (match List.assoc_opt id.stamp ctx.bound with
     | Some value -> value
     | None -> variable ctx e.span typ id)
  | Constant c -> here (Constant (literal typ c))
  | Absent -> here Absent
  | Column name -> here (Column name)
  | Count -> here Count
  | Absolute_path path -> here (Absolute_path path)
  | Embedded (Transform (Table t)) -> here (C.table (elementwise (table ctx t)))
  | Embedded (Transform (Lookup t)) -> here (C.lookup (table ctx t))
  | Embedded (Transform (Pull t)) -> here (C.pull (table ctx t))
  | Convert x when T.repr x.typ.base = T.repr e.typ.base -> relisted ctx.env typ (go x)
  | Convert x -> combined (Convert (go x))
  | Nominal x -> here (Nominal (go x))
  | Binary (op, a, b) ->
    let a = go a in
    combined (Binary (op, a, relisted ctx.env a.typ (go b)))
  | Unary (op, x) -> combined (Unary (op, go x))
  | Builtin (row, xs) -> combined (Builtin (row, List.map go xs))
  | Invoke (f, definition, xs) ->
    let constant (x : C.expr) =
      match x.node with
      | Constant _ -> true
      | _ -> false
    in
    (match Function.name f, List.map go xs with
     | "length", [ { node = List values; _ } ] when List.for_all constant values ->
       here (Constant (Int (Integer.of_int (List.length values))))
     | _, xs ->
       combined (Invoke (f, Option.map (fun _ -> definition_at ctx f xs) definition, xs)))
  | Member (x, set) ->
    let x = go x in
    combined (Member (x, relisted ctx.env x.typ (go set)))
  | Text pieces -> combined (Text (List.map (piece go) pieces))
  | If (c, a, b) ->
    let c = go c in
    let a = go a in
    combined (If (c, listed a, listed (go b)))
  | Coalesce (a, b) ->
    let a = go a in
    combined (Coalesce (listed a, listed (go b)))
  | Match (subject, arms) -> match_ ctx e.span typ (go subject) arms
  | Use { instance = Some body; _ } -> go body
  | Use { used; given; instance = None } ->
    (match Scope.helper ctx.env used with
     | Some h -> call ctx e.span typ h (List.map go given)
     | None -> invalid_arg "A helper call names a helper that is not in scope")
  | Apply ({ node = Lambda (ids, body); _ }, args) when List.length ids = List.length args
    ->
    let args = List.map go args in
    let_all ctx e.span (List.combine ids args) (fun ctx -> expr ctx body)
  | Apply (f, args) -> apply ctx e.span typ f (List.map go args)
  | Let (id, value, body) ->
    let_all ctx e.span [ id, go value ] (fun ctx -> expr ctx body)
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
    here (Reduce (r, decision d, x))
  | Rowwise { values; body } ->
    let values = List.map go values in
    let body = go body in
    if
      C.exists
        (fun (x : C.expr) ->
           match x.node with
           | Window _ -> true
           | _ -> false)
        body
    then
      fail
        e.span
        Unsupported_feature
        "across_row cannot use a window function such as lag or cumsum";
    here (Rowwise { values; body })
  | Window (w, order) ->
    let w = window go w in
    let w =
      match w with
      | C.Shift ({ default = Some d; _ } as shift) ->
        C.Shift { shift with default = Some (listed d) }
      | w -> w
    in
    here (Window (w, List.map (fun (x, direction) -> go x, direction) order))
  | Require x -> here (Require (go x))
  | Halt message -> here (Halt (go message))
  | Lambda (ids, body) -> here (Lambda (ids, go body))
  | Construct (tag, xs) -> here (Construct (tag, List.map go xs))
  | Tuple xs -> here (Tuple (List.map go xs))
  | List xs -> here (List (List.map (fun x -> listed (go x)) xs))
  | Record fields -> here (Record (List.map (fun (n, x) -> n, go x) fields))
  | Field (x, name) -> here (Field (go x, name))
  | Sequence (a, b) ->
    let a = go a in
    here (Sequence (a, go b))
  | Element (x, i) ->
    let x = go x in
    here (Element (x, Option.map go i))
  | Slice (x, low, high) ->
    let x = go x in
    let low = Option.map go low in
    here (Slice (x, low, Option.map go high))
  | Foreign (m, f, xs) -> here (Foreign (m, f, List.map go xs))

and table ctx t =
  C.convert_table ~typ:(ground ctx) (fun rows -> expr { ctx with rows }) t
  |> checked_cells
  |> sampled ctx

and variable ctx span typ id =
  match named ctx span typ id with
  | Some lambda -> lambda
  | None -> written_variable ctx span typ id

and named ctx span typ (id : C.id) =
  match Prelude.find id.name, Scope.library_helper ctx.env id.name, typ.base with
  | Some (Library f), Some _, Arrow (params, result) when id.stamp = 0 ->
    let ids =
      List.mapi (fun i _ -> fresh_id ctx.env ("x" ^ string_of_int (i + 1))) params
    in
    let args = List.map2 (fun id typ -> make span typ (C.Variable id)) ids params in
    let own = { ctx with parameters = Hashtbl.create 4 } in
    let body = C.Invoke (f, Some (definition_at own f args), args) in
    Some (make span typ (C.Lambda (ids, make span result body)))
  | _ -> None

and written_variable ctx span typ id =
  match Scope.helper ctx.env id, typ.base with
  | Some h, Arrow (params, result) when h.shared ->
    let ids = List.map (fun (p : parameter) -> fresh_id ctx.env p.name) h.parameters in
    let args = List.map2 (fun id typ -> make span typ (C.Variable id)) ids params in
    let body = call ctx span result h args in
    if C.integer_arithmetic body || C.orders_enums body
    then make span typ (C.Lambda (ids, body))
    else make span typ (C.Variable id)
  | _ -> make span typ (C.Variable id)

(* A value that reads columns takes the place of its name, because a table verb has
   nowhere to keep it. *)
and let_all ctx span bindings body =
  match bindings with
  | [] -> body ctx
  | (id, (value : C.expr)) :: rest ->
    if C.shape value = Columnar || C.columns value <> []
    then let_all (within ctx [ id, value ]) span rest body
    else (
      let ctx =
        match constant_of ctx value with
        | Some c -> { ctx with known = (id.stamp, c) :: ctx.known }
        | None -> ctx
      in
      let body = let_all ctx span rest body in
      make span body.typ (C.Let (id, value, body)))

and apply ctx span typ (f : D.expr) args =
  let f =
    match f.node with
    | Variable id ->
      Option.value
        (List.assoc_opt id.stamp ctx.bound)
        ~default:
          (let typ = ground ctx f.typ in
           Option.value
             (named ctx f.span typ id)
             ~default:(make f.span typ (C.Variable id)))
    | _ -> expr ctx f
  in
  match f.node with
  | Lambda (ids, body) when List.length ids = List.length args ->
    let_all ctx span (List.combine ids args) (fun inner ->
      let replaced =
        List.filter_map
          (fun (id : C.id) ->
             Option.map (fun value -> id, value) (List.assoc_opt id.stamp inner.bound))
          ids
      in
      C.replace replaced body)
  | Variable id ->
    (match Scope.helper ctx.env id with
     | Some h when h.shared -> call ctx span typ h args
     | _ -> make span typ (C.Apply (f, args)))
  | _ -> make span typ (C.Apply (f, args))

and definition_at ctx f args : (Ground.t, _) Core.definition =
  let h = Option.get (Scope.library_helper ctx.env (Function.name f)) in
  let copy, params = Helper.closed h in
  let given (param : T.t) (arg : C.expr) =
    let one =
      if T.shape_now param.shape = Some Vector
      then arg.typ
      else Option.value (Ground.vector_element arg.typ) ~default:arg.typ
    in
    if T.shape_now param.shape = Some Vector
    then solver ctx one
    else T.single (solver ctx (Ground.present one)).base
  in
  List.iter2 (fun param arg -> T.unify param (given param arg)) params args;
  let body = Helper.opened ctx.env h copy in
  let body = if ctx.open_numbers then Helper.host_promoted body else body in
  settle ctx body;
  { parameters =
      List.map2 (fun (p : parameter) param -> p.id, ground ctx param) h.parameters params
  ; meaning = expr ctx body
  }

and call ctx span typ (h : helper) args =
  let instance args =
    let copy, params = Helper.closed h in
    List.iter2
      (fun p (a : C.expr) ->
         let given = solver ctx a.typ in
         T.unify p (if T.is_optional p then T.optional given else given))
      params
      args;
    let body = Helper.opened ctx.env h copy in
    let body = if ctx.open_numbers then Helper.host_promoted body else body in
    settle ctx body;
    let bound = List.map2 (fun (p : parameter) a -> p.id, a) h.parameters args in
    C.retype typ (expr (within ctx bound) body)
  in
  if List.exists (fun x -> C.shape x = Columnar) args
  then instance args
  else
    lift
      ctx.env
      span
      typ
      (List.map2
         (fun (vectors, strict) value -> { value; vectors; strict })
         (Helper.lifts h)
         args)
      (fun args ->
         let named, operands =
           List.split
             (List.map
                (fun (value : C.expr) ->
                   match value.node with
                   | Constant _ | Variable _ | Absent -> None, value
                   | _ ->
                     let id = fresh_id ctx.env "argument" in
                     Some (id, value), C.remake value (Variable id))
                args)
         in
         let inline =
           List.fold_right
             (fun (id, value) (body : C.expr) ->
                make span body.typ (C.Let (id, value, body)))
             (List.filter_map Fun.id named)
             (instance operands)
         in
         C.Call { helper = h.id; args; inline })

and arm_value ctx typ body = relisted ctx.env typ (expr ctx body)

and match_ ctx span typ subject arms =
  let arms = if Ground.never_optional subject.typ then without_missing arms else arms in
  let subjects =
    match subject.node with
    | Tuple xs -> xs
    | _ -> [ subject ]
  in
  let columnar =
    C.shape subject = Columnar || List.exists (fun x -> C.shape x = Columnar) subjects
  in
  let in_stage = not (Rows.same ctx.rows Rows.none) in
  let vector = List.exists (fun (x : C.expr) -> is_list x.typ) subjects in
  let whole =
    List.for_all (fun (arm : D.arm) -> not (takes_apart subject arm.pattern)) arms
  in
  if columnar || (in_stage && whole && not vector)
  then decide ~make span subject (opened_arms ctx typ subject arms) typ
  else if is_list typ && vector
  then vector_match ctx span typ subject subjects arms
  else make span typ (C.Match (subject, C.map_arms (arm_value ctx typ) arms))

and opened_arms ctx typ subject arms =
  List.map
    (fun (arm : D.arm) ->
       C.map_arms
         (arm_value (within ctx (pattern_values subject arm.pattern)) typ)
         [ arm ])
    arms
  |> List.concat

(* A match over vectors becomes the same decisions as one over columns, taken at
   each element. A computed subject is evaluated once. *)
and vector_match ctx span typ subject subjects arms =
  if List.exists (fun (arm : D.arm) -> takes_apart subject arm.pattern) arms
  then
    fail
      span
      Unsupported_feature
      "A match over a vector cannot take each item apart yet. Match one item at a time \
       with map(xs, fn(x) match x { ... })";
  let named =
    List.map
      (fun (x : C.expr) ->
         match x.node with
         | Variable _ | Constant _ -> None, x
         | _ ->
           let id = fresh_id ctx.env "subject" in
           Some (id, x), C.remake x (Variable id))
      subjects
  in
  let subject =
    match subject.node with
    | Tuple _ -> C.remake subject (C.Tuple (List.map snd named))
    | _ -> snd (List.hd named)
  in
  let chosen =
    decide ~make:(combine ctx.env) span subject (opened_arms ctx typ subject arms) typ
  in
  List.fold_right
    (fun (id, x) (body : C.expr) -> make span typ (C.Let (id, x, body)))
    (List.filter_map fst named)
    chosen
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
  let ctx = context ~open_numbers:true env in
  settle ctx body;
  make
    body.span
    (ground ctx (T.single (Arrow (params, body.typ))))
    (C.Lambda (List.map (fun (p : parameter) -> p.id) h.parameters, expr ctx body))
;;

let table env t = elementwise (table (context env) t)
let expr env e = expr (context env) e
