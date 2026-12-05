type kind =
  | Any
  | Number

type shape =
  | Scalar
  | Vector
  | Column

type span = Lexing.position * Lexing.position

type use =
  { at : span
  ; allowed : shape list
  }

type value =
  | Shape_value of shape
  | Presence_value of bool

type index = state ref

and state =
  | Free of
      { level : int
      ; domain : value list
      ; uses : use list
      ; rules : rule list
      }
  | Known of
      { value : value
      ; origin : use list
      }
  | Linked of index

and rule =
  { constraint_ : constraint_
  ; mutable settled : bool
  }

and constraint_ =
  | Join of
      { into : index
      ; from : index list
      }
  | Select of
      { into : index
      ; by : index
      ; column : index
      ; other : index
      }

type shape_var = index
type presence_var = index

type t =
  { base : base
  ; shape : shape_var
  ; presence : presence_var
  }

and base =
  | Int
  | Float
  | Bool
  | String
  | Date
  | Duration
  | Period
  | Tuple of t list
  | Record of row
  | Table of row
  | Variant of string * t list
  | Arrow of t list * t
  | Nested of t
  | Var of var ref

and row =
  { fields : (string * t) list
  ; rest : base option
  }

and var =
  | Unbound of
      { level : int
      ; kind : kind
      }
  | Link of base

type scheme =
  { quantified : var ref list
  ; indices : index list
  ; body : t
  }

exception Mismatch
exception Shapes of use * use

let every = [ Scalar; Vector; Column ]
let collection = [ Vector; Column ]
let mono body = { quantified = []; indices = []; body }
let closed fields = { fields; rest = None }

let rec find (i : index) =
  match !i with
  | Linked next ->
    let root = find next in
    i := Linked root;
    root
  | _ -> i
;;

let now i =
  match !(find i) with
  | Known { value; _ } -> Some value
  | Free _ | Linked _ -> None
;;

let shape_now s =
  match now s with
  | Some (Shape_value k) -> Some k
  | Some (Presence_value _) | None -> None
;;

let presence_now p =
  match now p with
  | Some (Presence_value b) -> Some b
  | Some (Shape_value _) | None -> None
;;

let rec repr = function
  | Var { contents = Link b } -> repr b
  | b -> b
;;

let free_index level domain = ref (Free { level; domain; uses = []; rules = [] })
let known_index value = ref (Known { value; origin = [] })
let shapes = List.map (fun k -> Shape_value k)
let fresh_shape ?(allowed = every) level = free_index level (shapes allowed)
let known_shape shape = known_index (Shape_value shape)
let fresh_presence level = free_index level [ Presence_value false; Presence_value true ]
let known_presence b = known_index (Presence_value b)
let fresh_base ?(kind = Any) level = Var (ref (Unbound { level; kind }))
let single base = { base; shape = known_shape Scalar; presence = known_presence false }

let fresh ?(kind = Any) level =
  match kind with
  | Number -> single (fresh_base ~kind level)
  | Any ->
    { base = fresh_base level
    ; shape = fresh_shape level
    ; presence = fresh_presence level
    }
;;

let fresh_element level =
  { base = fresh_base level; shape = known_shape Scalar; presence = fresh_presence level }
;;

let present t =
  match shape_now t.shape, presence_now t.presence, repr t.base with
  | Some Scalar, Some true, Nested inner -> inner
  | _ -> { t with presence = known_presence false }
;;

let optional t =
  match shape_now t.shape with
  | Some Vector ->
    { base = Nested t; shape = known_shape Scalar; presence = known_presence true }
  | _ -> { t with presence = known_presence true }
;;

let vector t =
  match shape_now t.shape with
  | Some (Vector | Column) ->
    { base = Nested t; shape = known_shape Vector; presence = known_presence false }
  | _ -> { t with shape = known_shape Vector }
;;

let column t = { t with shape = known_shape Column }

let vector_element t =
  if shape_now t.shape = Some Vector
  then Some { t with shape = known_shape Scalar }
  else None
;;

let option_value t =
  if shape_now t.shape = Some Scalar && presence_now t.presence = Some true
  then Some (present t)
  else None
;;

let is_optional t = presence_now t.presence = Some true

let element t =
  if shape_now t.shape = Some Vector then t else { t with shape = known_shape Scalar }
;;

let scalar t = repr t.base

let uses i =
  match !(find i) with
  | Free { uses; _ } -> uses
  | Known { origin; _ } -> origin
  | Linked _ -> []
;;

let domain i =
  match !(find i) with
  | Free { domain; _ } -> domain
  | Known { value; _ } -> [ value ]
  | Linked _ -> []
;;

let bottom = function
  | Shape_value _ -> Shape_value Scalar
  | Presence_value _ -> Presence_value false
;;

let is_bottom v = v = bottom v

let conflict earlier later =
  let disjoint ((a : use), (b : use)) =
    not (List.exists (fun k -> List.mem k b.allowed) a.allowed)
  in
  let pairs = List.concat_map (fun a -> List.map (fun b -> a, b) later) earlier in
  match List.find_opt disjoint pairs, List.rev earlier, List.rev later with
  | Some (a, b), _, _ | None, a :: _, b :: _ -> raise (Shapes (a, b))
  | None, _, _ -> raise Mismatch
;;

let add_uses uses more = uses @ List.filter (fun u -> not (List.mem u uses)) more

let distinct indices =
  List.fold_left
    (fun acc i ->
       let i = find i in
       if List.memq i acc then acc else i :: acc)
    []
    indices
  |> List.rev
;;

let members rule =
  match rule.constraint_ with
  | Join { into; from } -> into :: from
  | Select { into; by; column; other } -> [ into; by; column; other ]
;;

let defines rule =
  match rule.constraint_ with
  | Join { into; _ } | Select { into; _ } -> into
;;

let rec settle rule =
  if not rule.settled
  then (
    match rule.constraint_ with
    | Join { into; from } -> settle_join rule into from
    | Select { into; by; column; other } -> settle_select rule into by column other)

and settle_join rule into from =
  let operands = distinct from in
  let raised =
    List.filter_map
      (fun i ->
         match now i with
         | Some v when not (is_bottom v) -> Some (v, i)
         | Some _ | None -> None)
      operands
  in
  let free = List.filter (fun i -> now i = None) operands in
  match raised with
  | (v, i) :: rest ->
    (match List.find_opt (fun (w, _) -> w <> v) rest with
     | Some (_, j) -> conflict (uses i) (uses j)
     | None ->
       rule.settled <- true;
       let because = uses i in
       List.iter (fun s -> narrow s [ bottom v; v ] because) free;
       narrow into [ v ] because)
  | [] ->
    (match free, now into with
     | [], _ ->
       rule.settled <- true;
       narrow into [ bottom (List.hd (domain into)) ] []
     | [ i ], _ ->
       rule.settled <- true;
       merge into i
     | _, Some v when is_bottom v ->
       rule.settled <- true;
       List.iter (fun s -> narrow s [ v ] (uses into)) free
     | _, Some v -> List.iter (fun s -> narrow s [ bottom v; v ] (uses into)) free
     | _, None -> ())

and settle_select rule into by column other =
  let take branch =
    rule.settled <- true;
    merge into branch
  in
  match !(find by) with
  | Known { value = Shape_value Column; _ } -> take column
  | Known _ -> take other
  | Free { domain; _ } when not (List.mem (Shape_value Column) domain) -> take other
  | Free _ | Linked _ ->
    (match now column, now other with
     | Some a, Some b when a = b ->
       rule.settled <- true;
       narrow into [ a ] []
     | _ -> ())

and narrow i allowed because =
  let i = find i in
  match !i with
  | Known { value; origin } ->
    if not (List.mem value allowed) then conflict origin because
  | Free f ->
    let narrowed = List.filter (fun v -> List.mem v allowed) f.domain in
    let uses = add_uses f.uses because in
    (match narrowed with
     | [] -> conflict f.uses because
     | [ value ] ->
       i := Known { value; origin = uses };
       List.iter settle f.rules
     | _ ->
       i := Free { f with domain = narrowed; uses };
       if List.length narrowed < List.length f.domain then List.iter settle f.rules)
  | Linked _ -> assert false

and merge a b =
  let a = find a
  and b = find b in
  if a != b
  then (
    match !a, !b with
    | Known { value; origin }, _ -> narrow b [ value ] origin
    | _, Known { value; origin } -> narrow a [ value ] origin
    | Free x, Free y ->
      let domain = List.filter (fun v -> List.mem v y.domain) x.domain in
      if domain = [] then conflict x.uses y.uses;
      let rules = x.rules @ y.rules in
      a := Free { x with level = min x.level y.level; rules };
      b := Linked a;
      narrow a domain y.uses;
      List.iter settle rules
    | Linked _, _ | _, Linked _ -> assert false)
;;

let attach constraint_ =
  let rule = { constraint_; settled = false } in
  List.iter
    (fun i ->
       let i = find i in
       match !i with
       | Free f -> i := Free { f with rules = rule :: f.rules }
       | Known _ | Linked _ -> ())
    (members rule);
  settle rule
;;

let restrict ?at allowed s =
  narrow s (shapes allowed) (Option.to_list (Option.map (fun at -> { at; allowed }) at))
;;

let set_presence p b = narrow p [ Presence_value b ] []
let merge_shapes = merge
let merge_presence = merge

let join_shapes level from =
  let into = fresh_shape level in
  attach (Join { into; from });
  into
;;

let join_presence level from =
  let into = fresh_presence level in
  attach (Join { into; from });
  into
;;

let at_most lower upper = attach (Join { into = upper; from = [ upper; lower ] })
let select_presence into ~by ~column ~other = attach (Select { into; by; column; other })

let lower_level level i =
  match !i with
  | Free f when f.level > level -> i := Free { f with level }
  | Free _ | Known _ | Linked _ -> ()
;;

let allows s k = List.mem (Shape_value k) (domain s)

let rec iter_all ~types ~shapes ~presences t =
  shapes (find t.shape);
  presences (find t.presence);
  iter_base ~types ~shapes ~presences t.base

and iter_base ~types ~shapes ~presences b =
  let go = iter_all ~types ~shapes ~presences in
  match repr b with
  | Var v -> types v
  | Nested t -> go t
  | Tuple ts | Variant (_, ts) -> List.iter go ts
  | Record row | Table row ->
    List.iter (fun (_, t) -> go t) row.fields;
    Option.iter (iter_base ~types ~shapes ~presences) row.rest
  | Arrow (args, result) -> List.iter go (result :: args)
  | Int | Float | Bool | String | Date | Duration | Period -> ()
;;

let ignore_var _ = ()

let rec resolve t = { t with base = resolve_base t.base }

and resolve_base b =
  match repr b with
  | Nested t -> Nested (resolve t)
  | Tuple ts -> Tuple (List.map resolve ts)
  | Variant (n, ts) -> Variant (n, List.map resolve ts)
  | Record row -> Record (resolve_row row)
  | Table row -> Table (resolve_row row)
  | Arrow (args, result) -> Arrow (List.map resolve args, resolve result)
  | b -> b

and resolve_row row =
  let rec flatten fields = function
    | None -> fields, None
    | Some b ->
      (match repr b with
       | Record { fields = more; rest } | Table { fields = more; rest } ->
         flatten (fields @ more) rest
       | b -> fields, Some b)
  in
  let fields, rest = flatten row.fields row.rest in
  { fields = List.map (fun (n, t) -> n, resolve t) fields
  ; rest = Option.map resolve_base rest
  }
;;

let default ?(numbers = true) t =
  let shapes = ref []
  and presences = ref [] in
  iter_all
    t
    ~types:(fun v ->
      match !v with
      | Unbound { kind = Number; _ } when numbers -> v := Link Int
      | _ -> ())
    ~shapes:(fun s -> shapes := s :: !shapes)
    ~presences:(fun p -> presences := p :: !presences);
  let free i = now i = None in
  let collections, rest =
    List.partition (fun s -> not (allows s Scalar)) (List.filter free !shapes)
  in
  List.iter (fun s -> if free s then narrow s [ List.hd (domain s) ] []) collections;
  List.iter (fun s -> if free s then restrict [ Scalar ] s) rest;
  List.iter (fun p -> if free p then set_presence p false) !presences
;;

let default_numbers t =
  match repr t.base with
  | Arrow _ -> ()
  | _ -> default t
;;

let displays_column by =
  match shape_now by with
  | Some k -> k = Column
  | None -> allows by Column && not (allows by Scalar)
;;

let rec possibly_missing visible seen p =
  let p = find p in
  match !p with
  | Known { value; _ } -> value = Presence_value true
  | Linked _ -> false
  | Free _ when List.memq p visible || List.memq p seen -> false
  | Free { rules; _ } ->
    let seen = p :: seen in
    let defining =
      List.filter (fun rule -> (not rule.settled) && find (defines rule) == p) rules
    in
    let sources rule =
      match rule.constraint_ with
      | Join { from; _ } -> from
      | Select { by; column; other; _ } ->
        if shape_now by = None && allows by Scalar
        then [ column; other ]
        else [ (if displays_column by then column else other) ]
    in
    defining = []
    || List.exists
         (fun rule -> List.exists (possibly_missing visible seen) (sources rule))
         defining
;;

let printer () =
  let names = ref [] in
  let name v kind =
    match List.assq_opt v !names with
    | Some (_, n) -> n
    | None ->
      let same = List.length (List.filter (fun (_, (k, _)) -> k = kind) !names) in
      let n =
        match kind, same with
        | Number, 0 -> "Number"
        | Number, n -> "Number" ^ string_of_int (n + 1)
        | Any, n when n < 26 -> String.make 1 (Char.chr (Char.code 'a' + n))
        | Any, n -> "t" ^ string_of_int n
      in
      names := (v, (kind, n)) :: !names;
      n
  in
  let rec render ((columns, visible) as context) t =
    let base = render_base context t.base in
    let inner = if possibly_missing visible [] t.presence then base ^ "?" else base in
    match shape_now t.shape with
    | Some Vector -> "[" ^ inner ^ "]"
    | Some Column -> "Column<" ^ inner ^ ">"
    | None when not (allows t.shape Scalar) ->
      if domain t.shape = [ Shape_value Vector ] && not (List.memq (find t.shape) columns)
      then "[" ^ inner ^ "]"
      else "Column<" ^ inner ^ ">"
    | Some Scalar | None -> inner
  and render_base (columns, visible) b =
    let show = render (columns, visible) in
    match repr b with
    | Int -> "Int"
    | Float -> "Float"
    | Bool -> "Bool"
    | String -> "String"
    | Date -> "Date"
    | Duration -> "Duration"
    | Period -> "Period"
    | Nested t -> show t
    | Tuple ts -> "(" ^ String.concat ", " (List.map show ts) ^ ")"
    | Record row -> render_row (columns, visible) row
    | Table row -> "Table<" ^ render_row (columns, visible) row ^ ">"
    | Variant (n, []) -> n
    | Variant (n, ts) -> n ^ "<" ^ String.concat ", " (List.map show ts) ^ ">"
    | Arrow (args, result) ->
      let collections = ref columns
      and parameters = ref visible in
      iter_all
        result
        ~types:ignore_var
        ~shapes:(fun s -> collections := s :: !collections)
        ~presences:ignore_var;
      List.iter
        (iter_all ~types:ignore_var ~shapes:ignore_var ~presences:(fun p ->
           parameters := p :: !parameters))
        args;
      let inner = !collections, !parameters in
      let args = List.map (render inner) args in
      "(" ^ String.concat ", " args ^ ") -> " ^ render inner result
    | Var ({ contents = Unbound { kind; _ } } as v) -> name v kind
    | Var _ -> assert false
  and render_row context row =
    let row = resolve_row row in
    let fields =
      List.map (fun (n, t) -> Identifier.quote n ^ ": " ^ render context t) row.fields
    in
    let rest =
      Option.to_list (Option.map (fun b -> ".." ^ render_base context b) row.rest)
    in
    "{" ^ String.concat ", " (fields @ rest) ^ "}"
  in
  render ([], []), render_base ([], [])
;;

let display t = fst (printer ()) t
let display_base b = snd (printer ()) b

let occurs_and_adjust var level b =
  iter_base
    b
    ~types:(fun v ->
      if v == var then raise Mismatch;
      match !v with
      | Unbound u when u.level > level -> v := Unbound { u with level }
      | _ -> ())
    ~shapes:(lower_level level)
    ~presences:(lower_level level)
;;

let numeric t =
  match repr t with
  | Int | Float -> true
  | _ -> false
;;

let rec unify ?at a b =
  let restrict = restrict ?at in
  let values a b =
    merge_presence a.presence b.presence;
    unify_base ?at a.base b.base
  in
  let holds single collection =
    set_presence single.presence false;
    unify_base ?at single.base (Nested collection)
  in
  let towards free known k =
    if k = Vector && not (allows free.shape Vector)
    then (
      restrict [ Scalar ] free.shape;
      holds free known)
    else (
      restrict [ k ] free.shape;
      values free known)
  in
  if a != b
  then (
    match shape_now a.shape, shape_now b.shape with
    | None, None ->
      merge_shapes a.shape b.shape;
      values a b
    | None, Some k -> towards a b k
    | Some k, None -> towards b a k
    | Some j, Some k when j = k -> values a b
    | Some Scalar, Some _ -> holds a b
    | Some _, Some Scalar -> holds b a
    | Some _, Some _ -> raise Mismatch)

and unify_base ?at a b =
  let unify = unify ?at in
  match repr a, repr b with
  | Var x, Var y when x == y -> ()
  | Var ({ contents = Unbound { level; kind } } as v), t
  | t, Var ({ contents = Unbound { level; kind } } as v) ->
    (match kind, t with
     | Number, Var ({ contents = Unbound u } as w) ->
       w := Unbound { u with kind = Number };
       v := Link t
     | Number, t when not (numeric t) -> raise Mismatch
     | _ ->
       occurs_and_adjust v level t;
       v := Link t)
  | Int, Int
  | Float, Float
  | Bool, Bool
  | String, String
  | Date, Date
  | Duration, Duration
  | Period, Period -> ()
  | Nested x, Nested y -> unify x y
  | Tuple xs, Tuple ys when List.length xs = List.length ys -> List.iter2 unify xs ys
  | Variant (m, xs), Variant (n, ys) when m = n && List.length xs = List.length ys ->
    List.iter2 unify xs ys
  | Arrow (xs, x), Arrow (ys, y) when List.length xs = List.length ys ->
    List.iter2 unify xs ys;
    unify x y
  | Record r, Record s | Table r, Table s -> unify_rows ?at r s
  | _ -> raise Mismatch

and unify_rows ?at r s =
  let unify = unify ?at
  and unify_base = unify_base ?at in
  let r = resolve_row r
  and s = resolve_row s in
  let missing xs ys = List.filter (fun (n, _) -> not (List.mem_assoc n ys)) xs in
  List.iter (fun (n, t) -> Option.iter (unify t) (List.assoc_opt n s.fields)) r.fields;
  let only_r = missing r.fields s.fields
  and only_s = missing s.fields r.fields in
  let open_row fields rest = Record { fields; rest } in
  match r.rest, s.rest with
  | None, None -> if only_r <> [] || only_s <> [] then raise Mismatch
  | Some a, None ->
    if only_r <> [] then raise Mismatch;
    unify_base a (open_row only_s None)
  | None, Some b ->
    if only_s <> [] then raise Mismatch;
    unify_base b (open_row only_r None)
  | Some a, Some b when only_r = [] && only_s = [] -> unify_base a b
  | Some a, Some b ->
    if repr a == repr b then raise Mismatch;
    let level =
      match repr a, repr b with
      | Var { contents = Unbound x }, Var { contents = Unbound y } -> min x.level y.level
      | _ -> max_int
    in
    let rest = fresh_base level in
    unify_base a (open_row only_s (Some rest));
    unify_base b (open_row only_r (Some rest))
;;

let parts ?at ?(allowed = every) t =
  if shape_now t.shape = Some Vector && not (List.mem Vector allowed)
  then single (Nested t)
  else (
    restrict ?at allowed t.shape;
    t)
;;

let above level i =
  match !(find i) with
  | Free f -> f.level > level
  | Known _ | Linked _ -> false
;;

let generic level t =
  let found = ref false in
  let index i = if above level i then found := true in
  iter_all
    t
    ~types:(fun v ->
      match !v with
      | Unbound u when u.level > level -> found := true
      | _ -> ())
    ~shapes:index
    ~presences:index;
  !found
;;

let generalize_over level t others =
  let quantified = ref []
  and indices = ref [] in
  let rec visit i =
    let i = find i in
    if above level i && not (List.memq i !indices)
    then (
      indices := i :: !indices;
      match !i with
      | Free { rules; _ } ->
        List.iter
          (fun rule -> if not rule.settled then List.iter visit (members rule))
          rules
      | Known _ | Linked _ -> ())
  in
  List.iter
    (iter_all
       ~types:(fun v ->
         match !v with
         | Unbound u when u.level > level && not (List.memq v !quantified) ->
           quantified := v :: !quantified
         | _ -> ())
       ~shapes:visit
       ~presences:visit)
    (t :: others);
  { quantified = List.rev !quantified; indices = List.rev !indices; body = t }
;;

let generalize level t = generalize_over level t []

let instantiation level { quantified; indices; _ } =
  let type_vars =
    List.map
      (fun v ->
         match !v with
         | Unbound { kind; _ } -> v, fresh_base ~kind level
         | Link _ -> v, Var v)
      quantified
  in
  let copies =
    List.filter_map
      (fun i ->
         let i = find i in
         match !i with
         | Free f -> Some (i, ref (Free { f with level; rules = [] }))
         | Known _ | Linked _ -> None)
      indices
  in
  let index i =
    let i = find i in
    Option.value (List.assq_opt i copies) ~default:i
  in
  let pending =
    List.fold_left
      (fun pending (i, _) ->
         match !i with
         | Free { rules; _ } ->
           List.fold_left
             (fun pending rule ->
                if rule.settled || List.memq rule pending
                then pending
                else rule :: pending)
             pending
             rules
         | Known _ | Linked _ -> pending)
      []
      copies
  in
  List.iter
    (fun rule ->
       attach
         (match rule.constraint_ with
          | Join { into; from } -> Join { into = index into; from = List.map index from }
          | Select { into; by; column; other } ->
            Select
              { into = index into
              ; by = index by
              ; column = index column
              ; other = index other
              }))
    (List.rev pending);
  let rec copy t =
    { base = copy_base t.base; shape = index t.shape; presence = index t.presence }
  and copy_base b =
    match repr b with
    | Var v -> Option.value (List.assq_opt v type_vars) ~default:b
    | Nested t -> Nested (copy t)
    | Tuple ts -> Tuple (List.map copy ts)
    | Variant (n, ts) -> Variant (n, List.map copy ts)
    | Record row -> Record (copy_row row)
    | Table row -> Table (copy_row row)
    | Arrow (args, result) -> Arrow (List.map copy args, copy result)
    | b -> b
  and copy_row { fields; rest } =
    { fields = List.map (fun (n, t) -> n, copy t) fields
    ; rest = Option.map copy_base rest
    }
  in
  if quantified = [] && copies = [] then Fun.id else copy
;;

let instantiate level scheme = instantiation level scheme scheme.body

let field level row name =
  let rec through = function
    | None -> None
    | Some tail ->
      (match repr tail with
       | Record r | Table r ->
         (match List.assoc_opt name r.fields with
          | Some t -> Some t
          | None -> through r.rest)
       | Var { contents = Unbound _ } as v ->
         let t = fresh level in
         unify_base v (Record { fields = [ name, t ]; rest = Some (fresh_base level) });
         Some t
       | _ -> None)
  in
  match List.assoc_opt name row.fields with
  | Some t -> Some t
  | None -> through row.rest
;;

let known row = (resolve_row row).fields
let sexp_of_t t = Sexplib0.Sexp.Atom (display t)
let sexp_of_base b = Sexplib0.Sexp.Atom (display_base b)
