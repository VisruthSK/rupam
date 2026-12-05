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

type shape_var = shape_state ref

and shape_state =
  | Shape_free of
      { level : int
      ; allowed : shape list
      ; uses : use list
      ; joins : shape_join list
      ; selects : select list
      }
  | Shape_known of
      { shape : shape
      ; origin : use list
      }
  | Shape_link of shape_var

and shape_join =
  { result : shape_var
  ; operands : shape_var list
  ; mutable shapes_done : bool
  }

and presence_var = presence_state ref

and presence_state =
  | Presence_free of
      { level : int
      ; joins : presence_join list
      ; selects : select list
      }
  | Presence_known of bool
  | Presence_link of presence_var

and presence_join =
  { into : presence_var
  ; from : presence_var list
  ; mutable presence_done : bool
  }

and select =
  { chosen : presence_var
  ; by : shape_var
  ; column : presence_var
  ; other : presence_var
  ; mutable select_done : bool
  }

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
  ; shapes : shape_var list
  ; presences : presence_var list
  ; body : t
  }

exception Mismatch
exception Shapes of use * use

let every = [ Scalar; Vector; Column ]
let collection = [ Vector; Column ]
let mono body = { quantified = []; shapes = []; presences = []; body }
let closed fields = { fields; rest = None }

let rec find_shape (s : shape_var) =
  match !s with
  | Shape_link next ->
    let root = find_shape next in
    s := Shape_link root;
    root
  | _ -> s
;;

let rec find_presence (p : presence_var) =
  match !p with
  | Presence_link next ->
    let root = find_presence next in
    p := Presence_link root;
    root
  | _ -> p
;;

let shape_now s =
  match !(find_shape s) with
  | Shape_known { shape; _ } -> Some shape
  | _ -> None
;;

let presence_now p =
  match !(find_presence p) with
  | Presence_known b -> Some b
  | _ -> None
;;

let rec repr = function
  | Var { contents = Link b } -> repr b
  | b -> b
;;

let fresh_shape ?(allowed = every) level =
  ref (Shape_free { level; allowed; uses = []; joins = []; selects = [] })
;;

let known_shape shape = ref (Shape_known { shape; origin = [] })
let fresh_presence level = ref (Presence_free { level; joins = []; selects = [] })
let known_presence b = ref (Presence_known b)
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

let shape_uses s =
  match !(find_shape s) with
  | Shape_free { uses; _ } -> uses
  | Shape_known { origin; _ } -> origin
  | Shape_link _ -> []
;;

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

let distinct shapes =
  List.fold_left
    (fun acc s ->
       let s = find_shape s in
       if List.memq s acc then acc else s :: acc)
    []
    shapes
  |> List.rev
;;

let rec settle_presence (j : presence_join) =
  if not j.presence_done
  then (
    let into = find_presence j.into in
    let from = List.map find_presence j.from in
    if List.exists (fun p -> presence_now p = Some true) from
    then (
      j.presence_done <- true;
      set_presence into true)
    else (
      let free =
        List.fold_left
          (fun acc p ->
             if presence_now p = None && not (List.memq p acc) then p :: acc else acc)
          []
          from
      in
      match free with
      | [] ->
        j.presence_done <- true;
        set_presence into false
      | [ p ] ->
        j.presence_done <- true;
        merge_presence into p
      | _ ->
        if presence_now into = Some false
        then (
          j.presence_done <- true;
          List.iter (fun p -> set_presence p false) free)))

and settle_select (s : select) =
  if not s.select_done
  then (
    let take branch =
      s.select_done <- true;
      merge_presence s.chosen branch
    in
    match !(find_shape s.by) with
    | Shape_known { shape = Column; _ } -> take s.column
    | Shape_known _ -> take s.other
    | Shape_free { allowed; _ } when not (List.mem (Column : shape) allowed) ->
      take s.other
    | Shape_free _ | Shape_link _ ->
      (match presence_now s.column, presence_now s.other with
       | Some a, Some b when a = b ->
         s.select_done <- true;
         set_presence s.chosen a
       | _ -> ()))

and set_presence p b =
  let p = find_presence p in
  match !p with
  | Presence_known known -> if known <> b then raise Mismatch
  | Presence_free { joins; selects; _ } ->
    p := Presence_known b;
    List.iter settle_presence joins;
    List.iter settle_select selects
  | Presence_link _ -> assert false

and merge_presence a b =
  let a = find_presence a
  and b = find_presence b in
  if a != b
  then (
    match !a, !b with
    | Presence_known x, _ -> set_presence b x
    | _, Presence_known y -> set_presence a y
    | Presence_free x, Presence_free y ->
      a
      := Presence_free
           { level = min x.level y.level
           ; joins = x.joins @ y.joins
           ; selects = x.selects @ y.selects
           };
      b := Presence_link a;
      List.iter settle_presence (x.joins @ y.joins);
      List.iter settle_select (x.selects @ y.selects)
    | Presence_link _, _ | _, Presence_link _ -> assert false)
;;

let rec settle_shapes (j : shape_join) =
  if not j.shapes_done
  then (
    let result = find_shape j.result in
    let operands = distinct j.operands in
    let collections =
      List.filter_map
        (fun s ->
           match shape_now s with
           | Some Scalar | None -> None
           | Some k -> Some (k, s))
        operands
    in
    let free = List.filter (fun s -> shape_now s = None) operands in
    match collections with
    | (k, s) :: rest ->
      (match List.find_opt (fun (other, _) -> other <> k) rest with
       | Some (_, t) -> conflict (shape_uses s) (shape_uses t)
       | None ->
         j.shapes_done <- true;
         let because = shape_uses s in
         List.iter (fun s -> narrow s [ Scalar; k ] because) free;
         narrow result [ k ] because)
    | [] ->
      (match free with
       | [] ->
         j.shapes_done <- true;
         narrow result [ Scalar ] []
       | [ s ] ->
         j.shapes_done <- true;
         merge_shapes result s
       | _ ->
         (match shape_now result with
          | Some Scalar ->
            j.shapes_done <- true;
            List.iter (fun s -> narrow s [ Scalar ] (shape_uses result)) free
          | Some k -> List.iter (fun s -> narrow s [ Scalar; k ] (shape_uses result)) free
          | None -> ())))

and narrow s allowed because =
  let s = find_shape s in
  match !s with
  | Shape_known { shape; origin } ->
    if not (List.mem shape allowed) then conflict origin because
  | Shape_free f ->
    let narrowed = List.filter (fun k -> List.mem k allowed) f.allowed in
    let uses = add_uses f.uses because in
    (match narrowed with
     | [] -> conflict f.uses because
     | [ shape ] ->
       s := Shape_known { shape; origin = uses };
       List.iter settle_shapes f.joins;
       List.iter settle_select f.selects
     | _ ->
       s := Shape_free { f with allowed = narrowed; uses };
       if List.length narrowed < List.length f.allowed
       then (
         List.iter settle_shapes f.joins;
         List.iter settle_select f.selects))
  | Shape_link _ -> assert false

and merge_shapes a b =
  let a = find_shape a
  and b = find_shape b in
  if a != b
  then (
    match !a, !b with
    | Shape_known { shape; origin }, _ -> narrow b [ shape ] origin
    | _, Shape_known { shape; origin } -> narrow a [ shape ] origin
    | Shape_free x, Shape_free y ->
      let allowed = List.filter (fun k -> List.mem k y.allowed) x.allowed in
      if allowed = [] then conflict x.uses y.uses;
      a
      := Shape_free
           { level = min x.level y.level
           ; allowed = x.allowed
           ; uses = x.uses
           ; joins = x.joins @ y.joins
           ; selects = x.selects @ y.selects
           };
      b := Shape_link a;
      narrow a allowed y.uses;
      List.iter settle_shapes (x.joins @ y.joins);
      List.iter settle_select (x.selects @ y.selects)
    | Shape_link _, _ | _, Shape_link _ -> assert false)
;;

let restrict ?at allowed s =
  narrow s allowed (Option.to_list (Option.map (fun at -> { at; allowed }) at))
;;

let join_shapes level operands =
  let result = fresh_shape level in
  let j = { result; operands; shapes_done = false } in
  List.iter
    (fun s ->
       let s = find_shape s in
       match !s with
       | Shape_free f -> s := Shape_free { f with joins = j :: f.joins }
       | _ -> ())
    (result :: operands);
  settle_shapes j;
  result
;;

let attach_presence (j : presence_join) =
  List.iter
    (fun p ->
       let p = find_presence p in
       match !p with
       | Presence_free f -> p := Presence_free { f with joins = j :: f.joins }
       | _ -> ())
    (j.into :: j.from);
  settle_presence j
;;

let join_presence level from =
  let into = fresh_presence level in
  attach_presence { into; from; presence_done = false };
  into
;;

let at_most lower upper =
  attach_presence { into = upper; from = [ upper; lower ]; presence_done = false }
;;

let attach_select (s : select) =
  List.iter
    (fun p ->
       let p = find_presence p in
       match !p with
       | Presence_free f -> p := Presence_free { f with selects = s :: f.selects }
       | _ -> ())
    [ s.chosen; s.column; s.other ];
  (let by = find_shape s.by in
   match !by with
   | Shape_free f -> by := Shape_free { f with selects = s :: f.selects }
   | _ -> ());
  settle_select s
;;

let select_presence chosen ~by ~column ~other =
  attach_select { chosen; by; column; other; select_done = false }
;;

let rec iter_all ~types ~shapes ~presences t =
  shapes (find_shape t.shape);
  presences (find_presence t.presence);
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
  let free s = shape_now s = None in
  let collections, rest =
    List.partition
      (fun s ->
         match !(find_shape s) with
         | Shape_free { allowed; _ } -> not (List.mem Scalar allowed)
         | _ -> false)
      (List.filter free !shapes)
  in
  List.iter
    (fun s ->
       match !(find_shape s) with
       | Shape_free { allowed; _ } -> narrow s [ List.hd allowed ] []
       | _ -> ())
    collections;
  List.iter (fun s -> if free s then narrow s [ Scalar ] []) rest;
  List.iter (fun p -> if presence_now p = None then set_presence p false) !presences
;;

let default_numbers t =
  match repr t.base with
  | Arrow _ -> ()
  | _ -> default t
;;

let displays_column by =
  match !(find_shape by) with
  | Shape_known { shape; _ } -> shape = (Column : shape)
  | Shape_free { allowed; _ } ->
    List.mem (Column : shape) allowed && not (List.mem Scalar allowed)
  | Shape_link _ -> false
;;

let rec possibly_missing visible seen p =
  let p = find_presence p in
  match !p with
  | Presence_known b -> b
  | Presence_link _ -> false
  | Presence_free _ when List.memq p visible || List.memq p seen -> false
  | Presence_free { joins; selects; _ } ->
    let seen = p :: seen in
    let defined_by_join (j : presence_join) =
      (not j.presence_done) && find_presence j.into == p
    and defined_by_select (s : select) =
      (not s.select_done) && find_presence s.chosen == p
    in
    let joins = List.filter defined_by_join joins
    and selects = List.filter defined_by_select selects in
    let branches (s : select) =
      match !(find_shape s.by) with
      | Shape_free { allowed; _ } when List.mem Scalar allowed -> [ s.column; s.other ]
      | _ -> [ (if displays_column s.by then s.column else s.other) ]
    in
    (joins = [] && selects = [])
    || List.exists
         (fun (j : presence_join) -> List.exists (possibly_missing visible seen) j.from)
         joins
    || List.exists
         (fun s -> List.exists (possibly_missing visible seen) (branches s))
         selects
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
    match !(find_shape t.shape) with
    | Shape_known { shape = Vector; _ } -> "[" ^ inner ^ "]"
    | Shape_known { shape = Column; _ } -> "Column<" ^ inner ^ ">"
    | Shape_free { allowed; _ } when not (List.mem Scalar allowed) ->
      if allowed = [ Vector ] && not (List.memq (find_shape t.shape) columns)
      then "[" ^ inner ^ "]"
      else "Column<" ^ inner ^ ">"
    | _ -> inner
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
    ~shapes:(fun s ->
      match !s with
      | Shape_free f when f.level > level -> s := Shape_free { f with level }
      | _ -> ())
    ~presences:(fun p ->
      match !p with
      | Presence_free f when f.level > level -> p := Presence_free { f with level }
      | _ -> ())
;;

let numeric t =
  match repr t with
  | Int | Float -> true
  | _ -> false
;;

let allows s k =
  match !(find_shape s) with
  | Shape_free { allowed; _ } -> List.mem k allowed
  | Shape_known { shape; _ } -> shape = k
  | Shape_link _ -> false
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

let generic level t =
  let found = ref false in
  iter_all
    t
    ~types:(fun v ->
      match !v with
      | Unbound u when u.level > level -> found := true
      | _ -> ())
    ~shapes:(fun s ->
      match !s with
      | Shape_free f when f.level > level -> found := true
      | _ -> ())
    ~presences:(fun p ->
      match !p with
      | Presence_free f when f.level > level -> found := true
      | _ -> ());
  !found
;;

let generalize_over level t others =
  let quantified = ref []
  and shapes = ref []
  and presences = ref [] in
  let rec visit_shape s =
    let s = find_shape s in
    match !s with
    | Shape_free f when f.level > level && not (List.memq s !shapes) ->
      shapes := s :: !shapes;
      List.iter
        (fun (j : shape_join) ->
           if not j.shapes_done then List.iter visit_shape (j.result :: j.operands))
        f.joins;
      List.iter visit_select f.selects
    | _ -> ()
  and visit_presence p =
    let p = find_presence p in
    match !p with
    | Presence_free f when f.level > level && not (List.memq p !presences) ->
      presences := p :: !presences;
      List.iter
        (fun (j : presence_join) ->
           if not j.presence_done then List.iter visit_presence (j.into :: j.from))
        f.joins;
      List.iter visit_select f.selects
    | _ -> ()
  and visit_select (s : select) =
    if not s.select_done
    then (
      visit_shape s.by;
      List.iter visit_presence [ s.chosen; s.column; s.other ])
  in
  List.iter
    (iter_all
       ~types:(fun v ->
         match !v with
         | Unbound u when u.level > level && not (List.memq v !quantified) ->
           quantified := v :: !quantified
         | _ -> ())
       ~shapes:visit_shape
       ~presences:visit_presence)
    (t :: others);
  { quantified = List.rev !quantified
  ; shapes = List.rev !shapes
  ; presences = List.rev !presences
  ; body = t
  }
;;

let generalize level t = generalize_over level t []

let instantiation level { quantified; shapes; presences; _ } =
  let type_vars =
    List.map
      (fun v ->
         match !v with
         | Unbound { kind; _ } -> v, fresh_base ~kind level
         | Link _ -> v, Var v)
      quantified
  in
  let shape_vars =
    List.filter_map
      (fun s ->
         match !(find_shape s) with
         | Shape_free { allowed; uses; _ } ->
           Some (s, ref (Shape_free { level; allowed; uses; joins = []; selects = [] }))
         | _ -> None)
      shapes
  in
  let presence_vars =
    List.filter_map
      (fun p ->
         match !(find_presence p) with
         | Presence_free _ -> Some (p, fresh_presence level)
         | _ -> None)
      presences
  in
  let shape s =
    let s = find_shape s in
    Option.value (List.assq_opt s shape_vars) ~default:s
  in
  let presence p =
    let p = find_presence p in
    Option.value (List.assq_opt p presence_vars) ~default:p
  in
  let shape_joins = ref []
  and presence_joins = ref []
  and pending_selects = ref [] in
  let collect pending finished =
    List.iter (fun c ->
      if (not (finished c)) && not (List.memq c !pending) then pending := c :: !pending)
  in
  let collect_selects = collect pending_selects (fun (s : select) -> s.select_done) in
  List.iter
    (fun (s, _) ->
       match !s with
       | Shape_free { joins; selects; _ } ->
         collect shape_joins (fun (j : shape_join) -> j.shapes_done) joins;
         collect_selects selects
       | _ -> ())
    shape_vars;
  List.iter
    (fun (p, _) ->
       match !p with
       | Presence_free { joins; selects; _ } ->
         collect presence_joins (fun (j : presence_join) -> j.presence_done) joins;
         collect_selects selects
       | _ -> ())
    presence_vars;
  List.iter
    (fun (j : shape_join) ->
       let copy = join_shapes level (List.map shape j.operands) in
       merge_shapes copy (shape j.result))
    (List.rev !shape_joins);
  List.iter
    (fun (j : presence_join) ->
       attach_presence
         { into = presence j.into
         ; from = List.map presence j.from
         ; presence_done = false
         })
    (List.rev !presence_joins);
  List.iter
    (fun (s : select) ->
       attach_select
         { chosen = presence s.chosen
         ; by = shape s.by
         ; column = presence s.column
         ; other = presence s.other
         ; select_done = false
         })
    (List.rev !pending_selects);
  let rec copy t =
    { base = copy_base t.base; shape = shape t.shape; presence = presence t.presence }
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
  if quantified = [] && shape_vars = [] && presence_vars = [] then Fun.id else copy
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
