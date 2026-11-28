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
      ; uses : use list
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
  | Int
  | Float
  | Bool
  | String
  | Date
  | Duration
  | Period
  | Option of t
  | List of t
  | Column of t
  | Tuple of t list
  | Record of row
  | Table of row
  | Variant of string * t list
  | Arrow of t list * t
  | Var of var ref
  | Shaped of shape_var * t
  | Maybe of presence_var * t

and row =
  { fields : (string * t) list
  ; rest : t option
  }

and var =
  | Unbound of
      { level : int
      ; kind : kind
      }
  | Link of t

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
let fresh ?(kind = Any) level = Var (ref (Unbound { level; kind }))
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
  | Var { contents = Link t } -> repr t
  | Shaped (s, t) as shaped ->
    (match shape_now s with
     | Some Scalar -> repr t
     | Some Vector -> List t
     | Some Column -> Column t
     | None -> shaped)
  | Maybe (p, t) as maybe ->
    (match presence_now p, repr t with
     | _, (Option _ as o) -> o
     | Some false, t -> t
     | Some true, t -> Option t
     | None, _ -> maybe)
  | t -> t
;;

let fresh_shape ?(allowed = every) level =
  ref (Shape_free { level; allowed; uses = []; joins = []; selects = [] })
;;

let known_shape shape = ref (Shape_known { shape; uses = [] })
let fresh_presence level = ref (Presence_free { level; joins = []; selects = [] })
let known_presence b = ref (Presence_known b)

let shape_uses s =
  match !(find_shape s) with
  | Shape_free { uses; _ } | Shape_known { uses; _ } -> uses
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
  | Shape_known { shape; uses } ->
    if not (List.mem shape allowed)
    then conflict uses because
    else if because <> []
    then s := Shape_known { shape; uses = add_uses uses because }
  | Shape_free f ->
    let narrowed = List.filter (fun k -> List.mem k allowed) f.allowed in
    let uses = add_uses f.uses because in
    (match narrowed with
     | [] -> conflict f.uses because
     | [ shape ] ->
       s := Shape_known { shape; uses };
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
    | Shape_known { shape; uses }, _ -> narrow b [ shape ] uses
    | _, Shape_known { shape; uses } -> narrow a [ shape ] uses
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

let rec optional t =
  match repr t with
  | Option _ -> t
  | List inner -> List (optional inner)
  | Column inner -> Column (optional inner)
  | Shaped (s, inner) -> Shaped (s, optional inner)
  | Maybe (_, inner) -> optional inner
  | t -> Option t
;;

let rec present t =
  match repr t with
  | Option inner | Maybe (_, inner) -> present inner
  | List inner -> List (present inner)
  | Column inner -> Column (present inner)
  | Shaped (s, inner) -> Shaped (s, present inner)
  | t -> t
;;

let rec is_optional t =
  match repr t with
  | Option _ -> true
  | List inner | Column inner | Shaped (_, inner) | Maybe (_, inner) -> is_optional inner
  | _ -> false
;;

let rec element t =
  match repr t with
  | Column inner -> inner
  | Shaped (s, inner) when shape_now s <> Some Vector -> element inner
  | t -> t
;;

let scalar t = present (element t)

let rec iter_all ~types ~shapes ~presences t =
  let go = iter_all ~types ~shapes ~presences in
  match repr t with
  | Var v -> types v
  | Shaped (s, t) ->
    shapes (find_shape s);
    go t
  | Maybe (p, t) ->
    presences (find_presence p);
    go t
  | Option t | List t | Column t -> go t
  | Tuple ts | Variant (_, ts) -> List.iter go ts
  | Record row | Table row ->
    List.iter (fun (_, t) -> go t) row.fields;
    Option.iter go row.rest
  | Arrow (args, result) -> List.iter go (result :: args)
  | Int | Float | Bool | String | Date | Duration | Period -> ()
;;

let ignore_var _ = ()

let rec resolve t =
  match repr t with
  | Option t -> optional (resolve t)
  | List t -> List (resolve t)
  | Column t -> Column (resolve t)
  | Shaped (s, t) -> Shaped (s, resolve t)
  | Maybe (p, t) -> Maybe (p, resolve t)
  | Tuple ts -> Tuple (List.map resolve ts)
  | Variant (n, ts) -> Variant (n, List.map resolve ts)
  | Record row -> Record (resolve_row row)
  | Table row -> Table (resolve_row row)
  | Arrow (args, result) -> Arrow (List.map resolve args, resolve result)
  | t -> t

and resolve_row row =
  let rec flatten fields = function
    | None -> fields, None
    | Some t ->
      (match repr t with
       | Record { fields = more; rest } | Table { fields = more; rest } ->
         flatten (fields @ more) rest
       | t -> fields, Some t)
  in
  let fields, rest = flatten row.fields row.rest in
  { fields = List.map (fun (n, t) -> n, resolve t) fields
  ; rest = Option.map resolve rest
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
  match repr t with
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
  let rec render (columns, visible) t =
    let show = render (columns, visible) in
    match repr t with
    | Int -> "Int"
    | Float -> "Float"
    | Bool -> "Bool"
    | String -> "String"
    | Date -> "Date"
    | Duration -> "Duration"
    | Period -> "Period"
    | Option t -> show t ^ "?"
    | List t -> "[" ^ show t ^ "]"
    | Column t -> "Column<" ^ show t ^ ">"
    | Shaped (s, t) ->
      (match !(find_shape s) with
       | Shape_free { allowed; _ } when not (List.mem Scalar allowed) ->
         if allowed = [ Vector ] && not (List.memq (find_shape s) columns)
         then "[" ^ show t ^ "]"
         else "Column<" ^ show t ^ ">"
       | _ -> show t)
    | Maybe (p, t) -> if possibly_missing visible [] p then show t ^ "?" else show t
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
    let rest = Option.to_list (Option.map (fun t -> ".." ^ render context t) row.rest) in
    "{" ^ String.concat ", " (fields @ rest) ^ "}"
  in
  render ([], [])
;;

let display t = printer () t

let occurs_and_adjust var level t =
  iter_all
    t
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
  let unify = unify ?at in
  let shape s k = restrict ?at [ k ] s in
  match repr a, repr b with
  | Var x, Var y when x == y -> ()
  | Var ({ contents = Unbound { level; kind } } as v), t
  | t, Var ({ contents = Unbound { level; kind } } as v) ->
    (match kind, t with
     | Number, Var ({ contents = Unbound u } as w) ->
       w := Unbound { u with kind = Number };
       v := Link t
     | Number, Shaped (s, inner) ->
       shape s Scalar;
       unify (Var v) inner
     | Number, Maybe (p, inner) ->
       set_presence p false;
       unify (Var v) inner
     | Number, t when not (numeric t) -> raise Mismatch
     | _ ->
       occurs_and_adjust v level t;
       v := Link t)
  | Shaped (s, x), Shaped (r, y) ->
    merge_shapes s r;
    unify x y
  | Shaped (s, x), (List t as l) | (List t as l), Shaped (s, x) ->
    if allows s Vector
    then (
      shape s Vector;
      unify x t)
    else (
      shape s Scalar;
      unify x l)
  | Shaped (s, x), Column t | Column t, Shaped (s, x) ->
    shape s Column;
    unify x t
  | Shaped (s, x), t | t, Shaped (s, x) ->
    shape s Scalar;
    unify x t
  | Maybe (p, x), Maybe (q, y) ->
    merge_presence p q;
    unify x y
  | Maybe (p, x), Option t | Option t, Maybe (p, x) ->
    set_presence p true;
    unify x t
  | Maybe (p, x), t | t, Maybe (p, x) ->
    set_presence p false;
    unify x t
  | Int, Int
  | Float, Float
  | Bool, Bool
  | String, String
  | Date, Date
  | Duration, Duration
  | Period, Period -> ()
  | Option a, Option b | List a, List b | Column a, Column b -> unify a b
  | Tuple xs, Tuple ys when List.length xs = List.length ys -> List.iter2 unify xs ys
  | Variant (m, xs), Variant (n, ys) when m = n && List.length xs = List.length ys ->
    List.iter2 unify xs ys
  | Arrow (xs, x), Arrow (ys, y) when List.length xs = List.length ys ->
    List.iter2 unify xs ys;
    unify x y
  | Record r, Record s | Table r, Table s -> unify_rows ?at r s
  | _ -> raise Mismatch

and unify_rows ?at r s =
  let unify = unify ?at in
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
    unify a (open_row only_s None)
  | None, Some b ->
    if only_s <> [] then raise Mismatch;
    unify b (open_row only_r None)
  | Some a, Some b when only_r = [] && only_s = [] -> unify a b
  | Some a, Some b ->
    if repr a == repr b then raise Mismatch;
    let level =
      match repr a, repr b with
      | Var { contents = Unbound x }, Var { contents = Unbound y } -> min x.level y.level
      | _ -> max_int
    in
    let rest = fresh level in
    unify a (open_row only_s (Some rest));
    unify b (open_row only_r (Some rest))
;;

type parts =
  { shape : shape_var
  ; presence : presence_var
  ; value : t
  }

let rec parts ?at ?(allowed = every) level t =
  let restrict = restrict ?at in
  let fixed shape presence value =
    let s = known_shape shape in
    restrict allowed s;
    { shape = s; presence = known_presence presence; value }
  in
  let inner shape value =
    match repr value with
    | Option v -> fixed shape true v
    | Maybe (p, v) ->
      let s = known_shape shape in
      restrict allowed s;
      { shape = s; presence = p; value = v }
    | Var { contents = Unbound { kind = Any; level = l } } as v ->
      let p = fresh_presence l
      and value = fresh l in
      unify v (Maybe (p, value));
      let s = known_shape shape in
      restrict allowed s;
      { shape = s; presence = p; value }
    | v -> fixed shape false v
  in
  let rec linked = function
    | Var { contents = Link t } -> linked t
    | t -> t
  in
  match linked t, repr t with
  | Shaped (s, inner_type), _ ->
    restrict allowed s;
    let p = parts ?at level inner_type in
    { p with shape = s }
  | _, List v when List.mem Vector allowed -> inner Vector v
  | _, Column v -> inner Column v
  | _, (Var { contents = Unbound { kind = Any; level = l } } as v) ->
    let s = fresh_shape l
    and p = fresh_presence l
    and value = fresh l in
    unify v (Shaped (s, Maybe (p, value)));
    restrict allowed s;
    { shape = s; presence = p; value }
  | _, t -> inner Scalar t
;;

let assemble { shape; presence; value } = Shaped (shape, Maybe (presence, value))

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
         | Unbound { kind; _ } -> v, fresh ~kind level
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
  let collect_selects =
    List.iter (fun (s : select) ->
      if (not s.select_done) && not (List.memq s !pending_selects)
      then pending_selects := s :: !pending_selects)
  in
  List.iter
    (fun (s, _) ->
       match !s with
       | Shape_free { joins; selects; _ } ->
         List.iter
           (fun (j : shape_join) ->
              if (not j.shapes_done) && not (List.memq j !shape_joins)
              then shape_joins := j :: !shape_joins)
           joins;
         collect_selects selects
       | _ -> ())
    shape_vars;
  List.iter
    (fun (p, _) ->
       match !p with
       | Presence_free { joins; selects; _ } ->
         List.iter
           (fun (j : presence_join) ->
              if (not j.presence_done) && not (List.memq j !presence_joins)
              then presence_joins := j :: !presence_joins)
           joins;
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
    match repr t with
    | Var v -> Option.value (List.assq_opt v type_vars) ~default:t
    | Shaped (s, t) -> Shaped (shape s, copy t)
    | Maybe (p, t) -> Maybe (presence p, copy t)
    | Option t -> Option (copy t)
    | List t -> List (copy t)
    | Column t -> Column (copy t)
    | Tuple ts -> Tuple (List.map copy ts)
    | Variant (n, ts) -> Variant (n, List.map copy ts)
    | Record row -> Record (copy_row row)
    | Table row -> Table (copy_row row)
    | Arrow (args, result) -> Arrow (List.map copy args, copy result)
    | t -> t
  and copy_row { fields; rest } =
    { fields = List.map (fun (n, t) -> n, copy t) fields; rest = Option.map copy rest }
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
         unify v (Record { fields = [ name, t ]; rest = Some (fresh level) });
         Some t
       | _ -> None)
  in
  match List.assoc_opt name row.fields with
  | Some t -> Some t
  | None -> through row.rest
;;

let known row = (resolve_row row).fields
let sexp_of_t t = Sexplib0.Sexp.Atom (display t)
