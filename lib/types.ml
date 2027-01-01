module S = Solve

type kind =
  | Any
  | Sortable
  | Comparable
  | Number
  | Date_or_duration
  | Date_or_period

type shape = S.shape =
  | Scalar
  | Vector
  | Column

type span = S.span

type use = S.use =
  { at : span
  ; allowed : shape list
  }

type index = S.index
type shape_var = index
type presence_var = index
type order_var = index

type order = S.order =
  { enum : string
  ; listing : string list
  ; ordered : bool
  ; reordered : span option
  }

type t =
  { base : base
  ; shape : shape_var
  ; presence : presence_var
  ; order : order_var
  }

and base =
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
  | Tuple of t list
  | Record of row
  | Table of row
  | Variant of string * t list
  | Enum of enumeration
  | Newtype of newtype
  | Arrow of t list * t
  | Nested of t
  | Var of var ref

and enumeration =
  { name : string
  ; levels : (string * Syntax.literal) list
  ; ordered : bool
  }

and newtype =
  { name : string
  ; holds : base
  ; comparable : bool
  ; within : Interval.t option
  }

and row =
  { fields : (string * t) list
  ; rest : base option
  }

and var =
  | Unbound of
      { level : int
      ; kind : kind
      ; width : index option
      ; stamp : int
      ; alike : var ref list
      }
  | Link of base

type scheme =
  { quantified : var ref list
  ; indices : index list
  ; body : t
  }

type comparison = S.comparison =
  | Whole
  | Item_by_item of Syntax.binary

exception Mismatch = S.Mismatch
exception Both_vectors = S.Both_vectors
exception Shapes = S.Shapes
exception Orders = S.Orders

let every = S.every
let collection = [ Vector; Column ]
let mono body = { quantified = []; indices = []; body }
let closed fields = { fields; rest = None }
let shape_now = S.shape_now
let presence_now = S.presence_now
let allows = S.allows
let fresh_shape = S.fresh_shape
let known_shape = S.known_shape
let fresh_presence = S.fresh_presence
let known_presence = S.known_presence
let fresh_order = S.fresh_order
let known_order = S.known_order
let restrict = S.restrict
let set_presence = S.set_presence
let merge_shapes = S.merge
let at_most = S.at_most
let select_presence = S.select

let join fresh level from =
  let into = fresh level in
  S.join into from;
  into
;;

let join_shapes = join (fun level -> fresh_shape level)
let join_presence = join fresh_presence

let compare_shapes comparison level (a : t) (b : t) =
  let into = fresh_shape level
  and presence = fresh_presence level in
  let items = join_presence level [ a.presence; b.presence ] in
  S.relate comparison ~into ~presence ~items a.shape b.shape;
  into, presence
;;

let either_shape t = allows t.shape Scalar && allows t.shape Vector

let by_item parameters result =
  either_shape result && not (S.compares_whole (List.map (fun t -> t.shape) parameters))
;;

let follow_orders level from =
  let into = S.fresh_order level in
  S.follow into (List.map (fun t -> t.order) from);
  into
;;

let tie_orders a b = S.merge a.order b.order

let rec repr = function
  | Var { contents = Link b } -> repr b
  | Var ({ contents = Unbound { width = Some width; _ } } as v) as b ->
    (match S.width_now width with
     | None -> b
     | Some settled ->
       let base =
         match settled with
         | Exact -> Int
         | Binary64 -> Float
       in
       v := Link base;
       base)
  | b -> b
;;

let same_enum (a : enumeration) (b : enumeration) = a.name = b.name

let declared_order ({ name; levels; ordered } : enumeration) =
  { enum = name; listing = List.map fst levels; ordered; reordered = None }
;;

let order_now t = S.order_now t.order

let enum_order t =
  match repr t.base with
  | Enum enumeration ->
    Some (Option.value (order_now t) ~default:(declared_order enumeration))
  | _ -> None
;;

let listed ({ listing; _ } : order) (enumeration : enumeration) =
  { enumeration with
    levels = List.map (fun level -> level, List.assoc level enumeration.levels) listing
  }
;;

let ordered_levels ({ levels; ordered; _ } : enumeration) =
  String.concat
    (if ordered then " < " else ", ")
    (List.map (fun (level, _) -> Identifier.quote level) levels)
;;

let stored_base ({ levels; _ } : enumeration) =
  match snd (List.hd levels) with
  | Int _ -> Int
  | Float _ -> Float
  | Bool _ -> Bool
  | Date _ -> Date
  | Time _ -> Time
  | Text _ | Regex _ | Absent -> String
;;

let representation b =
  match repr b with
  | Newtype { holds; _ } -> holds
  | Enum _ -> String
  | b -> b
;;

let variable ?width kind level =
  Var (ref (Unbound { level; kind; width; stamp = S.stamp (); alike = [] }))
;;

let fresh_base ?(kind = Any) level =
  match kind with
  | Number -> variable ~width:(S.fresh_width level) kind level
  | Any | Sortable | Comparable | Date_or_duration | Date_or_period -> variable kind level
;;

let width b =
  match repr b with
  | Int -> Some (S.known_width Exact)
  | Float -> Some (S.known_width Binary64)
  | Var { contents = Unbound { width; _ } } -> width
  | _ -> None
;;

let has_width b = Option.is_some (width b)

let widest level bases =
  let into = S.fresh_width level in
  S.join into (List.filter_map width bases);
  repr (variable ~width:into Number level)
;;

let same_width a b =
  match width a, width b with
  | Some a, Some b ->
    S.root a == S.root b
    || (Option.is_some (S.width_now a) && S.width_now a = S.width_now b)
  | _ -> false
;;

let single base =
  { base
  ; shape = known_shape Scalar
  ; presence = known_presence false
  ; order = S.fresh_order max_int
  }
;;

let fresh ?(kind = Any) level =
  match kind with
  | Sortable | Comparable | Number | Date_or_duration | Date_or_period ->
    single (fresh_base ~kind level)
  | Any ->
    { base = fresh_base level
    ; shape = fresh_shape level
    ; presence = fresh_presence level
    ; order = S.fresh_order level
    }
;;

let fresh_element level =
  { base = fresh_base level
  ; shape = known_shape Scalar
  ; presence = fresh_presence level
  ; order = S.fresh_order level
  }
;;

let present t =
  match shape_now t.shape, presence_now t.presence, repr t.base with
  | Some Scalar, Some true, Nested inner -> inner
  | _ -> { t with presence = known_presence false }
;;

let optional t =
  match shape_now t.shape with
  | Some Vector -> { (single (Nested t)) with presence = known_presence true }
  | _ -> { t with presence = known_presence true }
;;

let vector t =
  match shape_now t.shape with
  | Some (Vector | Column) -> { (single (Nested t)) with shape = known_shape Vector }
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

let rec iter_all ?(widths = ignore) ?(orders = fun _ _ -> ()) ~types ~shapes ~presences t =
  shapes (S.root t.shape);
  presences (S.root t.presence);
  orders t.base (S.root t.order);
  iter_base ~widths ~types ~shapes ~presences ~orders t.base

and iter_base ?(widths = ignore) ?(orders = fun _ _ -> ()) ~types ~shapes ~presences b =
  let go = iter_all ~widths ~types ~shapes ~presences ~orders in
  match repr b with
  | Var ({ contents = Unbound { width; _ } } as v) ->
    types v;
    Option.iter widths width
  | Var _ -> ()
  | Nested t -> go t
  | Tuple ts | Variant (_, ts) -> List.iter go ts
  | Record row | Table row ->
    List.iter (fun (_, t) -> go t) row.fields;
    Option.iter (iter_base ~widths ~types ~shapes ~presences ~orders) row.rest
  | Arrow (args, result) -> List.iter go (result :: args)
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
  | Newtype _ -> ()
;;

let rec resolve t = { t with base = resolve_base t.base }

and resolve_base b =
  match repr b with
  | Nested t -> Nested (resolve t)
  | Tuple ts -> Tuple (List.map resolve ts)
  | Variant (n, ts) -> Variant (n, List.map resolve ts)
  | Record row -> Record (resolve_row row)
  | Table row -> Table (resolve_row row)
  | Arrow (args, result) -> Arrow (List.map resolve args, resolve result)
  | ( Int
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
    | Var _ ) as b -> b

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

let may_list_levels b =
  match repr b with
  | Enum _ | Var { contents = Unbound { kind = Any | Sortable | Comparable; _ } } -> true
  | _ -> false
;;

let indices t =
  let shapes = ref []
  and presences = ref [] in
  iter_all
    t
    ~types:ignore
    ~shapes:(fun s -> shapes := s :: !shapes)
    ~presences:(fun p -> presences := p :: !presences);
  !shapes, !presences
;;

let default ?(numbers = true) t =
  if numbers
  then
    iter_all t ~shapes:ignore ~presences:ignore ~types:(fun v ->
      match !v with
      | Unbound { width = Some width; _ } -> S.set_width width Exact
      | Unbound { kind = Sortable | Comparable; _ } -> v := Link Int
      | _ -> ());
  let shapes, presences = indices t in
  S.default ~shapes ~presences;
  iter_all t ~types:ignore ~shapes:ignore ~presences:ignore ~orders:(fun base order ->
    match repr base with
    | Enum enumeration -> S.default_order order (declared_order enumeration)
    | _ -> ())
;;

let default_numbers t =
  match repr t.base with
  | Arrow _ -> ()
  | _ -> default t
;;

let still_alike v =
  match !v with
  | Unbound { alike; _ } ->
    List.filter
      (fun w ->
         w != v
         &&
         match !w with
         | Unbound _ -> true
         | Link _ -> false)
      alike
  | Link _ -> []
;;

let printer ?(constant = []) () =
  let marks = ref constant in
  let names = ref [] in
  let name v kind =
    let alike = v :: still_alike v in
    match List.find_opt (fun (w, _) -> List.memq w alike) !names with
    | Some (_, (_, n)) -> n
    | None ->
      let same = List.length (List.filter (fun (_, (k, _)) -> k = kind) !names) in
      let n =
        match kind, same with
        | Sortable, 0 -> "Sortable"
        | Sortable, n -> "Sortable" ^ string_of_int (n + 1)
        | Comparable, 0 -> "Comparable"
        | Comparable, n -> "Comparable" ^ string_of_int (n + 1)
        | Number, _ -> "Number"
        | Date_or_duration, 0 -> "DateOrDuration"
        | Date_or_duration, n -> "DateOrDuration" ^ string_of_int (n + 1)
        | Date_or_period, 0 -> "DateOrPeriod"
        | Date_or_period, n -> "DateOrPeriod" ^ string_of_int (n + 1)
        | Any, n when n < 26 -> String.make 1 (Char.chr (Char.code 'a' + n))
        | Any, n -> "t" ^ string_of_int n
      in
      names := (v, (kind, n)) :: !names;
      n
  in
  let rec render ((columns, visible) as context) t =
    let base =
      match repr t.base, order_now t with
      | Enum ({ name; _ } as enumeration), Some order
        when order.ordered
             && order <> { (declared_order enumeration) with reordered = order.reordered }
        ->
        let levels = ordered_levels (listed order enumeration) in
        name ^ "(" ^ levels ^ ")"
      | _ -> render_base context t.base
    in
    let inner = if S.possibly_missing ~visible t.presence then base ^ "?" else base in
    match shape_now t.shape with
    | Some Vector -> "[" ^ inner ^ "]"
    | Some Column -> "Column<" ^ inner ^ ">"
    | None when not (allows t.shape Scalar) ->
      if S.shapes t.shape = [ Vector ] && not (List.memq (S.root t.shape) columns)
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
    | Path -> "Path"
    | Date -> "Date"
    | Time -> "Time"
    | Regex -> "Regex"
    | Duration -> "Duration"
    | Period -> "Period"
    | Nested t -> show t
    | Tuple ts -> "(" ^ String.concat ", " (List.map show ts) ^ ")"
    | Record row -> render_row (columns, visible) row
    | Table row -> "Table<" ^ render_row (columns, visible) row ^ ">"
    | Variant (n, []) | Newtype { name = n; _ } | Enum { name = n; _ } -> n
    | Variant (n, ts) -> n ^ "<" ^ String.concat ", " (List.map show ts) ^ ">"
    | Arrow (args, result) ->
      let collections = fst (indices result) in
      let parameters = List.concat_map (fun a -> snd (indices a)) args in
      let inner = collections @ columns, parameters @ visible in
      let marked = !marks in
      marks := [];
      let args =
        List.mapi
          (fun i arg ->
             (if List.nth_opt marked i = Some true then "constant " else "")
             ^ render inner arg)
          args
      in
      "(" ^ String.concat ", " args ^ ") -> " ^ render inner result
    | Var ({ contents = Unbound { kind; _ } } as v) -> name v kind
    | Var _ -> assert false
  and render_row context row =
    let row = resolve_row row in
    let fields =
      List.map (fun (n, t) -> Identifier.quote n ^ ": " ^ render context t) row.fields
    in
    let rest =
      Option.to_list (Option.map (fun b -> "..." ^ render_base context b) row.rest)
    in
    "{" ^ String.concat ", " (fields @ rest) ^ "}"
  in
  render ([], []), render_base ([], [])
;;

let display ?constant t = fst (printer ?constant ()) t
let display_base b = snd (printer ()) b

let numeric t =
  match repr t with
  | Int | Float -> true
  | _ -> false
;;

let join_alike v w =
  let together =
    List.fold_left
      (fun found v -> if List.memq v found then found else v :: found)
      []
      ((v :: still_alike v) @ (w :: still_alike w))
  in
  let level_of v =
    match !v with
    | Unbound { level; _ } -> level
    | Link _ -> max_int
  in
  let level = List.fold_left (fun level v -> min level (level_of v)) max_int together in
  List.iter
    (fun v ->
       match !v with
       | Unbound u -> v := Unbound { u with level; alike = together }
       | Link _ -> ())
    together
;;

let rec reordered level b =
  let whole t = { t with base = reordered level t.base; order = S.fresh_order level } in
  match repr b with
  | Var ({ contents = Unbound { kind = Any; level; _ } } as v) ->
    let w =
      ref (Unbound { level; kind = Any; width = None; stamp = S.stamp (); alike = [] })
    in
    join_alike v w;
    Var w
  | Nested t -> Nested (whole t)
  | Tuple ts -> Tuple (List.map whole ts)
  | Variant (n, ts) -> Variant (n, List.map whole ts)
  | Arrow (args, result) -> Arrow (List.map whole args, whole result)
  | Record row -> Record (reordered_row level row)
  | Table row -> Table (reordered_row level row)
  | ( Int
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
    | Var _ ) as b -> b

and reordered_row level { fields; rest } =
  { fields =
      List.map
        (fun (n, t) ->
           n, { t with base = reordered level t.base; order = S.fresh_order level })
        fields
  ; rest = Option.map (reordered level) rest
  }
;;

let occurs_and_adjust var level b =
  let alike =
    match b with
    | Var _ -> []
    | _ -> still_alike var
  in
  iter_base
    b
    ~types:(fun v ->
      if v == var || List.memq v alike then raise Mismatch;
      match !v with
      | Unbound u when u.level > level ->
        List.iter
          (fun v ->
             match !v with
             | Unbound u -> v := Unbound { u with level }
             | Link _ -> ())
          (v :: still_alike v)
      | _ -> ())
    ~widths:(S.lower_level level)
    ~shapes:(S.lower_level level)
    ~presences:(S.lower_level level)
    ~orders:(fun _ -> S.lower_level level)
;;

type meeting =
  | Narrowed of kind
  | Only_date

let meet a b =
  match a, b with
  | Any, k | k, Any -> Narrowed k
  | Sortable, ((Sortable | Comparable | Number) as k)
  | ((Comparable | Number) as k), Sortable -> Narrowed k
  | Comparable, Comparable -> Narrowed Comparable
  | Comparable, Number | Number, Comparable | Number, Number -> Narrowed Number
  | Date_or_duration, Date_or_duration -> Narrowed Date_or_duration
  | Date_or_period, Date_or_period -> Narrowed Date_or_period
  | (Sortable | Comparable), (Date_or_duration | Date_or_period)
  | (Date_or_duration | Date_or_period), (Sortable | Comparable)
  | Date_or_duration, Date_or_period
  | Date_or_period, Date_or_duration -> Only_date
  | Number, (Date_or_duration | Date_or_period)
  | (Date_or_duration | Date_or_period), Number -> raise Mismatch
;;

let admits kind t =
  match kind, t with
  | Any, _
  | Sortable, (Bool | String | Date | Time | Enum _)
  | Comparable, (Bool | String | Date | Time)
  | Date_or_duration, (Date | Duration)
  | Date_or_period, (Date | Period) -> true
  | (Sortable | Comparable), Newtype { comparable; _ } -> comparable
  | Comparable, Enum { ordered; _ } -> ordered
  | (Sortable | Comparable | Number), t -> numeric t
  | (Date_or_duration | Date_or_period), _ -> false
;;

let rec unordered_enum base =
  match repr base with
  | Enum ({ ordered = false; _ } as enumeration) -> Some enumeration
  | Nested t -> unordered_enum t.base
  | _ -> None
;;

let rec needs_order base =
  match repr base with
  | Var { contents = Unbound { kind = Comparable; _ } } -> true
  | Nested t -> needs_order t.base
  | _ -> false
;;

let rec unify ?at ?(alike = false) a b =
  let restrict = restrict ?at in
  let values a b =
    S.merge a.presence b.presence;
    if not alike then S.merge a.order b.order;
    unify_base ?at ~alike a.base b.base
  in
  let holds single collection =
    set_presence single.presence false;
    unify_base ?at ~alike single.base (Nested collection)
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
      S.merge a.shape b.shape;
      values a b
    | None, Some k -> towards a b k
    | Some k, None -> towards b a k
    | Some j, Some k when j = k -> values a b
    | Some Scalar, Some _ -> holds a b
    | Some _, Some Scalar -> holds b a
    | Some _, Some _ -> raise Mismatch)

and unify_base ?at ?(alike = false) a b =
  let unify = unify ?at ~alike in
  match repr a, repr b with
  | Var x, Var y when x == y -> ()
  | ( Var ({ contents = Unbound { kind = Any; _ } } as v)
    , Var ({ contents = Unbound { kind = Any; _ } } as w) )
    when alike -> join_alike v w
  | Var ({ contents = Unbound { level; kind; width; _ } } as v), t
  | t, Var ({ contents = Unbound { level; kind; width; _ } } as v) ->
    let link () =
      let others = still_alike v in
      occurs_and_adjust v level t;
      let t = if alike then reordered level t else t in
      v := Link t;
      settle_alike ?at others t
    in
    (match t with
     | Var ({ contents = Unbound u } as w) ->
       (match meet kind u.kind with
        | Narrowed kind ->
          let shared =
            match width, u.width with
            | Some a, Some b ->
              S.merge a b;
              Some b
            | (Some _ as only), None | None, only -> only
          in
          w := Unbound { u with kind; width = shared };
          link ()
        | Only_date ->
          link ();
          unify_base ?at t Date)
     | t when admits kind t ->
       (match width, t with
        | Some width, Int -> S.set_width width Exact
        | Some width, Float -> S.set_width width Binary64
        | _ -> ());
       link ()
     | _ -> raise Mismatch)
  | Int, Int
  | Float, Float
  | Bool, Bool
  | String, String
  | Path, Path
  | Date, Date
  | Time, Time
  | Regex, Regex
  | Duration, Duration
  | Period, Period -> ()
  | Newtype m, Newtype n when m.name = n.name -> ()
  | Enum m, Enum n when same_enum m n -> ()
  | Nested x, Nested y -> unify x y
  | Tuple xs, Tuple ys when List.length xs = List.length ys -> List.iter2 unify xs ys
  | Variant (m, xs), Variant (n, ys) when m = n && List.length xs = List.length ys ->
    List.iter2 unify xs ys
  | Arrow (xs, x), Arrow (ys, y) when List.length xs = List.length ys ->
    List.iter2 unify xs ys;
    unify x y
  | Record r, Record s | Table r, Table s -> unify_rows ?at ~alike r s
  | _ -> raise Mismatch

and settle_alike ?at others t =
  match repr t with
  | Var ({ contents = Unbound { kind = Any; _ } } as w) -> List.iter (join_alike w) others
  | Var w -> List.iter (fun v -> unify_base ?at (Var v) t) (others @ still_alike w)
  | _ -> List.iter (fun v -> unify_base ?at ~alike:true (Var v) t) others

and unify_rows ?at ~alike r s =
  let unify = unify ?at ~alike
  and unify_base = unify_base ?at ~alike in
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

let unify_alike ?at a b = unify_base ?at ~alike:true a b
let unify ?at a b = unify ?at a b
let unify_base ?at a b = unify_base ?at a b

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
    ~shapes:(fun i -> if S.above level i then found := true)
    ~widths:(fun i -> if S.above level i then found := true)
    ~presences:(fun i -> if S.above level i then found := true)
    ~orders:(fun _ i -> if S.above level i then found := true);
  !found
;;

let generalize_over level t others =
  let quantified = ref []
  and indices = ref []
  and seen = Hashtbl.create 64 in
  List.iter
    (iter_all
       ~types:(fun v ->
         match !v with
         | Unbound u when u.level > level && not (Hashtbl.mem seen u.stamp) ->
           Hashtbl.add seen u.stamp ();
           quantified := v :: !quantified
         | _ -> ())
       ~shapes:(fun i -> indices := i :: !indices)
       ~widths:(fun i -> indices := i :: !indices)
       ~presences:(fun i -> indices := i :: !indices)
       ~orders:(fun base i -> if may_list_levels base then indices := i :: !indices))
    (t :: others);
  List.iter
    (fun v ->
       List.iter
         (fun w ->
            match !w with
            | Unbound { stamp; _ } when not (Hashtbl.mem seen stamp) -> w := Link (Var v)
            | Unbound _ | Link _ -> ())
         (still_alike v))
    !quantified;
  { quantified = List.rev !quantified
  ; indices = S.reachable level (List.rev !indices)
  ; body = t
  }
;;

let generalize level t = generalize_over level t []

let simplify_presences level ~kept =
  S.simplify_presences level ~kept:(List.concat_map (fun t -> snd (indices t)) kept)
;;

let instantiation level { quantified; indices; _ } =
  match S.copy level indices, quantified with
  | None, [] -> Fun.id
  | index, _ ->
    let index = Option.value index ~default:Fun.id in
    let type_vars = Hashtbl.create (List.length quantified) in
    List.iter
      (fun v ->
         match !v with
         | Unbound { kind; width; stamp; _ } ->
           Hashtbl.replace
             type_vars
             stamp
             (variable ?width:(Option.map index width) kind level)
         | Link _ -> ())
      quantified;
    let copied v =
      match !v with
      | Unbound { stamp; _ } ->
        (match Hashtbl.find_opt type_vars stamp with
         | Some (Var w) -> Some w
         | _ -> None)
      | Link _ -> None
    in
    List.iter
      (fun v ->
         Option.iter
           (fun w -> List.iter (join_alike w) (List.filter_map copied (still_alike v)))
           (copied v))
      quantified;
    let rec copy t =
      { base = copy_base t.base
      ; shape = index t.shape
      ; presence = index t.presence
      ; order = (if may_list_levels t.base then index t.order else S.fresh_order level)
      }
    and copy_base b =
      match repr b with
      | Var { contents = Unbound { stamp; _ } } ->
        Option.value (Hashtbl.find_opt type_vars stamp) ~default:b
      | Var { contents = Link _ } -> b
      | Nested t -> Nested (copy t)
      | Tuple ts -> Tuple (List.map copy ts)
      | Variant (n, ts) -> Variant (n, List.map copy ts)
      | Record row -> Record (copy_row row)
      | Table row -> Table (copy_row row)
      | Arrow (args, result) -> Arrow (List.map copy args, copy result)
      | ( Int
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
        | Newtype _ ) as b -> b
    and copy_row { fields; rest } =
      { fields = List.map (fun (n, t) -> n, copy t) fields
      ; rest = Option.map copy_base rest
      }
    in
    copy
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
