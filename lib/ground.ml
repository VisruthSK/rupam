module T = Types

type shape =
  | Scalar
  | Vector
  | Column of Rows.t

type t =
  { base : base
  ; shape : shape option
  ; optional : bool option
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
  | Enum of T.enumeration
  | Newtype of newtype
  | Arrow of t list * t
  | Nested of t
  | Parameter of
      { stamp : int
      ; kind : T.kind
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

let solver_shape : shape -> T.shape = function
  | Scalar -> Scalar
  | Vector -> Vector
  | Column _ -> Column
;;

let of_solved ?(parameter = fun _ _ -> ()) ?(rows = Rows.none) =
  let placed : T.shape -> shape = function
    | Scalar -> Scalar
    | Vector -> Vector
    | Column -> Column rows
  in
  let rec whole (t : T.t) =
    { base =
        (match T.repr t.base, T.enum_order t with
         | Enum enumeration, Some order -> Enum (T.listed order enumeration)
         | _ -> base t.base)
    ; shape = Option.map placed (T.shape_now t.shape)
    ; optional = T.presence_now t.presence
    }
  and base b =
    match T.repr b with
    | Int -> Int
    | Float -> Float
    | Bool -> Bool
    | String -> String
    | Path -> Path
    | Date -> Date
    | Time -> Time
    | Regex -> Regex
    | Duration -> Duration
    | Period -> Period
    | Tuple ts -> Tuple (List.map whole ts)
    | Record r -> Record (row r)
    | Table r -> Table (row r)
    | Variant (name, ts) -> Variant (name, List.map whole ts)
    | Enum enumeration -> Enum enumeration
    | Newtype { name; holds; comparable; within } ->
      Newtype { name; holds = base holds; comparable; within }
    | Arrow (parameters, result) -> Arrow (List.map whole parameters, whole result)
    | Nested t -> Nested (whole t)
    | Var { contents = Unbound { stamp; kind; _ } } as variable ->
      parameter stamp variable;
      Parameter { stamp; kind }
    | Var { contents = Link b } -> base b
  and row r =
    let r = T.resolve_row r in
    { fields = List.map (fun (name, t) -> name, whole t) r.fields
    ; rest = Option.map base r.rest
    }
  in
  whole
;;

let to_solver ~parameter =
  let rec whole t : T.t =
    { base = base t.base
    ; shape =
        Option.fold t.shape ~none:(T.fresh_shape max_int) ~some:(fun shape ->
          T.known_shape (solver_shape shape))
    ; presence =
        Option.fold t.optional ~none:(T.fresh_presence max_int) ~some:T.known_presence
    ; order =
        (match t.base with
         | Enum enumeration -> T.known_order (T.declared_order enumeration)
         | _ -> T.fresh_order max_int)
    }
  and base : base -> T.base = function
    | Int -> Int
    | Float -> Float
    | Bool -> Bool
    | String -> String
    | Path -> Path
    | Date -> Date
    | Time -> Time
    | Regex -> Regex
    | Duration -> Duration
    | Period -> Period
    | Tuple ts -> Tuple (List.map whole ts)
    | Record r -> Record (row r)
    | Table r -> Table (row r)
    | Variant (name, ts) -> Variant (name, List.map whole ts)
    | Enum enumeration -> Enum enumeration
    | Newtype { name; holds; comparable; within } ->
      Newtype { name; holds = base holds; comparable; within }
    | Arrow (parameters, result) -> Arrow (List.map whole parameters, whole result)
    | Nested t -> Nested (whole t)
    | Parameter { stamp; kind } -> parameter stamp kind
  and row r : T.row =
    { fields = List.map (fun (name, t) -> name, whole t) r.fields
    ; rest = Option.map base r.rest
    }
  in
  whole
;;

let solver () =
  let parameters = Hashtbl.create 4 in
  to_solver ~parameter:(fun stamp kind ->
    match Hashtbl.find_opt parameters stamp with
    | Some base -> base
    | None ->
      let base = T.fresh_base ~kind max_int in
      Hashtbl.add parameters stamp base;
      base)
;;

let closed fields = { fields; rest = None }
let single base = { base; shape = Some Scalar; optional = Some false }
let is_optional t = t.optional = Some true
let never_optional t = t.optional = Some false
let is_vector t = t.shape = Some Vector
let required t = { t with optional = Some false }

let present t =
  match t with
  | { shape = Some Scalar; optional = Some true; base = Nested inner } -> inner
  | _ -> required t
;;

let optional t =
  if is_vector t
  then { base = Nested t; shape = Some Scalar; optional = Some true }
  else { t with optional = Some true }
;;

let vector t =
  match t.shape with
  | Some (Vector | Column _) ->
    { base = Nested t; shape = Some Vector; optional = Some false }
  | _ -> { t with shape = Some Vector }
;;

let column rows t = { t with shape = Some (Column rows) }

let rows t =
  match t.shape with
  | Some (Column rows) -> Some rows
  | Some (Scalar | Vector) | None -> None
;;

let beside like t = column (Option.value (rows like) ~default:Rows.none) t
let vector_element t = if is_vector t then Some { t with shape = Some Scalar } else None

let option_value t =
  if t.shape = Some Scalar && is_optional t then Some (present t) else None
;;

let element t = if is_vector t then t else { t with shape = Some Scalar }
let position t = { t with shape = Some Scalar }

let numeric = function
  | Int | Float -> true
  | _ -> false
;;

let display t = T.display (solver () t)
let display_base base = T.display_base (solver () (single base)).base
let sexp_of_t t = Sexplib0.Sexp.Atom (display t)
let sexp_of_base base = Sexplib0.Sexp.Atom (display_base base)

let scalar t =
  match t.base with
  | Newtype { holds; _ } -> holds
  | Enum _ -> String
  | base -> base
;;

let anything =
  { base = Parameter { stamp = 0; kind = Any }; shape = None; optional = None }
;;

type scale =
  { names : string list
  ; ordered : bool
  }

let rec payload t =
  match t.base with
  | Nested inner when t.shape = Some Scalar -> payload inner
  | base -> base

and scale t =
  match payload t with
  | Enum { levels; ordered; _ } -> Some { names = List.map fst levels; ordered }
  | _ -> None

and levels t = Option.map (fun scale -> scale.names) (scale t)

and agree a b =
  match payload a, payload b with
  | Parameter _, _ | _, Parameter _ -> true
  | Tuple xs, Tuple ys -> agree_all xs ys
  | Variant (a, xs), Variant (b, ys) -> a = b && agree_all xs ys
  | Newtype a, Newtype b -> a.name = b.name
  | Enum a, Enum b -> T.same_enum a b
  | Arrow (xs, x), Arrow (ys, y) -> agree_all xs ys && agree x y
  | Nested x, Nested y -> agree x y
  | Record x, Record y | Table x, Table y ->
    x.rest <> None
    || y.rest <> None
    ||
    let by_name fields = List.sort (fun (a, _) (b, _) -> String.compare a b) fields in
    let xs = by_name x.fields
    and ys = by_name y.fields in
    List.map fst xs = List.map fst ys && agree_all (List.map snd xs) (List.map snd ys)
  | x, y -> x = y

and agree_all xs ys = List.length xs = List.length ys && List.for_all2 agree xs ys

let fits (parameters, result) arguments found =
  let bound = Hashtbl.create 4 in
  let rec fit (expected : t) (actual : t) =
    match vector_element expected, vector_element actual, expected, actual with
    | Some expected, Some actual, _, _
    | ( None
      , None
      , { base = Nested expected; shape = Some Scalar; _ }
      , { base = Nested actual; shape = Some Scalar; _ } ) -> fit expected actual
    | _ ->
      (match payload expected, payload actual with
       | Parameter { stamp; kind }, base ->
         let kept =
           match kind, base with
           | _, Parameter _ -> true
           | Number, base -> numeric base
           | _ -> true
         in
         (match Hashtbl.find_opt bound stamp with
          | Some earlier -> kept && agree earlier actual
          | None ->
            Hashtbl.add bound stamp actual;
            kept)
       | Arrow (xs, x), Arrow (ys, y) ->
         List.length xs = List.length ys && List.for_all2 fit xs ys && fit x y
       | _ -> agree expected actual)
  in
  List.length parameters = List.length arguments
  && List.for_all2 fit parameters arguments
  && fit result found
;;

let holds base t =
  match payload t with
  | Parameter _ -> true
  | found -> found = base
;;
