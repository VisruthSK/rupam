module T = Types

type t =
  { base : base
  ; shape : T.shape option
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
  | Arrow of t list * t
  | Nested of t
  | Parameter of
      { stamp : int
      ; kind : T.kind
      }

and row =
  { fields : (string * t) list
  ; rest : base option
  }

let of_solved ?(parameter = fun _ _ -> ()) =
  let rec whole (t : T.t) =
    { base = base t.base
    ; shape = T.shape_now t.shape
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
    ; shape = Option.fold t.shape ~none:(T.fresh_shape max_int) ~some:T.known_shape
    ; presence =
        Option.fold t.optional ~none:(T.fresh_presence max_int) ~some:T.known_presence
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
  | Some (Vector | Column) ->
    { base = Nested t; shape = Some Vector; optional = Some false }
  | _ -> { t with shape = Some Vector }
;;

let column t = { t with shape = Some Column }
let vector_element t = if is_vector t then Some { t with shape = Some Scalar } else None

let option_value t =
  if t.shape = Some Scalar && is_optional t then Some (present t) else None
;;

let element t = if is_vector t then t else { t with shape = Some Scalar }

let numeric = function
  | Int | Float -> true
  | _ -> false
;;

let display t = T.display (solver () t)
let display_base base = T.display_base (solver () (single base)).base
let sexp_of_t t = Sexplib0.Sexp.Atom (display t)
let sexp_of_base base = Sexplib0.Sexp.Atom (display_base base)
let scalar t = t.base

let anything =
  { base = Parameter { stamp = 0; kind = Any }; shape = None; optional = None }
;;
