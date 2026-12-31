module C = Draft
module T = Types
module Stamps = Map.Make (Int)

type nothing = |
type value = nothing Value.t
type known = value Stamps.t

exception Unknown

let step_limit = 100_000

let literal (typ : T.t) (value : value) : C.constant option =
  match value, T.repr (T.scalar typ) with
  | Int i, Int -> Some (Int i)
  | Int i, Var _ -> Some (Number i)
  | Float f, Float -> Some (Float f)
  | Text s, Path -> Some (Path s)
  | Text s, _ -> Some (Text s)
  | Bool b, _ -> Some (Bool b)
  | Date d, _ -> Some (Date d)
  | Time t, _ -> Some (Time t)
  | Regex r, _ -> Some (Regex r)
  | Picture p, _ -> Some (Picture p)
  | _ -> None
;;

let exact (row : Prelude.row) =
  match row with
  | Exp | Log | Log2 | Log10 | Round_digits -> false
  | Map_each | Retain | Accumulate -> false
  | Parse (Stored_value _, _) -> false
  | _ -> true
;;

let takes_list (row : Prelude.row) =
  match row with
  | Present | Absent | Size | Reverse | Sorted | Deduplicate -> true
  | _ -> false
;;

let is_list : value -> bool = function
  | List _ -> true
  | _ -> false
;;

let level (typ : T.t) name : value option =
  Option.bind (T.enum_order typ) (fun (order : T.order) ->
    Option.map
      (fun position : value -> Level (position, name))
      (List.find_index (String.equal name) order.listing))
;;

let rec matches known (pattern : C.pattern) (v : value) =
  match pattern, v with
  | Wildcard, _ -> Some known
  | Bind id, v -> Some (Stamps.add id.stamp v known)
  | Named (id, p), v -> matches (Stamps.add id.stamp v known) p v
  | Missing, Missing -> Some known
  | Missing, _ | Present _, Missing -> None
  | Present p, v | Unwrapped p, v -> matches known p v
  | Equals c, v ->
    if Value.compare_values (Value.constant c) v = 0 then Some known else None
  | Between _, Missing -> None
  | Between (low, high), v ->
    let within side (c, closed) =
      let d = side * Value.compare_values v (Value.constant c) in
      if closed then d >= 0 else d > 0
    in
    let holds side = Option.fold ~none:true ~some:(within side) in
    if holds 1 low && holds (-1) high then Some known else None
  | Tag (name, ps), Variant (tag, vs) when name = tag -> all known ps vs
  | Level name, Level (_, tag) when name = tag -> Some known
  | Elements ps, Tuple vs -> all known ps vs
  | Fields fields, Record values ->
    Some
      (List.fold_left
         (fun known (name, (id : C.id)) ->
            Stamps.add id.stamp (List.assoc name values) known)
         known
         fields)
  | (Tag _ | Level _ | Elements _ | Fields _), _ -> None
  | Either ps, v -> List.find_map (fun p -> matches known p v) ps

and all known ps vs =
  match ps, vs with
  | [], [] -> Some known
  | p :: ps, v :: vs ->
    Option.bind (matches known p v) (fun known -> all known ps vs)
  | _ -> None
;;

let evaluate known e =
  let steps = ref 0 in
  let spend n =
    if n > step_limit - !steps then raise Unknown;
    steps := !steps + n
  in
  let whole v = Integer.to_int (Value.integer v) in
  let rec eval known (e : C.expr) : value =
    let here = eval known in
    let is_vector = T.shape_now e.typ.shape = Some Vector in
    spend 1;
    match e.node with
    | Constant (Number i) when T.repr (T.scalar e.typ) = Float ->
      Float (Integer.to_float i)
    | Constant c -> Value.constant c
    | Absent -> Missing
    | Variable id ->
      (match Stamps.find_opt id.stamp known with
       | Some v -> v
       | None -> raise Unknown)
    | Nominal x -> here x
    | Use { instance = Some x; _ } -> here x
    | Let (id, v, body) -> eval (Stamps.add id.stamp (here v) known) body
    | Tuple xs -> Tuple (List.map here xs)
    | List xs -> List (List.map here xs)
    | Record fields -> Record (List.map (fun (name, x) -> name, here x) fields)
    | Field (x, name) ->
      (match here x with
       | Record fields ->
         (match List.assoc_opt name fields with
          | Some v -> v
          | None -> raise Unknown)
       | _ -> raise Unknown)
    | Construct (name, xs) ->
      (match level e.typ name, xs with
       | Some v, [] -> v
       | _ -> Variant (name, List.map here xs))
    | Element (x, i) ->
      (match here x with
       | List items ->
         let i = Option.fold i ~none:(List.length items) ~some:(fun i -> index (here i)) in
         if i < 1 then raise Unknown;
         (match List.nth_opt items (i - 1) with
          | Some v -> v
          | None -> raise Unknown)
       | _ -> raise Unknown)
    | Slice (x, low, high) ->
      (match here x with
       | List items ->
         let length = List.length items in
         let bound none = Option.fold ~none ~some:(fun i -> index (here i)) in
         let low = bound 1 low
         and high = bound length high in
         if low < 1 || high > length then raise Unknown;
         List (List.filteri (fun k _ -> k + 1 >= low && k + 1 <= high) items)
       | _ -> raise Unknown)
    | Sequence (low, high) ->
      let low = index (here low)
      and high = index (here high) in
      let length = max 0 (high - low + 1) in
      spend length;
      List (List.init length (fun k : value -> Int (Integer.of_int (low + k))))
    | Member (x, set) ->
      (match here x, here set with
       | Missing, _ -> Missing
       | List _, _ when is_vector -> raise Unknown
       | v, List items -> Bool (List.exists (Value.equal_values v) items)
       | _ -> raise Unknown)
    | Match (x, arms) ->
      let v = here x in
      let taken (arm : C.arm) =
        Option.bind (matches known arm.pattern v) (fun known ->
          match arm.guard with
          | None -> Some (known, arm.body)
          | Some guard ->
            (match eval known guard with
             | Bool true -> Some (known, arm.body)
             | Bool false -> None
             | _ -> raise Unknown))
      in
      (match List.find_map taken arms with
       | Some (known, body) -> eval known body
       | None -> raise Unknown)
    | Text pieces ->
      let piece : C.piece -> string option = function
        | Fixed s -> Some s
        | Shown (x, None) ->
          (match here x with
           | Missing -> None
           | List _ -> raise Unknown
           | v -> Some (Value.shown ~other:(fun (v : nothing) -> match v with _ -> .) v))
        | Shown (_, Some _) -> raise Unknown
      in
      let pieces = List.map piece pieces in
      if List.mem None pieces
      then Missing
      else Text (String.concat "" (List.filter_map Fun.id pieces))
    | _ when is_vector ->
      (match e.node with
       | Builtin (((Reverse | Sorted | Deduplicate) as row), [ x ]) ->
         builtin row [ here x ]
       | _ -> raise Unknown)
    | Builtin (Sequence, _) -> raise Unknown
    | Builtin (row, xs) when exact row ->
      let xs = List.map here xs in
      if List.exists is_list xs && not (takes_list row) then raise Unknown;
      builtin row xs
    | If (c, yes, no) ->
      (match here c with
       | Bool true -> here yes
       | Bool false -> here no
       | _ -> raise Unknown)
    | Coalesce (x, instead) ->
      (match here x with
       | Missing -> here instead
       | v -> v)
    | Require x ->
      (match here x with
       | Missing -> raise Unknown
       | v -> v)
    | Unary (op, x) ->
      (match op, here x with
       | _, Missing -> Missing
       | Not, Bool b -> Bool (not b)
       | Negate, Int i -> Int (Integer.neg i)
       | Negate, Float f -> Float (-.f)
       | _ -> raise Unknown)
    | Binary (op, a, b) -> binary op (here a) (fun () -> here b)
    | Convert x ->
      (match here x, T.repr (T.scalar e.typ) with
       | Missing, _ -> Missing
       | Int i, Float -> Float (Integer.to_float i)
       | Bool b, Float -> Float (if b then 1. else 0.)
       | Bool b, Int -> Int (if b then Integer.one else Integer.zero)
       | Float f, Int when Float.abs f <= Integer.to_float Integer.max ->
         Int (Integer.of_int (Float.to_int f))
       | Level (_, name), _ ->
         (match level e.typ name with
          | Some v -> v
          | None -> raise Unknown)
       | ((Int _ | Float _) as v), (Int | Float | Var _) -> v
       | _ -> raise Unknown)
    | _ -> raise Unknown
  and index = function
    | (Int _ : value) as i -> whole i
    | _ -> raise Unknown
  and builtin row xs =
    Value.builtin ~call:(fun _ _ -> raise Unknown) row xs
  and binary (op : Syntax.binary) a b =
    match op, a with
    | And, Bool false | Or, Bool true -> a
    | _ ->
      let b = b () in
      (match op, a, b with
       | Power, _, _ -> raise Unknown
       | Mod, (Float _ : value), _ | Mod, _, Float _ -> raise Unknown
       | (Equal | Not_equal), _, _ -> Value.binary op a b
       | _ when is_list a || is_list b -> raise Unknown
       | _ -> Value.binary op a b)
  in
  match eval known e with
  | v -> Some v
  | exception (Unknown | Value.Failed _ | Diagnostic.Error _) -> None
;;
