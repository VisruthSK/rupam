open Rupam
open Rupam_native
module C = Program
module T = Ground

type value =
  | Int of Integer.t
  | Float of float
  | Bool of bool
  | Text of string
  | Date of int
  | Time of int
  | Regex of Regex.t
  | Picture of Date_format.t
  | Duration of int
  | Period of int
  | Missing
  | Tuple of value list
  | List of value list
  | Record of (string * value) list
  | Variant of string * value list
  | Level of int * string
  | Wrapped of string * value
  | Closure of C.id list * C.expr * env
  | Primitive of string
  | Frame of frame

and frame =
  { columns : (string * value array) list
  ; rows : int
  }

and env = (int * value) list

type rows =
  { frame : frame
  ; group : int array
  ; row : int
  }

let fail (e : C.expr) code message = Diagnostic.fail ~span:e.span code message

let rec written float = function
  | Int n -> Integer.to_string n
  | Float f -> float f
  | Bool b -> Display.bool b
  | Text s -> Display.quote s
  | Missing -> "None"
  | Date d -> Display.date_literal (Calendar.to_iso d)
  | Time t -> Display.time_literal (Time_of_day.to_iso t)
  | Regex r -> Display.regex_literal (Regex.source r)
  | Picture p -> Date_format.picture p
  | Duration d -> Printf.sprintf "days(%d)" d
  | Period m -> Printf.sprintf "months(%d)" m
  | Tuple vs -> "(" ^ String.concat ", " (List.map (written float) vs) ^ ")"
  | List vs -> "[" ^ String.concat ", " (List.map (written float) vs) ^ "]"
  | Record fs ->
    "{"
    ^ String.concat
        ", "
        (List.map (fun (n, v) -> Identifier.quote n ^ " = " ^ written float v) fs)
    ^ "}"
  | Variant (n, []) | Level (_, n) -> n
  | Variant (n, vs) -> n ^ "(" ^ String.concat ", " (List.map (written float) vs) ^ ")"
  | Wrapped (n, v) -> n ^ "(" ^ written float v ^ ")"
  | Closure _ | Primitive _ -> "<function>"
  | Frame f -> Printf.sprintf "<table of %d rows>" f.rows
;;

let rec wrapped (typ : T.t) v =
  match T.vector_element typ, typ.base, v with
  | _, _, Missing -> Missing
  | Some element, _, List vs -> List (List.map (wrapped element) vs)
  | Some _, _, v -> v
  | None, Nested typ, v -> wrapped typ v
  | None, Newtype { name; _ }, v -> Wrapped (name, v)
  | None, Tuple types, Tuple vs -> Tuple (List.map2 wrapped types vs)
  | None, Record row, Record fields ->
    let field (n, v) =
      n, Option.fold (List.assoc_opt n row.fields) ~none:v ~some:(fun t -> wrapped t v)
    in
    Record (List.map field fields)
  | None, _, v -> v
;;

let rec bare = function
  | Wrapped (_, v) -> v
  | Tuple vs -> Tuple (List.map bare vs)
  | List vs -> List (List.map bare vs)
  | Record fields -> Record (List.map (fun (n, v) -> n, bare v) fields)
  | v -> v
;;

let rec in_type_order (typ : T.t) v =
  match T.vector_element typ, typ.base, v with
  | Some element, _, List vs -> List (List.map (in_type_order element) vs)
  | None, Nested typ, v -> in_type_order typ v
  | None, Record row, Record fields ->
    Record (List.map (fun (n, t) -> n, in_type_order t (List.assoc n fields)) row.fields)
  | _ -> v
;;

let display typ v = written (Display.digits Display.default_digits) (wrapped typ v)

let rows = function
  | Frame f ->
    Some
      ( List.map fst f.columns
      , List.init f.rows (fun i ->
          List.map (fun (_, column) -> written Display.float column.(i)) f.columns) )
  | _ -> None
;;

let integer = function
  | Int i -> i
  | _ -> invalid_arg "Expected an integer"
;;

let number = function
  | Int i -> Integer.to_float i
  | Float f -> f
  | _ -> invalid_arg "Expected a number"
;;

let text = function
  | Text s -> s
  | _ -> invalid_arg "Expected a string"
;;

let truth = function
  | Bool b -> b
  | _ -> invalid_arg "Expected a Bool"
;;

let checked e f =
  match f () with
  | Float x when not (Float.is_finite x) ->
    fail e Arithmetic_overflow "Arithmetic overflow: a result is not finite"
  | v -> v
  | exception Integer.Overflow ->
    fail e Arithmetic_overflow "Arithmetic overflow: Int out of range"
;;

let compare_values a b =
  match a, b with
  | Int a, Int b -> Integer.compare a b
  | Int a, Float b -> Float.compare (Integer.to_float a) b
  | Float a, Int b -> Float.compare a (Integer.to_float b)
  | a, b -> compare a b
;;

let compare_rows keys i j =
  List.fold_left
    (fun c (value, direction) ->
       if c <> 0
       then c
       else (
         match value i, value j with
         | Missing, Missing -> 0
         | Missing, _ -> 1
         | _, Missing -> -1
         | a, b ->
           if direction = C.Descending then compare_values b a else compare_values a b))
    0
    keys
;;

let rec equal_values a b =
  match a, b with
  | Tuple a, Tuple b | List a, List b -> List.equal equal_values a b
  | Variant (m, a), Variant (n, b) -> String.equal m n && List.equal equal_values a b
  | Level (_, a), Level (_, b) -> String.equal a b
  | Record a, Record b ->
    List.compare_lengths a b = 0
    && List.for_all
         (fun (name, v) ->
            Option.fold ~none:false ~some:(equal_values v) (List.assoc_opt name b))
         a
  | _ -> compare_values a b = 0
;;

let outside_domain e obligation =
  fail e Refinement_required (Fact.violation_text obligation)
;;

let binary e (op : Syntax.binary) a b =
  match op, a, b with
  | And, Bool false, _ | And, _, Bool false -> Bool false
  | Or, Bool true, _ | Or, _, Bool true -> Bool true
  | _, Missing, _ | _, _, Missing -> Missing
  | And, Bool a, Bool b -> Bool (a && b)
  | Or, Bool a, Bool b -> Bool (a || b)
  | (And | Or), _, _ -> invalid_arg "Expected Bool operands"
  | Equal, a, b -> Bool (equal_values a b)
  | Not_equal, a, b -> Bool (not (equal_values a b))
  | Approx, a, b ->
    let a = number a
    and b = number b in
    Bool
      (Float.abs (a -. b)
       <= Float.sqrt Float.epsilon *. Float.max (Float.abs a) (Float.abs b))
  | Less, a, b -> Bool (compare_values a b < 0)
  | Greater, a, b -> Bool (compare_values a b > 0)
  | Less_equal, a, b -> Bool (compare_values a b <= 0)
  | Greater_equal, a, b -> Bool (compare_values a b >= 0)
  | Add, Date d, Duration n | Add, Duration n, Date d -> Date (Calendar.checked (d + n))
  | Sub, Date d, Duration n -> Date (Calendar.checked (d - n))
  | Add, Date d, Period m -> Date (Calendar.add_months d m)
  | Sub, Date d, Period m -> Date (Calendar.add_months d (-m))
  | Sub, Date a, Date b -> Int (Integer.of_int (a - b))
  | Add, Duration a, Duration b -> Duration (a + b)
  | Sub, Duration a, Duration b -> Duration (a - b)
  | Add, Period a, Period b -> Period (a + b)
  | Sub, Period a, Period b -> Period (a - b)
  | Add, Int a, Int b -> checked e (fun () -> Int (Integer.add a b))
  | Sub, Int a, Int b -> checked e (fun () -> Int (Integer.sub a b))
  | Mul, Int a, Int b -> checked e (fun () -> Int (Integer.mul a b))
  | (Div | Mod), _, b when number b = 0. -> outside_domain e (Fact.Domain (e, Nonzero))
  | Power, a, b
    when (number a < 0. && not (Float.is_integer (number b)))
         || (number a = 0. && number b < 0.) -> outside_domain e (Fact.Power (e, e))
  | Mod, Int a, Int b -> Int (Integer.modulo a b)
  | Add, a, b -> checked e (fun () -> Float (number a +. number b))
  | Sub, a, b -> checked e (fun () -> Float (number a -. number b))
  | Mul, a, b -> checked e (fun () -> Float (number a *. number b))
  | Div, a, b -> checked e (fun () -> Float (number a /. number b))
  | Power, a, b -> checked e (fun () -> Float (Float.pow (number a) (number b)))
  | Mod, a, b ->
    let a = number a
    and b = number b in
    let r = Float.rem a b in
    Float (if r <> 0. && r < 0. <> (b < 0.) then r +. b else r)
;;

let round_even f =
  let r = Float.round f in
  let r =
    if Float.abs (f -. Float.trunc f) = 0.5 && Float.rem r 2. <> 0.
    then r -. Float.copy_sign 1. f
    else r
  in
  Float.copy_sign r f
;;

let missing_last a b =
  match a, b with
  | Missing, Missing -> 0
  | Missing, _ -> 1
  | _, Missing -> -1
  | a, b -> compare_values a b
;;

let sequence e first last step =
  let ints =
    List.for_all
      (function
        | Int _ -> true
        | _ -> false)
      [ first; last; step ]
  in
  let first = number first
  and last = number last
  and step = number step in
  if step = 0.
  then fail e Wrong_arguments "seq needs a nonzero step"
  else (
    let rec go i acc =
      let v = first +. (float_of_int i *. step) in
      if (step > 0. && v <= last) || (step < 0. && v >= last)
      then
        go
          (i + 1)
          ((if ints then Int (Integer.of_int (Float.to_int v)) else Float v) :: acc)
      else List.rev acc
    in
    List (go 0 []))
;;

let uchars text =
  let rec go i acc =
    if i >= String.length text
    then List.rev acc
    else (
      let d = String.get_utf_8_uchar text i in
      go (i + Uchar.utf_decode_length d) (Uchar.utf_decode_uchar d :: acc))
  in
  go 0 []
;;

let of_uchars us =
  let b = Buffer.create 16 in
  List.iter (Buffer.add_utf_8_uchar b) us;
  Buffer.contents b
;;

let map_case mapping text =
  uchars text
  |> List.concat_map (fun u ->
    match mapping u with
    | `Self -> [ u ]
    | `Uchars us -> us)
  |> of_uchars
;;

let final_sigma text =
  let us = Array.of_list (uchars text) in
  let sigma = Uchar.of_int 0x03A3 in
  let cased_beyond step i =
    let rec go i =
      if i < 0 || i >= Array.length us
      then false
      else if Uucp.Case.is_case_ignorable us.(i)
      then go (i + step)
      else Uucp.Case.is_cased us.(i)
    in
    go (i + step)
  in
  Array.to_list us
  |> List.mapi (fun i u ->
    if Uchar.equal u sigma && cased_beyond (-1) i && not (cased_beyond 1 i)
    then [ Uchar.of_int 0x03C2 ]
    else (
      match Uucp.Case.Map.to_lower u with
      | `Self -> [ u ]
      | `Uchars us -> us))
  |> List.concat
  |> of_uchars
;;

let trim_white text =
  let rec drop = function
    | u :: rest when Uucp.White.is_white_space u -> drop rest
    | us -> us
  in
  uchars text |> drop |> List.rev |> drop |> List.rev |> of_uchars
;;

let meanings =
  let whole i = Int (Integer.of_int i) in
  let real f = function
    | [ v ] -> Float (f (number v))
    | _ -> invalid_arg "Expected one number"
  and one f = function
    | [ v ] -> f (text v)
    | _ -> invalid_arg "Expected one text"
  and two f = function
    | [ v; p ] -> Bool (f (text p) (text v))
    | _ -> invalid_arg "Expected two texts"
  and time f = function
    | [ Time t ] -> whole (f t)
    | _ -> invalid_arg "Expected a time"
  in
  [ "sqrt", real sqrt
  ; "exp", real exp
  ; "log", real log
  ; "log2", real Float.log2
  ; "log10", real log10
  ; "str_length", one (fun s -> whole (Display.width s))
  ; "str_to_lower", one (fun s -> Text (final_sigma s))
  ; "str_to_upper", one (fun s -> Text (map_case Uucp.Case.Map.to_upper s))
  ; "str_trim", one (fun s -> Text (trim_white s))
  ; "str_starts", two (fun prefix s -> String.starts_with ~prefix s)
  ; "str_ends", two (fun suffix s -> String.ends_with ~suffix s)
  ; "hour", time Time_of_day.hour
  ; "minute", time Time_of_day.minute
  ; "second", time Time_of_day.second
  ]
;;

let defines f = List.mem_assoc (Function.name f) meanings

let invoke e f args =
  if List.mem Missing args
  then Missing
  else (
    let inside : Fact.domain -> bool =
      let v () = number (List.hd args) in
      function
      | Nonzero -> v () <> 0.
      | Nonnegative -> v () >= 0.
      | Positive -> v () > 0.
    in
    match Function.domain f with
    | Some domain when not (inside domain) -> outside_domain e (Fact.Domain (e, domain))
    | _ -> checked e (fun () -> (List.assoc (Function.name f) meanings) args))
;;

let builtin e call (row : Prelude.row) args =
  match row, args with
  | Present, [ v ] -> Bool (v <> Missing)
  | Absent, [ v ] -> Bool (v = Missing)
  | Sorted, [ List xs ] -> List (List.stable_sort missing_last xs)
  | Map_each, [ List xs; f ] -> List (List.map (fun x -> call f [ x ]) xs)
  | Retain, [ List xs; f ] -> List (List.filter (fun x -> call f [ x ] = Bool true) xs)
  | Accumulate, [ List xs; init; f ] ->
    List.fold_left (fun acc x -> call f [ acc; x ]) init xs
  | _, args when List.mem Missing args -> Missing
  | Floor, [ v ] -> Float (floor (number v))
  | Round_digits, [ v; d ] ->
    let scale = 10. ** number d in
    Float (round_even (number v *. scale) /. scale)
  | Pmin, [ a; b ] -> if compare_values a b <= 0 then a else b
  | Pmax, [ a; b ] -> if compare_values a b >= 0 then a else b
  | Detect, [ v; Regex pattern ] -> Bool (Regex.search pattern (text v))
  | Sequence, [ first; last; step ] -> sequence e first last step
  | Floor_year, [ Date d ] ->
    let y, _, _ = Calendar.ymd d in
    Date (Option.get (Calendar.of_ymd (y, 1, 1)))
  | Floor_month, [ Date d ] ->
    let y, m, _ = Calendar.ymd d in
    Date (Option.get (Calendar.of_ymd (y, m, 1)))
  | Floor_week, [ Date d ] -> Date (d - Calendar.weekday d + 1)
  | Days, [ n ] -> Duration (Integer.to_int (integer n))
  | Months, [ n ] -> Period (Integer.to_int (integer n))
  | Parse ((Stored_value mapping as expected), invalid), [ value ] ->
    let same (_, (stored : C.constant)) =
      match value, stored with
      | Int a, (Int b | Number b) -> a = b
      | Float a, Float b -> a = b
      | Float a, (Int b | Number b) -> a = Integer.to_float b
      | Text a, Text b -> a = b
      | Bool a, Bool b -> a = b
      | Date a, Date b -> a = b
      | Time a, Time b -> a = b
      | _ -> false
    in
    let position tag =
      Option.get (List.find_index (String.equal tag) (Option.get (Ground.levels e.typ)))
    in
    (match List.find_opt same (Host.stored e.span mapping), invalid with
     | Some (tag, _), _ -> Level (position tag, tag)
     | None, Is_missing -> Missing
     | None, Fails -> fail e Parse_failure ("Text is not " ^ Prelude.expected expected))
  | Parse (parsed, invalid), s :: format ->
    let text = text s in
    let value =
      match parsed, format with
      | Date_text, [ Picture picture ] ->
        Option.map (fun d -> Date (Calendar.checked d)) (Date_format.read picture text)
      | Primitive_text Int, [] ->
        Option.map (fun i -> Int i) (Primitive_text.integer text)
      | Primitive_text Float, [] ->
        Option.map (fun f -> Float f) (Primitive_text.decimal text)
      | Primitive_text Bool, [] ->
        Option.map (fun b -> Bool b) (Primitive_text.truth text)
      | _ -> invalid_arg "Wrong arguments to a parser"
    in
    (match value, invalid with
     | Some value, _ -> value
     | None, Is_missing -> Missing
     | None, Fails -> fail e Parse_failure ("Text is not " ^ Prelude.expected parsed))
  | _ -> invalid_arg "Wrong arguments to a builtin"
;;

let mean xs =
  let per_value total = total /. float_of_int (List.length xs) in
  let middle = per_value (List.fold_left ( +. ) 0. xs) in
  middle +. per_value (List.fold_left (fun total x -> total +. (x -. middle)) 0. xs)
;;

let aggregate e (reduction : Prelude.reduction) policy values =
  if policy = C.Fail && Array.mem Missing values
  then fail e Missing_under_error "A reduction met a missing value and missing = error"
  else if
    policy = C.Keep && (not (Prelude.reads_missing reduction)) && Array.mem Missing values
  then Missing
  else (
    let xs = List.filter (( <> ) Missing) (Array.to_list values) in
    match reduction, xs with
    | Count, _ -> Int (Integer.of_int (Array.length values))
    | (First | Last), _ ->
      let kept = if policy = C.Keep then Array.to_list values else xs in
      (match if reduction = First then kept else List.rev kept with
       | v :: _ -> v
       | [] -> Missing)
    | Distinct, _ ->
      let kept = if policy = C.Keep then Array.to_list values else xs in
      Int (Integer.of_int (List.length (List.sort_uniq compare kept)))
    | Fold ((Either | Both) as f), _ ->
      let decisive = Bool (f = Either) in
      if List.mem decisive xs
      then decisive
      else if policy = C.Keep && Array.mem Missing values
      then Missing
      else Bool (f = Both)
    | _, [] -> Missing
    | Fold Add, Int _ :: _ ->
      checked e (fun () -> Int (Integer.sum (List.map integer xs)))
    | Fold f, x :: rest ->
      let combine a b =
        match f with
        | Add -> Float (number a +. number b)
        | Multiply -> Float (number a *. number b)
        | Least -> if compare_values a b <= 0 then a else b
        | Greatest -> if compare_values a b >= 0 then a else b
        | Either | Both -> invalid_arg "Reference.aggregate: any and all are above"
      in
      checked e (fun () -> List.fold_left combine x rest)
    | Defined _, _ -> invalid_arg "Reference.aggregate: defined in Rupam")
;;

let rec matches env (p : C.pattern) v =
  match p, v with
  | Wildcard, _ -> Some env
  | Bind id, v -> Some ((id.stamp, v) :: env)
  | Named (id, p), v -> matches ((id.stamp, v) :: env) p v
  | Missing, Missing -> Some env
  | Missing, _ -> None
  | Present _, Missing -> None
  | Present p, v -> matches env p v
  | Equals c, v -> if compare_values (constant c) v = 0 then Some env else None
  | Between (low, high), v when v <> Missing ->
    let within side (c, closed) =
      let d = side * compare_values v (constant c) in
      if closed then d >= 0 else d > 0
    in
    let above = Option.fold ~none:true ~some:(within 1) low in
    let below = Option.fold ~none:true ~some:(within (-1)) high in
    if above && below then Some env else None
  | Between _, _ -> None
  | Unwrapped p, v -> matches env p v
  | Tag (n, ps), Variant (m, vs) when n = m -> all env ps (List.map bare vs)
  | Tag _, _ -> None
  | Level tag, Level (_, name) when tag = name -> Some env
  | Level _, _ -> None
  | Elements ps, Tuple vs -> all env ps vs
  | Elements _, _ -> None
  | Fields fs, Record values ->
    Some (List.map (fun (n, id) -> id.C.stamp, List.assoc n values) fs @ env)
  | Fields _, _ -> None
  | Either ps, v -> List.find_map (fun p -> matches env p v) ps

and all env ps vs =
  match ps, vs with
  | [], [] -> Some env
  | p :: ps, v :: vs -> Option.bind (matches env p v) (fun env -> all env ps vs)
  | _ -> None

and constant : C.constant -> value = function
  | Int i -> Int i
  | Float f -> Float f
  | Number i -> Int i
  | Text s | Path s -> Text s
  | Bool b -> Bool b
  | Date d -> Date d
  | Time t -> Time t
  | Regex r -> Regex r
  | Picture p -> Picture p
;;

type _ Effect.t += Validated : Validation.t -> unit Effect.t

(* What a transform gives at a row holding [mine], having read [read]. *)
let absent_under e decision ~mine ~read result =
  match C.decided decision with
  | C.Fail when List.mem Missing read ->
    fail e Missing_under_error "A reduction met a missing value and missing = error"
  | Keep when List.mem Missing read -> Missing
  | Fail | Keep | Skip -> if mine = Missing then Missing else result ()
;;

let definition =
  let kept = Hashtbl.create 4 in
  fun ((r, policy) as key) ->
    match Hashtbl.find_opt kept key with
    | Some d -> d
    | None ->
      let d = Option.get (Elaborate.definition (Prelude.reduction_name r) policy) in
      Hashtbl.add kept key d;
      d
;;

let selects (selection : C.selection) v =
  match selection with
  | Holds -> truth v
  | Fails -> not (truth v)
  | Is_missing -> v = Missing
  | Is_present -> v <> Missing
  | Not_false -> v <> Bool false
  | Not_true -> v <> Bool true
;;

let decided eval e =
  match C.operands e with
  | (Same_rows, decider) :: sides ->
    let v = eval decider in
    let active (demand, side) =
      match (demand : _ C.demand) with
      | Selected decisions when List.for_all (fun (_, s) -> selects s v) decisions ->
        Some side
      | _ -> None
    in
    v, List.find_map active sides
  | _ -> invalid_arg "Nothing decides this expression"
;;

let rec eval env ?rows (e : C.expr) =
  let here = eval env ?rows in
  match e.node with
  | Constant c ->
    (match c, T.scalar e.typ with
     | Number i, Float -> Float (Integer.to_float i)
     | c, _ -> constant c)
  | Absent -> Missing
  | Variable { stamp = 0; name } -> Primitive name
  | Variable id ->
    (match List.assoc_opt id.stamp env with
     | Some v -> v
     | None -> fail e Unknown_name ("Unbound " ^ id.name))
  | Column n ->
    (match rows with
     | Some { frame; row; _ } -> (List.assoc n frame.columns).(row)
     | None -> invalid_arg "A column outside a table")
  | Count ->
    (match rows with
     | Some { group; _ } -> Int (Integer.of_int (Array.length group))
     | None -> invalid_arg "n() outside a table")
  | Window ((Ranking { input; _ } | Running { input; _ }), []) when C.shape e = Scalar ->
    let xs =
      match here input with
      | List xs -> Array.of_list xs
      | _ -> invalid_arg "A vector transform needs a vector"
    in
    let frame = { columns = [ "x", xs ]; rows = Array.length xs } in
    let group = Array.init frame.rows Fun.id in
    let column = C.remake ~typ:(T.beside e.typ input.typ) input (Column "x") in
    let window = C.map (fun _ -> column) (C.retype (T.beside e.typ e.typ) e) in
    List (List.init frame.rows (fun row -> eval env ~rows:{ frame; group; row } window))
  | Window (Shift { positions; input; default }, []) when C.shape e = Scalar ->
    let xs =
      match here input with
      | List xs -> Array.of_list xs
      | _ -> invalid_arg "A vector transform needs a vector"
    in
    let length = Array.length xs in
    List
      (List.init length (fun place ->
         let source = place - positions in
         if source >= 0 && source < length
         then xs.(source)
         else Option.fold ~none:Missing ~some:here default))
  | Window (window, order) ->
    (match rows with
     | None -> invalid_arg "A window outside a table"
     | Some ({ group; row; _ } as at) ->
       let value x row = eval env ~rows:{ at with row } x in
       let keys = List.map (fun (x, d) -> value x, d) order in
       let sorted = Array.copy group in
       Array.stable_sort (compare_rows keys) sorted;
       let place = Option.get (Array.find_index (( = ) row) sorted) in
       (match window with
        | Position -> Int (Integer.of_int (place + 1))
        | Rank ->
          let first =
            Option.get (Array.find_index (fun i -> compare_rows keys i row = 0) sorted)
          in
          Int (Integer.of_int (first + 1))
        | Ranking { ties; input; decision } ->
          let mine = value input row in
          let xs = Array.to_list (Array.map (value input) group) in
          let present = List.filter (( <> ) Missing) xs in
          absent_under e decision ~mine ~read:xs (fun () ->
            let count f = List.length (List.filter f present) in
            let below = count (fun x -> compare_values x mine < 0)
            and same = count (fun x -> compare_values x mine = 0) in
            match ties with
            | Average_ties -> Float (float_of_int ((2 * below) + same + 1) /. 2.)
            | Min_ties -> Int (Integer.of_int (below + 1))
            | Max_ties -> Int (Integer.of_int (below + same))
            | Dense_ties ->
              let smaller = List.filter (fun x -> compare_values x mine < 0) present in
              Int
                (Integer.of_int (List.length (List.sort_uniq compare_values smaller) + 1)))
        | Running { average; input; decision } ->
          let mine = value input row in
          let xs = List.map (value input) (Array.to_list sorted) in
          (match C.decided decision with
           | Fail when List.mem Missing xs ->
             fail
               e
               Missing_under_error
               "A reduction met a missing value and missing = error"
           | _ -> ());
          let read = List.filteri (fun i _ -> i <= place) xs in
          absent_under e decision ~mine ~read (fun () ->
            let total = aggregate e (Fold Add) Skip (Array.of_list read) in
            let present = List.filter (( <> ) Missing) read in
            if average then Float (mean (List.map number present)) else total)
        | Shift { positions; input; default } ->
          let source = place - positions in
          if source >= 0 && source < Array.length sorted
          then value input sorted.(source)
          else Option.fold ~none:Missing ~some:here default))
  | Rowwise { values; body } ->
    let xs = Array.of_list (List.map here values) in
    let frame = { columns = [ C.row_value, xs ]; rows = Array.length xs } in
    eval env ~rows:{ frame; group = Array.init frame.rows Fun.id; row = 0 } body
  | Reduce ((Defined _ as r), decision, x) ->
    let values =
      match rows with
      | Some at when Ground.vector_element x.typ = None ->
        List (Array.to_list (each_row env at x))
      | Some _ | None -> here x
    in
    let id, body = definition (r, C.decided decision) in
    eval
      [ id.stamp, values ]
      (C.rewrite (fun (inner : C.expr) -> C.respan e.span inner) body)
  | Reduce (r, decision, x) ->
    let policy = C.decided decision in
    (match rows with
     | Some at when Ground.vector_element x.typ = None ->
       aggregate e r policy (each_row env at x)
     | Some _ | None ->
       (match here x with
        | List xs -> aggregate e r policy (Array.of_list xs)
        | _ -> invalid_arg "A reduction outside a table"))
  | Builtin (row, xs) -> builtin e (apply e) row (List.map here xs)
  | Invoke (f, None, xs) -> invoke e f (List.map here xs)
  | Invoke (_, Some { parameters; meaning }, xs) ->
    let given = List.map here xs in
    if List.mem Missing given
    then Missing
    else
      eval
        (List.map2 (fun ((id : C.id), _) v -> id.stamp, v) parameters given)
        (C.rewrite (fun (inner : C.expr) -> C.respan e.span inner) meaning)
  | Unary (op, x) ->
    (match op, here x with
     | _, Missing -> Missing
     | Not, Bool b -> Bool (not b)
     | Negate, Int i -> Int (Integer.neg i)
     | Negate, Float f -> Float (-.f)
     | _ -> invalid_arg "Wrong operand")
  | Binary (((And | Or) as op), _, _) ->
    (match decided here e with
     | v, Some side -> binary e op v (here side)
     | v, None -> v)
  | Binary (op, a, b) -> binary e op (here a) (here b)
  | Convert x ->
    (match here x, T.scalar e.typ with
     | Int i, Float -> Float (Integer.to_float i)
     | Bool b, Float -> Float (if b then 1. else 0.)
     | Bool b, Int -> Int (if b then Integer.one else Integer.zero)
     | Float f, Int ->
       if Float.abs f > Integer.to_float Integer.max
       then fail e Conversion_range "Int() was given a value outside the Int range"
       else Int (Integer.of_int (Float.to_int f))
     | Level (_, tag), _ ->
       let listing = Option.get (Ground.levels e.typ) in
       Level (Option.get (List.find_index (String.equal tag) listing), tag)
     | v, _ -> v)
  | Nominal x -> here x
  | Lift (bound, body) ->
    let values = List.map (fun (id, x) -> id.C.stamp, here x) bound in
    if List.exists (fun (_, v) -> v = Missing) values
    then Missing
    else eval (values @ env) ?rows body
  | Each (bound, body) ->
    let vectors =
      List.map
        (fun ((id : C.id), x) ->
           match here x with
           | List xs -> id.stamp, xs
           | _ -> invalid_arg "Element-wise lifting over a value that is not a vector")
        bound
    in
    (match List.sort_uniq compare (List.map (fun (_, xs) -> List.length xs) vectors) with
     | [] | [ _ ] -> ()
     | _ ->
       fail e Length_mismatch "Vectors of different lengths do not combine; no recycling");
    let length = List.length (snd (List.hd vectors)) in
    List
      (List.init length (fun i ->
         eval
           (List.map (fun (stamp, xs) -> stamp, List.nth xs i) vectors @ env)
           ?rows
           body))
  | If _ | Coalesce _ ->
    (match decided here e with
     | _, Some side -> here side
     | v, None -> v)
  | Require x ->
    (match here x with
     | Missing -> fail e Missing_under_error "A condition is missing and missing = error"
     | v -> v)
  | Match (x, arms) ->
    let v = here x in
    (match
       List.find_map
         (fun (arm : C.arm) ->
            Option.bind (matches env arm.pattern v) (fun inner ->
              match arm.guard with
              | Some g when not (truth (eval inner ?rows g)) -> None
              | _ -> Some (inner, arm.body)))
         arms
     with
     | Some (inner, body) -> eval inner ?rows body
     | None -> fail e Nonexhaustive_match "No match arm applies")
  | Lambda (ids, body) -> Closure (ids, body, env)
  | Apply (f, xs) -> apply e (here f) (List.map here xs)
  | Call { helper; args; _ } ->
    apply e (here (C.remake e (Variable helper))) (List.map here args)
  | Construct (n, []) when Ground.levels e.typ <> None ->
    let levels = Option.get (Ground.levels e.typ) in
    Level (Option.get (List.find_index (String.equal n) levels), n)
  | Construct (n, xs) ->
    Variant (n, List.map (fun (x : C.expr) -> wrapped x.typ (here x)) xs)
  | Let (id, v, body) -> eval ((id.stamp, here v) :: env) ?rows body
  | Tuple xs -> Tuple (List.map here xs)
  | List xs -> List (List.map here xs)
  | Sequence (a, b) ->
    (match here a, here b with
     | Int a, Int b ->
       let a = Integer.to_int a in
       List
         (List.init
            (max 0 (Integer.to_int b - a + 1))
            (fun k -> Int (Integer.of_int (a + k))))
     | _ -> invalid_arg "Expected integers")
  | Element (x, i) ->
    (match here x with
     | List items ->
       let n = List.length items in
       let i = Option.fold ~none:n ~some:(fun i -> Integer.to_int (integer (here i))) i in
       if i < 1 || i > n
       then fail e Wrong_arguments (Printf.sprintf "index %d is outside 1..%d" i n)
       else List.nth items (i - 1)
     | _ -> invalid_arg "Expected a list")
  | Slice (x, a, b) ->
    (match here x with
     | List items ->
       let n = List.length items in
       let a = Option.fold ~none:1 ~some:(fun i -> Integer.to_int (integer (here i))) a in
       let b = Option.fold ~none:n ~some:(fun i -> Integer.to_int (integer (here i))) b in
       if a < 1 || b > n
       then fail e Wrong_arguments (Printf.sprintf "slice %d..=%d is outside 1..%d" a b n)
       else List (List.filteri (fun k _ -> k + 1 >= a && k + 1 <= b) items)
     | _ -> invalid_arg "Expected a list")
  | Record fs -> Record (List.map (fun (n, x) -> n, here x) fs)
  | Field (x, n) ->
    (match here x with
     | Record fs -> List.assoc n fs
     | Missing -> Missing
     | _ -> invalid_arg "Expected a record")
  | Member (x, set) ->
    (match here x, here set with
     | Missing, _ -> Missing
     | v, List items -> Bool (List.exists (equal_values v) items)
     | _ -> invalid_arg "Expected a list")
  | Foreign (_, "sqrt", [ x ]) -> invoke e (Function.named "sqrt") [ here x ]
  | Foreign (m, f, _) ->
    fail e Dialect_capability (m ^ "." ^ f ^ " has no reference semantics")
  | Text pieces ->
    let parts =
      List.map
        (function
          | C.Fixed s -> Some s
          | Shown (x, Some (Date_picture picture)) ->
            (match here x with
             | Missing -> None
             | Date d -> Some (Date_format.render picture d)
             | _ -> fail x Unsupported_feature "A date spec needs a date")
          | Shown (x, Some (Number_format _)) ->
            fail x Unsupported_feature "Format specs are not in the reference evaluator"
          | Shown (x, None) ->
            (match here x with
             | Missing -> None
             | Text s -> Some s
             | Date d -> Some (Calendar.to_iso d)
             | Regex r -> Some (Regex.source r)
             | Time t -> Some (Time_of_day.to_iso t)
             | v -> Some (written Display.float v)))
        pieces
    in
    if List.mem None parts
    then Missing
    else Text (String.concat "" (List.filter_map Fun.id parts))
  | Embedded (Transform (Table t)) -> Frame (table env t)
  | Embedded (Transform (Lookup t)) ->
    let frame = table env t in
    if frame.rows = 0
    then Missing
    else Record (List.map (fun (n, cells) -> n, cells.(0)) frame.columns)
  | Embedded (Transform (Pull t)) ->
    List (Array.to_list (snd (List.hd (table env t).columns)))
  | Absolute_path _ -> invalid_arg "Reference.run resolves absolute() before evaluating"

and each_row env ({ group; _ } as at) x =
  Array.map (fun row -> eval env ~rows:{ at with row } x) group

and apply e f args =
  match f with
  | Closure (ids, body, captured) ->
    eval (List.map2 (fun (id : C.id) v -> id.stamp, v) ids args @ captured) body
  | Primitive name ->
    (match Prelude.find name with
     | Some (Row row) -> builtin e (apply e) row args
     | Some (Library f) -> invoke e f args
     | Some Coalesce ->
       (match args with
        | [ Missing; b ] -> b
        | [ a; _ ] -> a
        | _ -> invalid_arg "coalesce takes two values")
     | _ -> invalid_arg ("Cannot apply " ^ name))
  | _ -> invalid_arg "Expected a function"

and table env (t : C.table) : frame =
  let frame =
    match t.source with
    | Read file | Load { file; _ } -> read file
    | Bound id ->
      (match List.assoc_opt id.stamp env with
       | Some (Frame f) -> f
       | _ -> invalid_arg ("Unbound table " ^ id.name))
    | Join j -> join env j
    | Bind_rows tables -> bind env tables
    | Rows columns ->
      let column (c : C.literal_column) =
        ( c.column
        , Array.of_list (List.map (fun e -> in_type_order c.holds (eval env e)) c.cells) )
      in
      { rows = List.length (List.hd columns).cells; columns = List.map column columns }
  in
  List.fold_left (fun frame (s : C.stage) -> stage env frame s.step) frame (C.stages t)

and bind env tables =
  let frames = List.map (table env) tables in
  let names =
    List.fold_left
      (fun names (t : C.table) ->
         names @ List.filter (fun n -> not (List.mem n names)) (C.names t))
      []
      tables
  in
  let column name =
    let widened =
      List.exists
        (fun (t : C.table) ->
           match List.assoc_opt name t.schema with
           | Some typ -> T.scalar typ = Float
           | None -> false)
        tables
    in
    let promoted = function
      | Int i when widened -> Float (Integer.to_float i)
      | v -> v
    in
    ( name
    , Array.concat
        (List.map
           (fun frame ->
              match List.assoc_opt name frame.columns with
              | Some values -> Array.map promoted values
              | None -> Array.make frame.rows Missing)
           frames) )
  in
  { rows = List.fold_left (fun n frame -> n + frame.rows) 0 frames
  ; columns = List.map column names
  }

and read (file : Ground.t C.file) =
  let reader =
    match file.format with
    | Parquet -> "read_parquet"
    | Csv | Tsv -> "read_csv"
  in
  let texts =
    List.filter_map
      (fun (n, typ) ->
         match T.scalar typ, file.format with
         | String, (Csv | Tsv) -> Some (Data_file.literal n ^ ": 'VARCHAR'")
         | _ -> None)
      file.columns
  in
  let options =
    if texts = [] then "" else ", types = {" ^ String.concat ", " texts ^ "}"
  in
  let names, rows =
    Data_file.query
      ("SELECT * FROM " ^ reader ^ "(" ^ Data_file.literal file.path ^ options ^ ")")
  in
  let parse typ = function
    | None -> Missing
    | Some s ->
      (match T.scalar typ with
       | Int ->
         (match Integer.of_string s with
          | Some i -> Int i
          | None ->
            Diagnostic.fail
              Int_range
              (s ^ " in " ^ file.path ^ " is outside the Int range"))
       | Float ->
         let f = float_of_string s in
         if Float.is_nan f then Missing else Float f
       | Bool -> Bool (String.lowercase_ascii s = "true")
       | Date -> Date (Option.get (Date_format.of_iso s))
       | Time -> Time (Option.get (Time_of_day.of_iso s))
       | _ -> Text s)
  in
  { rows = Array.length rows
  ; columns =
      List.map
        (fun (n, typ) ->
           let i = Option.get (Array.find_index (String.equal n) names) in
           n, Array.map (fun row -> parse typ row.(i)) rows)
        file.columns
  }

and join env (j : C.join) =
  let left = table env j.left
  and right = table env j.right in
  let key frame =
    let columns = List.map (fun n -> List.assoc n frame.columns) j.on in
    Array.init frame.rows (fun row -> List.map (fun column -> column.(row)) columns)
  in
  let lk = key left
  and rk = key right in
  let missing = List.mem Missing in
  let normal =
    List.map (function
      | Float f when f = 0. -> Float 0.
      | v -> v)
  in
  let counts keys =
    let counts = Hashtbl.create (Array.length keys) in
    Array.iter
      (fun v ->
         if not (missing v)
         then (
           let v = normal v in
           Hashtbl.replace
             counts
             v
             (1 + Option.value (Hashtbl.find_opt counts v) ~default:0)))
      keys;
    counts
  in
  let left_counts = counts lk
  and right_counts = counts rk in
  let matched other v = (not (missing v)) && Hashtbl.mem other (normal v) in
  let uncovered keys other = Array.exists (fun v -> not (matched other v)) keys in
  if
    j.covered
    &&
    match j.kind with
    | Left -> uncovered lk right_counts
    | Right -> uncovered rk left_counts
    | Inner | Full | Semi | Anti -> uncovered lk right_counts || uncovered rk left_counts
  then
    Diagnostic.fail
      Join_keys
      ("A join with unmatched = error found rows with no match on "
       ^ String.concat ", " j.on);
  (match j.relationship with
   | None | Some Many_to_many -> ()
   | Some r ->
     let repeated counts other =
       Hashtbl.fold
         (fun v n found -> found || (n > 1 && Hashtbl.mem other v))
         counts
         false
     in
     let once_per_left = r = One_to_one || r = Many_to_one
     and once_per_right = r = One_to_one || r = One_to_many in
     if
       (once_per_left && repeated right_counts left_counts)
       || (once_per_right && repeated left_counts right_counts)
     then
       Diagnostic.fail
         Join_relationship
         ("Rows match more than once on "
          ^ String.concat ", " j.on
          ^ ", which relationship = "
          ^ C.relationship_name r
          ^ " does not allow"));
  let index = Hashtbl.create right.rows in
  for k = right.rows - 1 downto 0 do
    if not (missing rk.(k)) then Hashtbl.add index (normal rk.(k)) k
  done;
  let matches i = if missing lk.(i) then [] else Hashtbl.find_all index (normal lk.(i)) in
  let pairs =
    List.concat_map
      (fun i ->
         match matches i, j.kind with
         | [], (Left | Full | Anti) -> [ Some i, None ]
         | [], (Inner | Right | Semi) -> []
         | _, Anti -> []
         | _, Semi -> [ Some i, None ]
         | ks, _ -> List.map (fun k -> Some i, Some k) ks)
      (List.init left.rows Fun.id)
  in
  let unmatched_right =
    match j.kind with
    | Right | Full ->
      List.filter_map
        (fun k -> if matched left_counts rk.(k) then None else Some (None, Some k))
        (List.init right.rows Fun.id)
    | Left | Inner | Semi | Anti -> []
  in
  let pairs = Array.of_list (pairs @ unmatched_right) in
  let pick frame side n =
    Array.map
      (fun pair ->
         match side pair with
         | Some i -> (List.assoc n frame.columns).(i)
         | None -> Missing)
      pairs
  in
  let columns =
    List.map
      (fun (n, _) ->
         if List.mem n j.on
         then
           ( n
           , Array.map
               (function
                 | Some i, _ -> (List.assoc n left.columns).(i)
                 | None, Some k -> (List.assoc n right.columns).(k)
                 | None, None -> Missing)
               pairs )
         else n, pick left fst n)
      j.left.schema
    @
    match j.kind with
    | Semi | Anti -> []
    | _ ->
      List.filter_map
        (fun (n, _) -> if List.mem n j.on then None else Some (n, pick right snd n))
        j.right.schema
  in
  { rows = Array.length pairs; columns }

and stage env frame (step : C.step) =
  let all = Array.init frame.rows Fun.id in
  let column ?(group = all) x =
    Array.map (fun row -> eval env ~rows:{ frame; group; row } x) group
  in
  let subset indices =
    { rows = Array.length indices
    ; columns =
        List.map (fun (n, vs) -> n, Array.map (Array.get vs) indices) frame.columns
    }
  in
  let groups keys =
    let table = Hashtbl.create 16
    and order = ref [] in
    Array.iter
      (fun i ->
         let key = List.map (fun k -> (List.assoc k frame.columns).(i)) keys in
         match Hashtbl.find_opt table key with
         | Some rows -> Hashtbl.replace table key (i :: rows)
         | None ->
           order := key :: !order;
           Hashtbl.replace table key [ i ])
      all;
    List.rev_map
      (fun key -> key, Array.of_list (List.rev (Hashtbl.find table key)))
      !order
  in
  match step with
  | Filter x ->
    subset
      (Array.of_seq (Seq.filter (fun i -> (column x).(i) = Bool true) (Array.to_seq all)))
  | Mutate { name; value; by } ->
    let out = Array.make frame.rows Missing in
    let groups = if by = [] then [ [], all ] else groups by in
    List.iter
      (fun (_, group) ->
         Array.iteri (fun k i -> out.(i) <- (column ~group value).(k)) group)
      groups;
    let columns =
      if List.mem_assoc name frame.columns
      then List.map (fun (n, vs) -> n, if n = name then out else vs) frame.columns
      else frame.columns @ [ name, out ]
    in
    { frame with columns }
  | Select names ->
    { frame with columns = List.map (fun n -> n, List.assoc n frame.columns) names }
  | Rename changes ->
    { frame with
      columns =
        List.map
          (fun (n, vs) ->
             match List.find_opt (fun (_, old) -> old = n) changes with
             | Some (fresh, _) -> fresh, vs
             | None -> n, vs)
          frame.columns
    }
  | Summarize { by; measures } ->
    let groups = if by = [] then [ [], all ] else groups by in
    let keyed =
      List.mapi
        (fun k n -> n, Array.of_list (List.map (fun (key, _) -> List.nth key k) groups))
        by
    in
    let measured =
      List.map
        (fun (n, x) ->
           ( n
           , Array.of_list
               (List.map
                  (fun (_, group) ->
                     eval
                       env
                       ~rows:
                         { frame
                         ; group
                         ; row = (if Array.length group = 0 then 0 else group.(0))
                         }
                       x)
                  groups) ))
        measures
    in
    { rows = List.length groups; columns = keyed @ measured }
  | Arrange keys ->
    let keys = List.map (fun (x, d) -> Array.get (column x), d) keys in
    let order = Array.copy all in
    Array.stable_sort (compare_rows keys) order;
    subset order
  | Sample { n; seed; by } ->
    let whole x =
      match eval env x with
      | Int i -> Integer.to_int i
      | _ -> invalid_arg "Reference.stage: a sample takes whole numbers"
    in
    let keys = List.map (fun (_, cells) -> Array.get cells, C.Ascending) frame.columns in
    let shuffled = Array.copy all in
    Array.stable_sort (compare_rows keys) shuffled;
    let state = Random.State.make [| whole seed |] in
    for last = frame.rows - 1 downto 1 do
      let chosen = Random.State.int state (last + 1) in
      let row = shuffled.(last) in
      shuffled.(last) <- shuffled.(chosen);
      shuffled.(chosen) <- row
    done;
    let n = whole n in
    let first group =
      let drawn = Array.to_seq shuffled |> Seq.filter (fun row -> Array.mem row group) in
      List.of_seq (Seq.take n drawn)
    in
    let groups = if by = [] then [ all ] else List.map snd (groups by) in
    subset (Array.of_list (List.concat_map first groups))
  | Take n -> subset (Array.sub all 0 (min n frame.rows))
  | Distinct names ->
    let selected =
      { frame with columns = List.map (fun n -> n, List.assoc n frame.columns) names }
    in
    let seen = Hashtbl.create 16 in
    let keep =
      Array.of_seq
        (Seq.filter
           (fun i ->
              let key = List.map (fun (_, vs) -> vs.(i)) selected.columns in
              if Hashtbl.mem seen key
              then false
              else (
                Hashtbl.add seen key ();
                true))
           (Array.to_seq all))
    in
    { rows = Array.length keep
    ; columns =
        List.map (fun (n, vs) -> n, Array.map (Array.get vs) keep) selected.columns
    }
  | Assert_key names ->
    let seen = Hashtbl.create 16 in
    Array.iter
      (fun i ->
         let key = List.map (fun n -> (List.assoc n frame.columns).(i)) names in
         if List.mem Missing key
         then
           Diagnostic.fail
             Not_a_key
             (String.concat ", " names ^ " is not a key: some rows are missing it");
         if Hashtbl.mem seen key
         then
           Diagnostic.fail
             Not_a_key
             (String.concat ", " names ^ " is not a key: some rows repeat it");
         Hashtbl.add seen key ())
      all;
    frame
  | Assert_present names ->
    if
      List.exists
        (fun n -> Array.exists (( = ) Missing) (List.assoc n frame.columns))
        names
    then
      Diagnostic.fail
        Missing_under_error
        (Printf.sprintf
           "Some rows are missing %s and missing = error"
           (String.concat ", " names));
    frame
  | Assert_cutoff { place; count; columns } ->
    let edge i =
      match (List.assoc place frame.columns).(i) with
      | Int p -> List.mem (Integer.to_int p) [ count; count + 1 ]
      | _ -> false
    in
    if
      List.exists
        (fun (_, rows) -> List.length (List.filter edge (Array.to_list rows)) > 1)
        (groups columns)
    then
      Diagnostic.fail
        Unordered_slice
        (Printf.sprintf
           "Rows tie on %s where the slice ends, so which to keep is not decided. Break \
            the tie with order_by =, or keep them all with ties = keep"
           (String.concat ", " columns));
    frame
  | Assert_total names ->
    if List.exists (fun (_, rows) -> Array.length rows > 1) (groups names)
    then
      Diagnostic.fail
        Unordered_slice
        (Printf.sprintf
           "Some rows tie on %s, so their order is not decided. Add columns to the sort \
            until no two rows tie"
           (String.concat ", " names));
    frame
  | Assert_aligned names ->
    let held name i =
      match (List.assoc name frame.columns).(i) with
      | List items -> Some (List.length items)
      | _ -> None
    in
    Array.iter
      (fun i ->
         let sizes = List.map (fun name -> name, held name i) names in
         if List.exists (fun (_, size) -> size <> snd (List.hd sizes)) sizes
         then (
           let show = function
             | name, Some size -> Printf.sprintf "%d in %s" size name
             | name, None -> "a missing vector in " ^ name
           in
           Diagnostic.fail
             Length_mismatch
             (Printf.sprintf
                "unnest takes the items of %s in pairs, but one row holds %s. Make the \
                 vectors the same length, or unnest the columns in separate steps to \
                 combine every item with every other"
                (String.concat ", " names)
                (String.concat " and " (List.map show sizes)))))
      all;
    frame
  | Unnest { columns; keep_empty } ->
    let opened (name, _) =
      let items = function
        | List [] when not keep_empty -> []
        | List (_ :: _ as items) -> items
        | _ -> [ Missing ]
      in
      name, Array.map items (List.assoc name frame.columns)
    in
    let opened = List.map opened columns in
    let sizes = Array.map List.length (snd (List.hd opened)) in
    let spread (name, cells) =
      let rows =
        match List.assoc_opt name opened with
        | Some items -> Array.to_list items
        | None -> List.init frame.rows (fun i -> List.init sizes.(i) (fun _ -> cells.(i)))
      in
      name, Array.of_list (List.concat rows)
    in
    { rows = Array.fold_left ( + ) 0 sizes; columns = List.map spread frame.columns }
  | Pivot_longer { ids; columns; names_to; values_to; promotes } ->
    let ids = List.map (fun n -> n, List.assoc n frame.columns) ids in
    let promoted = function
      | Int i when promotes -> Float (Integer.to_float i)
      | v -> v
    in
    let width = List.length columns in
    let rows = frame.rows * width in
    let at i = i / width
    and which i = List.nth columns (i mod width) in
    { rows
    ; columns =
        List.map (fun (n, vs) -> n, Array.init rows (fun i -> vs.(at i))) ids
        @ [ names_to, Array.init rows (fun i -> Text (which i))
          ; ( values_to
            , Array.init rows (fun i ->
                promoted (List.assoc (which i) frame.columns).(at i)) )
          ]
    }
  | Pivot_wider { ids; names_from; values_from; levels; fill; discovered = _ } ->
    let absent =
      match fill with
      | Some { cell; _ } -> eval env cell
      | None -> Missing
    in
    let groups = groups ids in
    let names = List.assoc names_from frame.columns
    and values = List.assoc values_from frame.columns in
    let named i =
      match names.(i) with
      | Text name | Level (_, name) -> Some name
      | _ -> None
    in
    let cell group level =
      match List.filter (fun i -> named i = Some level) (Array.to_list group) with
      | [] -> absent
      | [ i ] -> values.(i)
      | _ -> Diagnostic.fail Duplicate_pivot_cell "Two rows produce the same pivot cell"
    in
    Array.iter
      (fun i ->
         match named i with
         | Some l when List.mem l levels -> ()
         | _ -> Diagnostic.fail Pivot_shape "A pivot key is not one of the levels")
      all;
    { rows = List.length groups
    ; columns =
        List.mapi
          (fun k n -> n, Array.of_list (List.map (fun (key, _) -> List.nth key k) groups))
          ids
        @ List.map
            (fun l -> l, Array.of_list (List.map (fun (_, g) -> cell g l) groups))
            levels
    }
  | Validate checks ->
    List.map (fun (check, x) -> check, Array.to_list (column x)) checks
    |> List.iter (fun (check, found) ->
      let count v = List.length (List.filter (( = ) v) found) in
      let report : Validation.t =
        { check
        ; passed = count (Bool true)
        ; failed = count (Bool false)
        ; unknown = count Missing
        }
      in
      Effect.perform (Validated report);
      Validation.enforce report);
    frame
  | Expand grid -> expand env frame grid
  | Complete { grid; fill; everywhere } ->
    let names = C.grid_columns grid in
    let combinations = expand env frame grid in
    let at (f : frame) names i = List.map (fun n -> (List.assoc n f.columns).(i)) names in
    let same = List.for_all2 (fun a b -> equal_values a b) in
    let existing = List.map (at frame names) (Array.to_list all) in
    let fresh =
      List.init combinations.rows (at combinations names)
      |> List.filter (fun key -> not (List.exists (same key) existing))
    in
    let fill = List.map (fun (n, x) -> n, eval env x) fill in
    let filled n = Option.value (List.assoc_opt n fill) ~default:Missing in
    { rows = frame.rows + List.length fresh
    ; columns =
        List.map
          (fun (n, vs) ->
             let old =
               if everywhere && not (List.mem n names)
               then Array.map (fun v -> if v = Missing then filled n else v) vs
               else vs
             in
             let added =
               List.map
                 (fun key ->
                    match List.assoc_opt n (List.combine names key) with
                    | Some v -> v
                    | None -> filled n)
                 fresh
             in
             n, Array.append old (Array.of_list added))
          frame.columns
    }

and expand env frame (grid : C.grid) =
  let same = List.for_all2 (fun a b -> equal_values a b) in
  let once keys =
    List.fold_left
      (fun seen key -> if List.exists (same key) seen then seen else key :: seen)
      []
      keys
    |> List.rev
  in
  let read names i = List.map (fun n -> (List.assoc n frame.columns).(i)) names in
  let rows = List.init frame.rows Fun.id in
  let kept keys =
    if grid.present then List.filter (fun k -> not (List.mem Missing k)) keys else keys
  in
  let groups =
    if grid.within = [] then [ [] ] else kept (once (List.map (read grid.within) rows))
  in
  let combinations group =
    let mine = List.filter (fun i -> same (read grid.within i) group) rows in
    List.fold_left
      (fun partial domain ->
         let values =
           match (domain : C.domain) with
           | Observed names -> kept (once (List.map (read names) mine))
           | Supplied { values; _ } when mine = [] && C.reads_rows values -> []
           | Supplied { values; _ } ->
             let rows =
               match mine with
               | row :: _ when C.reads_rows values ->
                 Some { frame; group = Array.of_list mine; row }
               | _ -> None
             in
             (match eval env ?rows values with
              | List vs -> once (List.map (fun v -> [ v ]) vs)
              | _ -> invalid_arg "A domain is a vector")
         in
         List.concat_map (fun row -> List.map (fun v -> row @ v) values) partial)
      [ group ]
      grid.domains
  in
  let found = List.concat_map combinations groups in
  { rows = List.length found
  ; columns =
      List.mapi
        (fun k n -> n, Array.of_list (List.map (fun row -> List.nth row k) found))
        (C.grid_columns grid)
  }
;;

let run ?(report = ignore) ~root env items =
  let reporting work =
    Effect.Deep.try_with
      work
      ()
      { effc =
          (fun (type a) (e : a Effect.t) ->
            match e with
            | Validated r ->
              Some
                (fun (k : (a, _) Effect.Deep.continuation) ->
                  report r;
                  Effect.Deep.continue k ())
            | _ -> None)
      }
  in
  reporting
  @@ fun () ->
  let resolve =
    C.rewrite (fun e ->
      match e.node with
      | Absolute_path p -> C.remake e (Constant (Text (Location.absolute ~root p)))
      | _ -> e)
  in
  let eval env e = eval env (resolve e) in
  List.fold_left
    (fun (env, shown) -> function
       | C.Define (id, e) -> (id.stamp, eval env e) :: env, shown
       | Variant _ -> env, shown
       | Show e -> env, shown @ [ e, eval env e ]
       | Write (e, _) -> env, shown @ [ e, eval env e ])
    (env, [])
    items
;;
