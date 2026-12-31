type 'other t =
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
  | Tuple of 'other t list
  | List of 'other t list
  | Record of (string * 'other t) list
  | Variant of string * 'other t list
  | Level of int * string
  | Wrapped of string * 'other t
  | Other of 'other

type failure =
  | Not_finite
  | Outside_int
  | Outside of Fact.domain
  | Outside_power
  | Zero_step
  | Unparsed of Prelude.parsed
  | Outside_conversion
  | Outside_index of
      { index : int
      ; length : int
      }
  | Outside_slice of
      { first : int
      ; last : int
      ; length : int
      }
  | Unequal_lengths
  | Unmatched
  | Missing_condition

exception Failed of failure

let explain ~integral : failure -> Diagnostic.code * string =
  let outside obligation : Diagnostic.code * string =
    Refinement_required, Fact.violation_text obligation
  in
  let operand =
    let zero, base =
      if integral then Core.Int Integer.zero, Ground.Int else Core.Float 0., Ground.Float
    in
    Program.solved
      (Lexing.dummy_pos, Lexing.dummy_pos)
      (Ground.single base)
      (Constant zero)
  in
  function
  | Not_finite -> Arithmetic_overflow, "Arithmetic overflow: a result is not finite"
  | Outside_int -> Arithmetic_overflow, "Arithmetic overflow: Int out of range"
  | Outside domain -> outside (Domain (operand, domain))
  | Outside_power -> outside (Power (operand, operand))
  | Zero_step -> Wrong_arguments, "seq needs a nonzero step"
  | Unparsed parsed -> Parse_failure, "Text is not " ^ Prelude.expected parsed
  | Outside_conversion ->
    Conversion_range, "Int() was given a value outside the Int range"
  | Outside_index { index; length } ->
    Wrong_arguments, Printf.sprintf "index %d is outside 1..%d" index length
  | Outside_slice { first; last; length } ->
    Wrong_arguments, Printf.sprintf "slice %d..=%d is outside 1..%d" first last length
  | Unequal_lengths ->
    Length_mismatch, "Vectors of different lengths do not combine; no recycling"
  | Unmatched -> Nonexhaustive_match, "No match arm applies"
  | Missing_condition -> Missing_under_error, "A condition is missing and missing = error"
;;

let rec written ~other float = function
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
  | Tuple vs -> "(" ^ String.concat ", " (List.map (written ~other float) vs) ^ ")"
  | List vs -> "[" ^ String.concat ", " (List.map (written ~other float) vs) ^ "]"
  | Record fs ->
    "{"
    ^ String.concat ", " (List.map (fun (n, v) -> n ^ " = " ^ written ~other float v) fs)
    ^ "}"
  | Variant (n, []) | Level (_, n) -> n
  | Variant (n, vs) ->
    n ^ "(" ^ String.concat ", " (List.map (written ~other float) vs) ^ ")"
  | Wrapped (n, v) -> n ^ "(" ^ written ~other float v ^ ")"
  | Other v -> other v
;;

let rec bare = function
  | Wrapped (_, v) -> v
  | Tuple vs -> Tuple (List.map bare vs)
  | List vs -> List (List.map bare vs)
  | Record fields -> Record (List.map (fun (n, v) -> n, bare v) fields)
  | v -> v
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

let checked f =
  match f () with
  | Float x when not (Float.is_finite x) -> raise (Failed Not_finite)
  | v -> v
  | exception Integer.Overflow -> raise (Failed Outside_int)
;;

let compare_values a b =
  match a, b with
  | Int a, Int b -> Integer.compare a b
  | Int a, Float b -> Float.compare (Integer.to_float a) b
  | Float a, Int b -> Float.compare a (Integer.to_float b)
  | a, b -> compare a b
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

let unary (op : Syntax.unary) v =
  match op, v with
  | _, Missing -> Missing
  | Not, Bool b -> Bool (not b)
  | Negate, Int i -> Int (Integer.neg i)
  | Negate, Float f -> Float (-.f)
  | _ -> invalid_arg "Wrong operand"
;;

let item items index =
  let length = List.length items in
  if index < 1 || index > length
  then raise (Failed (Outside_index { index; length }))
  else List.nth items (index - 1)
;;

let slice items first last =
  let length = List.length items in
  if first < 1 || last > length
  then raise (Failed (Outside_slice { first; last; length }))
  else List (List.filteri (fun k _ -> k + 1 >= first && k + 1 <= last) items)
;;

let binary (op : Syntax.binary) a b =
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
  | Add, Int a, Int b -> checked (fun () -> Int (Integer.add a b))
  | Sub, Int a, Int b -> checked (fun () -> Int (Integer.sub a b))
  | Mul, Int a, Int b -> checked (fun () -> Int (Integer.mul a b))
  | (Div | Mod), _, b when number b = 0. -> raise (Failed (Outside Nonzero))
  | Power, a, b
    when (number a < 0. && not (Float.is_integer (number b)))
         || (number a = 0. && number b < 0.) -> raise (Failed Outside_power)
  | Mod, Int a, Int b -> Int (Integer.modulo a b)
  | Add, a, b -> checked (fun () -> Float (number a +. number b))
  | Sub, a, b -> checked (fun () -> Float (number a -. number b))
  | Mul, a, b -> checked (fun () -> Float (number a *. number b))
  | Div, a, b -> checked (fun () -> Float (number a /. number b))
  | Power, a, b -> checked (fun () -> Float (Float.pow (number a) (number b)))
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

let sequence first last step =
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
  then raise (Failed Zero_step)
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

let meanings () =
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
  and date f = function
    | [ Date d ] -> whole (f (Calendar.ymd d))
    | _ -> invalid_arg "Expected a date"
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
  ; "year", date (fun (y, _, _) -> y)
  ; "month", date (fun (_, m, _) -> m)
  ; "day", date (fun (_, _, d) -> d)
  ; "hour", time Time_of_day.hour
  ; "minute", time Time_of_day.minute
  ; "second", time Time_of_day.second
  ]
;;

let defines f = List.mem_assoc (Function.name f) (meanings ())

let invoke f args =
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
    | Some domain when not (inside domain) -> raise (Failed (Outside domain))
    | _ -> checked (fun () -> (List.assoc (Function.name f) (meanings ())) args))
;;

let builtin ~call (row : Prelude.row) args =
  match row, args with
  | Present, [ v ] -> Bool (v <> Missing)
  | Absent, [ v ] -> Bool (v = Missing)
  | Size, [ List xs ] -> Int (Integer.of_int (List.length xs))
  | Reverse, [ List xs ] -> List (List.rev xs)
  | Sorted, [ List xs ] -> List (List.stable_sort missing_last xs)
  | Deduplicate, [ List xs ] ->
    let seen = Hashtbl.create 16 in
    List
      (List.filter
         (fun x ->
            let fresh = not (Hashtbl.mem seen x) in
            Hashtbl.replace seen x ();
            fresh)
         xs)
  | Map_each, [ List xs; f ] -> List (List.map (fun x -> call f [ x ]) xs)
  | Retain, [ List xs; f ] -> List (List.filter (fun x -> call f [ x ] = Bool true) xs)
  | Accumulate, [ List xs; init; f ] ->
    List.fold_left (fun acc x -> call f [ acc; x ]) init xs
  | _, args when List.mem Missing args -> Missing
  | Abs, [ Int i ] -> Int (Integer.abs i)
  | Abs, [ v ] -> Float (Float.abs (number v))
  | Sign, [ v ] ->
    let x = number v in
    Int (Integer.of_int (if x > 0. then 1 else if x < 0. then -1 else 0))
  | Floor, [ v ] -> Float (floor (number v))
  | Ceiling, [ v ] -> Float (ceil (number v))
  | Trunc, [ v ] -> Float (Float.trunc (number v))
  | Round, [ v ] -> Float (round_even (number v))
  | Round_digits, [ v; d ] ->
    let scale = 10. ** number d in
    Float (round_even (number v *. scale) /. scale)
  | Pmin, [ a; b ] -> if compare_values a b <= 0 then a else b
  | Pmax, [ a; b ] -> if compare_values a b >= 0 then a else b
  | Detect, [ v; Regex pattern ] -> Bool (Regex.search pattern (text v))
  | Sequence, [ first; last; step ] -> sequence first last step
  | Wday, [ Date d ] -> Int (Integer.of_int (Calendar.weekday d))
  | Yday, [ Date d ] -> Int (Integer.of_int (Calendar.year_day d))
  | Floor_year, [ Date d ] ->
    let y, _, _ = Calendar.ymd d in
    Date (Option.get (Calendar.of_ymd (y, 1, 1)))
  | Floor_month, [ Date d ] ->
    let y, m, _ = Calendar.ymd d in
    Date (Option.get (Calendar.of_ymd (y, m, 1)))
  | Floor_week, [ Date d ] -> Date (d - Calendar.weekday d + 1)
  | Days, [ n ] -> Duration (Integer.to_int (integer n))
  | Months, [ n ] -> Period (Integer.to_int (integer n))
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
     | None, Fails -> raise (Failed (Unparsed parsed)))
  | _ -> invalid_arg "Wrong arguments to a builtin"
;;

let constant : Core.constant -> 'other t = function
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

let shown ~other = function
  | Text s -> s
  | Date d -> Calendar.to_iso d
  | Regex r -> Regex.source r
  | Time t -> Time_of_day.to_iso t
  | v -> written ~other Display.float v
;;

let rec matches env (p : Core.pattern) v =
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
    Some (List.map (fun (n, id) -> id.Core.stamp, List.assoc n values) fs @ env)
  | Fields _, _ -> None
  | Either ps, v -> List.find_map (fun p -> matches env p v) ps

and all env ps vs =
  match ps, vs with
  | [], [] -> Some env
  | p :: ps, v :: vs -> Option.bind (matches env p v) (fun env -> all env ps vs)
  | _ -> None
;;
