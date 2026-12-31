let largest_exact_power = 22
let largest_exact_half = 0x1p52

let nearest_even below remainder =
  if remainder > 0. || (remainder = 0. && Float.rem below 2. = 1.)
  then below +. 1.
  else below
;;

let scaled magnitude places =
  if places >= 0
  then (
    let power = 10. ** Float.of_int places in
    let below = Float.floor (magnitude *. power) in
    nearest_even below (Float.fma magnitude power (-.(below +. 0.5))))
  else (
    let power = 10. ** Float.of_int (-places) in
    let below = Float.floor (magnitude /. power) in
    nearest_even below (-.Float.fma (below +. 0.5) power (-.magnitude)))
;;

let scientific significant x =
  let approximate = Printf.sprintf "%.*e" (significant - 1) x in
  let exponent =
    match String.split_on_char 'e' (Printf.sprintf "%.16e" x) with
    | [ _; exponent ] -> int_of_string exponent
    | _ -> max_int
  in
  let places = significant - 1 - exponent in
  if x = 0. || exponent = max_int || abs places > largest_exact_power
  then approximate
  else (
    let digits = Printf.sprintf "%.0f" (scaled (Float.abs x) places) in
    let exponent = exponent + String.length digits - significant in
    Printf.sprintf
      "%s%c.%se%d"
      (if Float.sign_bit x then "-" else "")
      digits.[0]
      (String.sub digits 1 (significant - 1))
      exponent)
;;

let digits significant x =
  let text =
    if significant = 17
    then (
      let rec shortest precision =
        let text = Printf.sprintf "%.*e" precision x in
        if precision = 16 || float_of_string text = x
        then text
        else shortest (precision + 1)
      in
      shortest 0)
    else scientific significant x
  in
  let negative = String.starts_with ~prefix:"-" text in
  let mantissa, exponent =
    match String.split_on_char 'e' text with
    | [ m; e ] -> m, int_of_string e
    | _ -> text, 0
  in
  let mantissa =
    if not (String.contains mantissa '.')
    then mantissa
    else (
      let rec end_of_digits i =
        match mantissa.[i - 1] with
        | '0' -> end_of_digits (i - 1)
        | '.' -> i - 1
        | _ -> i
      in
      String.sub mantissa 0 (end_of_digits (String.length mantissa)))
  in
  let digits =
    String.concat "" (String.split_on_char '.' mantissa)
    |> fun d -> if negative then String.sub d 1 (String.length d - 1) else d
  in
  let sign = if negative then "-" else "" in
  let count = String.length digits in
  if exponent < -4 || exponent >= 16
  then
    sign
    ^ (if count > 1
       then String.sub digits 0 1 ^ "." ^ String.sub digits 1 (count - 1)
       else digits)
    ^ Printf.sprintf "e%c%02d" (if exponent < 0 then '-' else '+') (abs exponent)
  else if exponent < 0
  then sign ^ "0." ^ String.make (-exponent - 1) '0' ^ digits
  else (
    let padded = digits ^ String.make (max 0 (exponent + 1 - count)) '0' in
    let whole = String.sub padded 0 (exponent + 1) in
    let fraction =
      String.sub padded (exponent + 1) (String.length padded - exponent - 1)
    in
    sign ^ whole ^ "." ^ if fraction = "" then "0" else fraction)
;;

let float = digits 17
let default_digits = 4

let rounded ~digits value =
  let magnitude = Float.abs value in
  if
    digits > largest_exact_power
    || not (magnitude *. (10. ** Float.of_int digits) < largest_exact_half)
  then Printf.sprintf "%.*f" digits value
  else (
    let text = Printf.sprintf "%0*.0f" (digits + 1) (scaled magnitude digits) in
    let whole = String.length text - digits in
    (if Float.sign_bit value then "-" else "")
    ^ String.sub text 0 whole
    ^ if digits = 0 then "" else "." ^ String.sub text whole digits)
;;

let bool b = if b then "TRUE" else "FALSE"

let width text =
  let rec count i n =
    if i >= String.length text
    then n
    else count (i + Uchar.utf_decode_length (String.get_utf_8_uchar text i)) (n + 1)
  in
  count 0 0
;;

let rewritten write text =
  let b = Buffer.create (String.length text) in
  Unicode.fold (fun () _ u -> write b u) () text;
  Buffer.contents b
;;

let code_point b u = Printf.bprintf b "\\u{%x}" (Uchar.to_int u)

let revealed =
  rewritten (fun b u ->
    if Unicode.hidden u && Uchar.to_int u <> 0x0A
    then code_point b u
    else Buffer.add_utf_8_uchar b u)
;;

let escaped ~braces =
  rewritten (fun b u ->
    match Uchar.to_int u with
    | 0x0A -> Buffer.add_string b "\\n"
    | 0x09 -> Buffer.add_string b "\\t"
    | 0x0D -> Buffer.add_string b "\\r"
    | (0x7B | 0x7D) when not braces -> Buffer.add_utf_8_uchar b u
    | 0x5C | 0x22 | 0x7B | 0x7D ->
      Buffer.add_char b '\\';
      Buffer.add_utf_8_uchar b u
    | _ when Unicode.hidden u -> code_point b u
    | _ -> Buffer.add_utf_8_uchar b u)
;;

let cell text = String.concat "\\n" (String.split_on_char '\n' (revealed text))

let host_literal text =
  Yojson.Basic.to_string (`String text)
  |> rewritten (fun b u ->
    let code = Uchar.to_int u in
    if not (Unicode.hidden u)
    then Buffer.add_utf_8_uchar b u
    else if code > 0xFFFF
    then Printf.bprintf b "\\U%08x" code
    else Printf.bprintf b "\\u%04x" code)
;;

let source = escaped ~braces:true
let quote text = "\"" ^ escaped ~braces:false text ^ "\""
let literal text = "\"" ^ source text ^ "\""
let date_literal text = "d\"" ^ text ^ "\""
let time_literal text = "t\"" ^ text ^ "\""
let regex_literal text = "r\"" ^ text ^ "\""
let count n noun = Printf.sprintf "%d %s%s" n noun (if n = 1 then "" else "s")
