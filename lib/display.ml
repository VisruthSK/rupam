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
    else Printf.sprintf "%.*e" (significant - 1) x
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
let rounded ~digits value = Printf.sprintf "%.*f" digits value
let bool b = if b then "TRUE" else "FALSE"

let width text =
  let rec count i n =
    if i >= String.length text
    then n
    else count (i + Uchar.utf_decode_length (String.get_utf_8_uchar text i)) (n + 1)
  in
  count 0 0
;;

let escaped ~braces text =
  let b = Buffer.create (String.length text) in
  String.iter
    (function
      | ('{' | '}') as c when not braces -> Buffer.add_char b c
      | ('\\' | '"' | '{' | '}') as c ->
        Buffer.add_char b '\\';
        Buffer.add_char b c
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\r' -> Buffer.add_string b "\\r"
      | c when Char.code c < 0x20 || Char.code c = 0x7f ->
        Buffer.add_string b (Printf.sprintf "\\u{%x}" (Char.code c))
      | c -> Buffer.add_char b c)
    text;
  Buffer.contents b
;;

let source = escaped ~braces:true
let quote text = "\"" ^ escaped ~braces:false text ^ "\""
let literal text = "\"" ^ source text ^ "\""
let date_literal text = "d\"" ^ text ^ "\""
let time_literal text = "t\"" ^ text ^ "\""
let regex_literal text = "r\"" ^ text ^ "\""
let count n noun = Printf.sprintf "%d %s%s" n noun (if n = 1 then "" else "s")
