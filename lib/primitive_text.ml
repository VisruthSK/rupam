type kind =
  | Int
  | Float
  | Bool
[@@deriving sexp_of]

let integer_pattern = "[+-]?[0-9]+"
let decimal_pattern = "[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?"

let matches pattern =
  let whole = Re.compile (Re.whole_string (Re.Perl.re pattern)) in
  fun text -> Re.execp whole text
;;

let is_integer = matches integer_pattern
let is_decimal = matches decimal_pattern

let unsigned text =
  if String.starts_with ~prefix:"+" text
  then String.sub text 1 (String.length text - 1)
  else text
;;

let integer text = if is_integer text then Integer.of_string (unsigned text) else None

let decimal text =
  match Float.of_string_opt (unsigned text) with
  | Some value when is_decimal text && Float.is_finite value -> Some value
  | _ -> None
;;

let truth = function
  | "TRUE" -> Some true
  | "FALSE" -> Some false
  | _ -> None
;;

let expected = function
  | Int -> "a whole number in the Int range"
  | Float -> "a finite decimal number"
  | Bool -> "TRUE or FALSE"
;;
