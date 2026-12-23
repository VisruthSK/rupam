type kind =
  | Int
  | Float
  | Bool
[@@deriving sexp_of]

val integer_pattern : string
val decimal_pattern : string
val integer : string -> Integer.t option
val decimal : string -> float option
val truth : string -> bool option
val expected : kind -> string
