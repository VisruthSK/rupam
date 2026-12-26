type cell = string option
type t = cell list list

type kind =
  | Float
  | Int
  | Bool
  | String
  | Date
  | Time

val kinds : kind list
val kind_name : kind -> string
val values : kind -> cell list
val number : cell -> float option
val up_to : int -> cell list -> t
val count : t -> int
val rows : t -> int
val csv : t -> string
