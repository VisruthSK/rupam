type cell = string option
type t = cell list list

val floats : cell list
val up_to : int -> cell list -> t
val count : t -> int
val rows : t -> int
val csv : t -> string
