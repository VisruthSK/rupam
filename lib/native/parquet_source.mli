val columns : string -> Input.column list
val any_plain_nan : Talon.Meta.bigbytes -> pos:int -> count:int -> bool

type cell =
  | Missing
  | Bool of bool
  | Int of int64
  | Float of float
  | Text of string
  | Date of int

val rows : string -> (string * cell array) list
