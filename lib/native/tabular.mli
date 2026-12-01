type tokens
type columns

type census =
  { newlines : int
  ; odd_quotes : bool
  }

val tokens : string list -> tokens
val columns : int -> columns
val width : columns -> int

val fold
  :  Blake3.buffer
  -> first:int
  -> last:int
  -> line:int
  -> sep:char
  -> width:int
  -> tokens:tokens
  -> columns option

val merge : into:columns -> columns -> unit
val census : Blake3.buffer -> int -> int -> census
val inferred : columns -> int -> infinite:(int -> unit) -> Types.t * bool
