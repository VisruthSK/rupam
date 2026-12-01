val file : ?parallel:(int -> (int -> unit) -> unit) -> string -> string
val string : string -> string

type hasher
type buffer = (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

val hasher : unit -> hasher
val feed : hasher -> Bytes.t -> int -> int -> unit
val feed_buffer : hasher -> buffer -> int -> unit
val span : int

val feed_spans
  :  ?parallel:(int -> (int -> unit) -> unit)
  -> hasher
  -> buffer
  -> int
  -> unit

val digest : hasher -> string
val aligned : int -> buffer
val read : direct:bool -> string -> int -> buffer -> unit
