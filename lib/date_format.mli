type t

val looks_like : string -> bool
val parse : string -> (t, string) result
val strftime : t -> string
val read : t -> string -> int option
val render : t -> int -> string
val of_iso : string -> int option
