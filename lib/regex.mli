type t

val parse : string -> (t, string) result
val search : t -> string -> bool
