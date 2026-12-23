type t

val none : t
val fresh : unit -> t
val same : t -> t -> bool
