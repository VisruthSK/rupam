type t

val start : Runtime.t -> root:string -> Target.language -> t
val send : t -> string -> unit
val clear : t -> Target.language -> unit
val evaluate : t -> string -> string
val stop : t -> unit
val cancel : t -> unit
