type t

val create : unit -> t
val inputs : t -> Rupam.Scope.inputs
val established : t -> Rupam.Scope.inputs
val changed : t -> missing:string list -> string -> digest:string -> bool
val forget : t -> unit
