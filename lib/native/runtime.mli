type t =
  { command : string array
  ; prelude : string
  }

val resolve : Project.t -> Target.language -> t
val available : t -> Target.language -> bool
val suffix : Target.language -> string
val environment : root:string -> string array
val run : t -> root:string -> Target.language -> string -> unit
val output : t -> root:string -> Target.language -> string -> string
