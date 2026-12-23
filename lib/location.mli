type root =
  | Resolved of string
  | Project
  | Here

val here_markers : string list
val here_suffix : string
val slashed : string -> string
val rooted : string -> bool
val from_cwd : string -> string
val lexical : string -> string
val relative : root:string -> string -> string
val absolute : root:string -> string -> string
