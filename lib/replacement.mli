type piece =
  | Fixed of string
  | Group of string

type t

val v : Regex.t -> Program.id list -> Program.expr -> t
val pieces : t -> piece list option
val body : t -> Program.expr
val fields : t -> (Program.id * string) list
val captured : t -> string list
val capture : t -> Regex.dialect -> string
val around : t -> Regex.dialect -> before:string -> after:string -> string
val pattern : t -> Regex.t
val computed : t -> t
