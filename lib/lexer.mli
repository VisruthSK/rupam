type t
type positioned = Parser.token * Lexing.position * Lexing.position

val create : ?file:string -> string -> t
val next : t -> positioned
val span : t -> Syntax.span
val text : t -> Syntax.span -> string
val keep_operators : written:string -> string -> string
