val parse : Lexing.lexbuf -> Syntax.item list
val read : ?file:string -> string -> Syntax.item list
val table_draft : string -> string option * Syntax.expr
val incomplete : string -> bool
val read_surface : ?file:string -> string -> Syntax.item list * Syntax.comment list
