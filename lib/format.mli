val pattern : Syntax.pattern -> string
val expression : Syntax.expr -> string
val program : Syntax.item list -> string
val file : source:string -> comments:Syntax.comment list -> Syntax.item list -> string
