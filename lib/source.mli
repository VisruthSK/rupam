val names : (string * string) list
val mem : string -> bool

val table
  :  Scope.env
  -> Syntax.span
  -> string
  -> location:(Syntax.expr -> string)
  -> (Syntax.argument option * Syntax.expr) list
  -> TransformIR.table
