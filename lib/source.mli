val names : (string * string) list
val mem : string -> bool

val table
  :  Scope.env
  -> Syntax.span
  -> string
  -> (Syntax.label option * Syntax.expr) list
  -> TransformIR.table
