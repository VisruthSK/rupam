val column_bases : Types.base list
val names : (string * string) list
val mem : string -> bool
val column_names : string -> bool

val table
  :  Scope.env
  -> Syntax.span
  -> string
  -> location:(Syntax.expr -> string)
  -> (Syntax.argument option * Syntax.expr) list
  -> Draft.table
