type expansion =
  { tables : (string * Syntax.expr) list
  ; closure : Scope.env
  ; body : Syntax.expr
  }

val defines : Scope.env -> Syntax.parameter list -> Syntax.expr -> bool
val define : Scope.env -> Syntax.parameter list -> Syntax.expr -> Scope.template
val at : Syntax.span -> Scope.template -> Scope.template

val keep_apart : string list -> Scope.template -> Scope.template

val expand
  :  Scope.env
  -> Scope.template
  -> keys:(string * (string * string) list) list
  -> Syntax.expr list
  -> (Syntax.argument option * Syntax.expr) list
  -> expansion
