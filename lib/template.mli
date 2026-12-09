type expansion =
  { tables : (string * Syntax.expr) list
  ; closure : Scope.env
  ; body : Syntax.expr
  }

val defines : Syntax.expr -> bool
val define : Scope.env -> Syntax.parameter list -> Syntax.expr -> Scope.template
val expand : Scope.env -> Scope.template -> Syntax.expr list -> expansion
