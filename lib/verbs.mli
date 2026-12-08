type context =
  { expression :
      ?missing:TransformIR.policy -> TransformIR.table -> Syntax.expr -> TransformIR.expr
  ; table : Syntax.expr -> TransformIR.table
  ; missing : TransformIR.policy option
  ; group_missing : TransformIR.policy option
  }

type arguments = (Syntax.label option * Syntax.expr) list

val names : string list
val mem : string -> bool

val apply
  :  context
  -> Diagnostic.span
  -> string
  -> TransformIR.table
  -> arguments
  -> TransformIR.table
