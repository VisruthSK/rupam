type rows =
  | Nonempty
  | Possibly_empty

type context =
  { expression :
      ?missing:TransformIR.policy
      -> ?ordered:bool
      -> rows:rows
      -> Types.row
      -> Syntax.expr
      -> TransformIR.expr
  ; table : Syntax.expr -> TransformIR.table
  ; missing : TransformIR.policy option
  ; group_missing : TransformIR.policy option
  }

type arguments = (Syntax.label option * Syntax.expr) list

val apply
  :  context
  -> Diagnostic.span
  -> Verb.t
  -> TransformIR.table
  -> arguments
  -> TransformIR.table
