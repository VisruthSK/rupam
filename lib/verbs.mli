type rows =
  | Nonempty
  | Possibly_empty

type context =
  { expression :
      ?missing:TransformIR.policy
      -> ?earlier:(string * TransformIR.expr) list
      -> rows:rows
      -> TransformIR.table
      -> Syntax.expr
      -> TransformIR.expr
  ; facts : TransformIR.table -> Fact.t
  ; table : Syntax.expr -> TransformIR.table
  ; missing : TransformIR.policy option
  ; group_missing : TransformIR.policy option
  ; constant : Syntax.expr -> TransformIR.constant option
  ; levels : TransformIR.table -> string -> string list
  }

type arguments = (Syntax.argument option * Syntax.expr) list

val apply
  :  context
  -> Diagnostic.span
  -> Verb.t
  -> TransformIR.table
  -> arguments
  -> TransformIR.table
