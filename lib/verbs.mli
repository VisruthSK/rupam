type rows =
  | Nonempty
  | Possibly_empty

type context =
  { expression :
      ?missing:Program.policy
      -> ?earlier:(string * Program.expr) list
      -> rows:rows
      -> Program.table
      -> Syntax.expr
      -> Program.expr
  ; facts : Program.table -> Fact.t
  ; table : Syntax.expr -> Program.table
  ; missing : Program.policy option
  ; group_missing : Program.policy option
  ; constant : Syntax.expr -> Program.constant option
  ; levels : Program.table -> string -> string list
  }

type arguments = (Syntax.argument option * Syntax.expr) list

val apply
  :  context
  -> Diagnostic.span
  -> Verb.t
  -> Program.table
  -> arguments
  -> Program.table
