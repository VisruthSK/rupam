type rows =
  | Nonempty
  | Possibly_empty

type context =
  { expression :
      ?missing:Draft.policy
      -> ?hidden:string list
      -> ?earlier:(string * Draft.expr) list
      -> rows:rows
      -> Draft.table
      -> Syntax.expr
      -> Draft.expr
  ; facts : Draft.table -> Types.t Fact.t
  ; table : Syntax.expr -> Draft.table
  ; missing : Draft.policy option
  ; group_missing : Draft.policy option
  ; scalar : Syntax.expr -> Draft.expr
  ; constant : Syntax.expr -> Draft.constant option
  ; levels : Draft.table -> string -> string list
  }

val column_name : Syntax.expr -> string
val storable : Diagnostic.span -> Draft.expr -> Types.t

type arguments = (Syntax.argument option * Syntax.expr) list

type application =
  { called : string option
  ; apply : Syntax.expr -> Syntax.expr
  }

val application : ?taking:string -> Syntax.expr -> application

val row_columns
  :  context
  -> hidden:string list
  -> Draft.table
  -> Syntax.expr
  -> string list

val assign
  :  context
  -> Diagnostic.span
  -> Draft.table
  -> by:string list
  -> string
  -> Draft.expr
  -> Draft.table

val key_pairs
  :  Diagnostic.span
  -> string
  -> Syntax.expr option
  -> (string * string) list

val matching
  :  context
  -> Diagnostic.span
  -> string
  -> missing:Draft.policy option
  -> Draft.table
  -> Draft.table
  -> (string * string) list
  -> Draft.table * Draft.table

val pull : context -> Diagnostic.span -> Draft.table -> Syntax.expr -> Draft.table

val apply
  :  context
  -> Diagnostic.span
  -> Verb.t
  -> Draft.table
  -> arguments
  -> Draft.table
