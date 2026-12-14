type context =
  { level : int
  ; in_table : bool
  ; ledger : Requirement.ledger
  ; empty : Types.presence_var
  ; expr : Syntax.expr -> TransformIR.expr
  ; lambda : Syntax.span -> string list -> Syntax.expr -> Types.t list -> TransformIR.expr
  ; constant : TransformIR.expr -> TransformIR.constant option
  }

val signature : int -> Prelude.row -> Types.t list * Types.t
val constant_argument : Prelude.row -> (string * string) option
val elementwise : Types.t -> bool
val typ : int -> Prelude.builtin -> Types.t

val apply
  :  context
  -> Syntax.span
  -> string
  -> Prelude.builtin
  -> missing:TransformIR.policy option
  -> Syntax.expr list
  -> TransformIR.expr

val fallback
  :  int
  -> Syntax.span
  -> TransformIR.expr
  -> TransformIR.expr
  -> TransformIR.expr

val standardizers : string list

val standardize
  :  in_table:bool
  -> Syntax.span
  -> string
  -> (Syntax.argument option * Syntax.expr) list
  -> Syntax.expr
