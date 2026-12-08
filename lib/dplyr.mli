val dates : Prelude.row -> R_syntax.expr list -> R_syntax.expr option

val date_arithmetic
  :  Syntax.binary
  -> Types.t
  -> Types.t
  -> R_syntax.expr
  -> R_syntax.expr
  -> R_syntax.expr option

val double : R_syntax.expr -> R_syntax.expr
val integer : Integer.t -> R_syntax.expr
val integer_text : R_syntax.expr -> R_syntax.expr

val vector_reduction
  :  Host.names
  -> Prelude.reduction
  -> TransformIR.policy
  -> TransformIR.expr
  -> R_syntax.expr
  -> R_syntax.expr

val integer_columns : TransformIR.table -> R_syntax.expr
val table : Host.names -> TransformIR.table -> R_syntax.expr
