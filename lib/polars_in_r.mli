(** The same Polars expression, written with the R package. *)
val expr : span:Syntax.span -> Python_syntax.expr -> R_syntax.expr
