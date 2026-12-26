val literal : R_syntax.expr -> float option
val number : float -> R_syntax.expr
val plus : R_syntax.expr -> R_syntax.expr -> R_syntax.expr
val minus : R_syntax.expr -> R_syntax.expr -> R_syntax.expr
val count : R_syntax.expr -> R_syntax.expr
val positions : R_syntax.expr -> R_syntax.expr -> R_syntax.expr
val width : R_syntax.expr -> R_syntax.expr -> R_syntax.expr
val range : R_syntax.expr -> R_syntax.expr -> R_syntax.expr
