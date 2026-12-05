type ctx

val context : ?parameters:TransformIR.id list -> Scope.env -> ctx
val expr : ctx -> Syntax.expr -> TransformIR.expr
val table : ctx -> Syntax.expr -> TransformIR.table
val table_value : Syntax.span -> TransformIR.table -> TransformIR.expr
val requirements : ctx -> Scope.requirement list
val contextual : ctx -> TransformIR.id list
val scope : ctx -> Types.presence_var
val close : ctx -> TransformIR.expr -> TransformIR.expr
