type ctx

val context : ?parameters:TransformIR.id list -> ?facts:Fact.t -> Scope.env -> ctx
val expr : ctx -> Syntax.expr -> TransformIR.expr
val table : ctx -> Syntax.expr -> TransformIR.table
val table_value : Syntax.span -> TransformIR.table -> TransformIR.expr
val obligations : ctx -> Fact.obligation list
val requirements : ctx -> Requirement.t list
val contextual : ctx -> TransformIR.id list
val scope : ctx -> Types.presence_var
val close : ctx -> TransformIR.expr -> TransformIR.expr
