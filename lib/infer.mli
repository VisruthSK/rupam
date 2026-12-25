type ctx

val context : ?parameters:Program.id list -> ?facts:Fact.t -> Scope.env -> ctx
val expr : ctx -> Syntax.expr -> Program.expr
val table : ctx -> Syntax.expr -> Program.table
val table_value : Syntax.span -> Program.table -> Program.expr
val location : ctx -> Syntax.expr -> string
val constant_value : ctx -> Program.expr -> Program.constant option
val obligations : ctx -> Fact.obligation list
val facts : ctx -> Fact.t
val requirements : ctx -> Requirement.t list
val contextual : ctx -> Program.id list
val constants : ctx -> (Program.id * Prelude.row) list
val scope : ctx -> Types.presence_var
val close : ctx -> Program.expr -> Program.expr
