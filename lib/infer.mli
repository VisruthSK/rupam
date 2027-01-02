type ctx

val context : ?parameters:Draft.id list -> ?facts:Types.t Fact.t -> Scope.env -> ctx
val expr : ctx -> Syntax.expr -> Draft.expr
val table : ctx -> Syntax.expr -> Draft.table
val stored_columns : ctx -> Syntax.span -> Draft.table -> Draft.table
val table_value : Syntax.span -> Draft.table -> Draft.expr
val location : ctx -> Syntax.expr -> string

(** The value of an expression that uses no data. Fails when evaluating it always does. *)
val known_value : ctx -> Draft.expr -> Constant.value option

val obligations : ctx -> Types.t Fact.obligation list
val facts : ctx -> Types.t Fact.t
val requirements : ctx -> Requirement.t list
val contextual : ctx -> Draft.id list
val constants : ctx -> (Draft.id * Prelude.builtin) list
val scope : ctx -> Types.presence_var
val close : ctx -> Draft.expr -> Draft.expr
