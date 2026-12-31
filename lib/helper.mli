val signature : Scope.helper -> (Types.t -> Types.t) -> Types.t list * Types.t
val flag : Types.presence_var -> Types.t
val scope : (Types.t -> Types.t) -> Scope.helper -> Types.t
val retype : (Types.t -> Types.t) -> Draft.expr -> Draft.expr
val host_promoted : Draft.expr -> Draft.expr
val at : Syntax.span -> Scope.helper -> Scope.helper
val declared : int -> Scope.helper -> Types.t list * Types.t
val meaning : Scope.helper -> (Types.t, Types.t Draft.grammar) Core.definition
val opened : Scope.env -> Scope.helper -> (Types.t -> Types.t) -> Draft.expr

val body
  :  Scope.env
  -> Scope.helper
  -> (Types.t -> Types.t)
  -> Draft.expr list
  -> Draft.expr

val lifts : Scope.helper -> (bool * bool) list
val closed : Scope.helper -> (Types.t -> Types.t) * Types.t list
