val signature : Scope.helper -> (Types.t -> Types.t) -> Types.t list * Types.t
val flag : Types.presence_var -> Types.t
val scope : (Types.t -> Types.t) -> Scope.helper -> Types.t
val retype : (Types.t -> Types.t) -> TransformIR.expr -> TransformIR.expr
val host_promoted : TransformIR.expr -> TransformIR.expr
val at : Syntax.span -> Scope.helper -> Scope.helper

val body
  :  Scope.env
  -> Scope.helper
  -> (Types.t -> Types.t)
  -> TransformIR.expr list
  -> TransformIR.expr

val lifts : Scope.helper -> (bool * bool) list
val closed : Scope.helper -> (Types.t -> Types.t) * Types.t list
