type context =
  { level : int
  ; in_table : bool
  ; ledger : Requirement.ledger
  ; empty : Types.presence_var
  ; expr : Syntax.expr -> TransformIR.expr
  ; lambda : Syntax.span -> string list -> Syntax.expr -> Types.t list -> TransformIR.expr
  ; locals : (TransformIR.id * TransformIR.expr) list
  ; reduced : bool ref
  ; defined : (string * Scope.defined) list
  ; constant : TransformIR.expr -> TransformIR.constant option
  ; promised : Prelude.row -> TransformIR.expr -> bool
  }

val settle : context -> TransformIR.expr -> TransformIR.expr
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

type window =
  | Lag
  | Lead
  | Row_number
  | Rank
  | Cumulative of { average : bool }

val window : string -> window option
val window_names : string list

val windowed
  :  context
  -> Syntax.span
  -> string
  -> window
  -> missing:TransformIR.policy option
  -> (Syntax.argument option * Syntax.expr) list
  -> TransformIR.expr
