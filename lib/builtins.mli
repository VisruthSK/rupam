type context =
  { level : int
  ; in_table : bool
  ; ledger : Requirement.ledger
  ; empty : Types.presence_var
  ; expr : Syntax.expr -> Draft.expr
  ; lambda : Syntax.span -> string list -> Syntax.expr -> Types.t list -> Draft.expr
  ; locals : (Draft.id * Draft.expr) list
  ; reduced : bool ref
  ; defined : (string * Scope.defined) list
  ; constant : Draft.expr -> Draft.constant option
  ; promised : Prelude.row -> Draft.expr -> bool
  }

val settle : context -> Draft.expr -> Draft.expr
val signature : int -> Prelude.row -> Types.t list * Types.t
val constant_argument : Prelude.row -> (string * string) option
val elementwise : Types.t -> bool
val typ : int -> Prelude.builtin -> Types.t

val apply
  :  context
  -> Syntax.span
  -> string
  -> Prelude.builtin
  -> missing:Draft.policy option
  -> Syntax.expr list
  -> Draft.expr

val fallback : int -> Syntax.span -> Draft.expr -> Draft.expr -> Draft.expr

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
  -> missing:Draft.policy option
  -> (Syntax.argument option * Syntax.expr) list
  -> Draft.expr
