type context =
  { level : int
  ; in_table : bool
  ; ledger : Requirement.ledger
  ; empty : Types.presence_var
  ; expr : Syntax.expr -> Program.expr
  ; lambda : Syntax.span -> string list -> Syntax.expr -> Types.t list -> Program.expr
  ; locals : (Program.id * Program.expr) list
  ; reduced : bool ref
  ; defined : (string * Scope.defined) list
  ; constant : Program.expr -> Program.constant option
  ; promised : Prelude.row -> Program.expr -> bool
  }

val settle : context -> Program.expr -> Program.expr
val signature : int -> Prelude.row -> Types.t list * Types.t
val constant_argument : Prelude.row -> (string * string) option
val elementwise : Types.t -> bool
val typ : int -> Prelude.builtin -> Types.t

val apply
  :  context
  -> Syntax.span
  -> string
  -> Prelude.builtin
  -> missing:Program.policy option
  -> Syntax.expr list
  -> Program.expr

val fallback : int -> Syntax.span -> Program.expr -> Program.expr -> Program.expr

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
  -> missing:Program.policy option
  -> (Syntax.argument option * Syntax.expr) list
  -> Program.expr
