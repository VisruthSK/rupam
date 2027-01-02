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
  ; library : string -> Scope.helper option
  ; constant : Draft.expr -> Draft.constant option
  ; promised : Prelude.row -> Draft.expr -> bool
  }

val settle : context -> Draft.expr -> Draft.expr
val constant_argument : Prelude.row -> (string * string) option
val elementwise : Types.t -> bool

val apply
  :  context
  -> Syntax.span
  -> string
  -> Prelude.builtin
  -> missing:Draft.policy option
  -> Syntax.expr list
  -> Draft.expr

val recoded
  :  context
  -> Syntax.span
  -> taking:Types.base
  -> mapping:(string * Syntax.literal) list
  -> Prelude.invalid
  -> Types.enumeration
  -> Draft.expr
  -> Draft.expr

val fallback : int -> Syntax.span -> Draft.expr -> Draft.expr -> Draft.expr

type window =
  | Row_number
  | Rank
  | Defined of Window_function.t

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

val so_far
  :  Syntax.span
  -> Draft.expr
  -> order:(Draft.expr * Draft.direction) list
  -> name:string
  -> written:string
  -> Draft.expr
