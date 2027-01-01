type keyword =
  | And
  | Or
  | Not
  | True_literal
  | False_literal
  | None_literal
  | In
  | Let
  | Contract
  | As
  | Fn
  | If
  | Else
  | Type
  | Match
  | Import
  | Set
  | End

val keyword : string -> keyword option
val spelling : keyword -> string
val valid : string -> bool
val capitalized : string -> bool
val quote : string -> string
val after_dot : string -> string
val backtick : string -> string
