(** The advice for a call that lists an enum's levels in place of naming its type. *)

type arguments = (Syntax.argument option * Syntax.expr) list

(** The [type] line to write, then the call or the [match] that uses it. *)
val advice : called:string -> arguments -> string

(** The same for a call to a function that [as_enum] replaced. *)
val renamed : called:string -> arguments -> string
