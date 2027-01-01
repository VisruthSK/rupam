(** The advice for a call that lists an enum's levels in place of naming its type. *)

type arguments = (Syntax.argument option * Syntax.expr) list

(** The [type] line to write, then the call that uses it. *)
val advice : called:string -> arguments -> string
