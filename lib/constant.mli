(** The value of an expression that uses no data, by the rules of {!Value}. *)

type nothing = |
type value = nothing Value.t
type known = value Map.Make(Int).t

(** The value of an expression, or [None] when it is not a constant. *)
val evaluate : known -> Draft.expr -> value option

(** A value as a literal of the given type, when it has one. *)
val literal : Types.t -> value -> Draft.constant option
