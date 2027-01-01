(** The value of an expression that uses no data, by the rules of {!Value}. *)

type nothing = |
type value = nothing Value.t
type known = value Map.Make(Int).t

type outcome =
  | Value of value
  | Fails of Diagnostic.t (** Checked execution always stops with this diagnostic. *)
  | Unknown

type parameter =
  { id : Draft.id
  ; by_item : bool (** A vector given here is taken one item at a time. *)
  }

type callee =
  { parameters : parameter list
  ; body : Draft.expr
  }

(** Evaluation gives {!Unknown} after this many steps, on every machine. *)
val step_limit : int

val evaluate : callee:(Draft.id -> callee option) -> known -> Draft.expr -> outcome

(** A value as a literal of the given type, when it has one. *)
val literal : Types.t -> value -> Draft.constant option
