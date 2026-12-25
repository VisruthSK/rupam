(** What [validate] found for one check, and what its thresholds make of it. *)

type t =
  { check : Program.check
  ; passed : int
  ; failed : int
  ; unknown : int
  }

(** The share of rows that fail. [None] when no row gives evidence. *)
val fraction : t -> float option

val warns : t -> bool
val summary : t -> string

(** Fails when the check stops the run. *)
val enforce : t -> unit

val to_json : Program.check -> string
val of_json : string -> Program.check
