type t

val start : Runtime.t -> Target.language -> t
val send : t -> string -> unit
val clear : t -> unit

(** What the script printed, and what each [validate] it ran found. *)
val evaluate : t -> string -> string * Validation.t list

val stop : t -> unit
val cancel : t -> unit
