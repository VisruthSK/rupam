(** A time zone of the IANA database. Times are whole seconds since 1970-01-01 00:00:00,
    either in UTC or as read from a local clock. *)
type t

val of_name : string -> t option
val name : t -> string

(** Seconds that the local clock is ahead of UTC at an instant. *)
val offset : t -> int -> int

type reading =
  | Once of int
  | Repeated of
      { earlier : int
      ; later : int
      }
  | Skipped of { forward : int } (** The reading moved forward by the gap. *)

(** The instants at which the local clock shows a reading. *)
val instants : t -> int -> reading
