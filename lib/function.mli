type t

type domain =
  | Nonzero
  | Nonnegative
  | Positive

type range =
  | Anything
  | At_least_zero
  | Above_zero_with_argument

type native =
  { r : Host_code.t
  ; tidypolars : Host_code.t
  ; polars : Host_code.t
  ; python : Host_code.t
  }

val all : t list
val named : string -> t
val name : t -> string
val choice : t -> Host_code.choice option
val signature : t -> (Types.t list * Types.t) option
val domain : t -> domain option
val range : t -> range
val overflows : t -> bool

(** Whether every target computes the same result to the last bit. *)
val exact : t -> bool

val vectorised_in_r : t -> bool
val native : t -> native
val whole_in_python : t -> Host_code.t option
val hashes_in_python : t -> bool
val sexp_of_t : t -> Sexplib0.Sexp.t
