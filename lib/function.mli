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
val signature : t -> (Types.t list * Types.t) option
val domain : t -> domain option
val range : t -> range
val overflows : t -> bool
val vectorised_in_r : t -> bool
val native : t -> native
val sexp_of_t : t -> Sexplib0.Sexp.t
