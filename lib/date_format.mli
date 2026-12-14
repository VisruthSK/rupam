type field =
  | Year
  | Month
  | Day

type piece =
  | Field of field
  | Literal of string

type t

val pieces : t -> piece list
val looks_like : string -> bool
val parse : string -> (t, string) result
val strftime : t -> string
val picture : t -> string
val pattern : t -> string
val sexp_of_t : t -> Sexplib0.Sexp.t
val read : t -> string -> int option
val render : t -> int -> string
val of_iso : string -> int option
