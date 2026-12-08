type t [@@deriving sexp_of]

exception Overflow

val max : t
val zero : t
val one : t
val of_int : int -> t
val of_string : string -> t option
val of_float : float -> t option
val of_int64 : int64 -> t option
val to_int : t -> int
val to_float : t -> float
val to_string : t -> string
val range : string
val add : t -> t -> t
val sub : t -> t -> t
val mul : t -> t -> t
val neg : t -> t
val abs : t -> t
val modulo : t -> t -> t
val sum : t list -> t
val compare : t -> t -> int
val equal : t -> t -> bool
