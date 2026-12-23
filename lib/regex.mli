type t

type dialect =
  | Icu
  | Rust
  | Python

val parse : string -> (t, string) result
val exactly : string -> t
val source : t -> string
val sexp_of_t : t -> Sexplib0.Sexp.t
val search : t -> string -> bool
val lower : dialect -> t -> string
