type t

type dialect =
  | Icu
  | Rust
  | Python

val parse : string -> (t, string) result
val search : t -> string -> bool
val lower : dialect -> t -> string
