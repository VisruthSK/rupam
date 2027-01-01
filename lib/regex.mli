type t

type dialect =
  | Icu
  | Rust
  | Python

val parse : string -> (t, string) result
val exactly : string -> t
val source : t -> string
val sexp_of_t : t -> Sexplib0.Sexp.t

type group =
  { name : string
  ; optional : bool
  }

type position =
  { first : int
  ; last : int
  }

type found =
  { whole : position
  ; named : (string * position option) list
  }

type surroundings =
  | Ignored
  | Neighbours
  | One_match
  | Whole_text

val groups : t -> group list
val repeated_group : t -> string option
val matches_empty : t -> bool
val surroundings : t -> surroundings
val search : t -> string -> bool
val first : t -> string -> found option
val all : t -> string -> found list
val lower : dialect -> t -> string
val whole_match : string
val capture : dialect -> whole:bool -> t -> string
