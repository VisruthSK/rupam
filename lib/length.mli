(** A number that depends on no data except the lengths of vectors, such as
    [length(x) + 1]. *)

type t

(** What is known of the variables in scope, by stamp: the length of a vector, or the
    value of an [Int]. *)
type known

val nothing : known
val find : known -> int -> t option
val add : int -> t -> known -> known
val forget : int -> known -> known
val exactly : int -> t

(** The length of the vector that a variable holds. *)
val of_vector : int -> t

val sum : t -> t -> t
val difference : t -> t -> t
val times : int -> t -> t

(** The number itself, when it depends on no vector. *)
val number : t -> int option

(** Whether it depends on the vector that a variable holds. *)
val mentions : t -> int -> bool

val equal : t -> t -> bool

(** How many whole numbers lie from the first to the last, when that is certain. *)
val between : t -> t -> t option
