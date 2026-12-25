type t

val none : t
val fresh : unit -> t
val same : t -> t -> bool

type change =
  | Kept
  | Chosen
  | Reordered
  | Collapsed
  | Combined
  | Generated

val after : change -> t -> t
