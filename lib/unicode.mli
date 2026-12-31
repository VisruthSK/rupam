val fold : ('state -> int -> Uchar.t -> 'state) -> 'state -> string -> 'state
val hidden : Uchar.t -> bool
val first : (Uchar.t -> bool) -> string -> (int * Uchar.t) option
val described : Uchar.t -> string
val plain : Uchar.t -> string option
