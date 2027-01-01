type flaw =
  | Hidden
  | Superscript
  | Compatibility
  | Not_in_names

val ascii : string -> bool
val fold : ('state -> int -> Uchar.t -> 'state) -> 'state -> string -> 'state
val text : Uchar.t -> string
val rewritten : (Uchar.t -> string) -> string -> string
val hidden : Uchar.t -> bool
val first : (Uchar.t -> bool) -> string -> (int * Uchar.t) option
val described : Uchar.t -> string
val plain : Uchar.t -> string option
val superscript_digit : Uchar.t -> bool
val superscript : Uchar.t -> char
val nfkc : string -> string
val normal : string -> string
val without_hidden : string -> string
val starts : Uchar.t -> bool
val flaw : string -> (int * Uchar.t * flaw) option
val valid_name : string -> bool
val plain_name : string -> string option
val capital : string -> bool
val skeleton : string -> string
val readable : string -> string
