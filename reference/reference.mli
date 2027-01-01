open Rupam

type value

val defines : Function.t -> bool
val exact : value -> string
val display : Ground.t -> value -> string
val rows : value -> (string list * string list list) option

val run
  :  ?report:(Validation.t -> unit)
  -> root:string
  -> (int * value) list
  -> Program.item list
  -> (int * value) list * (Program.expr * value) list
