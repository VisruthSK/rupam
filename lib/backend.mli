module type BACKEND = sig
  val names : ?digits:int -> Location.root -> Host.names
  val preamble : string

  val script
    :  ?printing:Host.printing
    -> Location.root
    -> Program.item list
    -> string * Document.location list

  val statements : Host.names -> Program.item list -> string
  val result : Host.names -> Program.table -> path:string -> string
  val table : Host.names -> Program.table -> string
end

module R_tidypolars : BACKEND
module R_dplyr : BACKEND
module Python_polars : BACKEND

val of_target : Target.t -> (module BACKEND)
