module type BACKEND = sig
  val names : unit -> Host.names
  val preamble : string
  val script : TransformIR.item list -> string * Document.location list
  val statements : Host.names -> TransformIR.item list -> string
  val result : Host.names -> TransformIR.table -> path:string -> string

  val rows
    :  Host.names
    -> TransformIR.table
    -> computed:string list
    -> path:string
    -> string

  val window
    :  Host.names
    -> TransformIR.table
    -> offset:int
    -> limit:int
    -> path:string
    -> string

  val release : Host.names -> TransformIR.id -> string
  val settings : convert_csv:bool -> cache_bytes:int -> string
  val table : Host.names -> TransformIR.table -> string
end

module R_dplyr : BACKEND
module Python_polars : BACKEND

val of_target : Target.t -> (module BACKEND)
