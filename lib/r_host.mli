val names : unit -> Host.names
val statements : Host.names -> TransformIR.item list -> R_syntax.statement list
val script : TransformIR.item list -> string * Document.location list
val result : Host.names -> TransformIR.table -> path:string -> R_syntax.statement

val rows
  :  Host.names
  -> TransformIR.table
  -> computed:string list
  -> path:string
  -> R_syntax.statement

val window
  :  Host.names
  -> TransformIR.table
  -> offset:int
  -> limit:int
  -> path:string
  -> R_syntax.statement

val release : Host.names -> TransformIR.id -> R_syntax.statement
