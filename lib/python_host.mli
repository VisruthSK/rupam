val session_streams : string
val names : ?digits:int -> Location.root -> Host.names
val table : Host.names -> TransformIR.table -> Python_syntax.expr
val statements : Host.names -> TransformIR.item list -> Python_syntax.statement list

val script
  :  ?printing:Host.printing
  -> Location.root
  -> TransformIR.item list
  -> string * Document.location list

val result : Host.names -> TransformIR.table -> path:string -> Python_syntax.statement
