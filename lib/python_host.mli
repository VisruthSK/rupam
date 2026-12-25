val session_streams : string
val names : ?digits:int -> Location.root -> Host.names
val table : Host.names -> Program.table -> Python_syntax.expr
val statements : Host.names -> Program.item list -> Python_syntax.statement list

val script
  :  ?printing:Host.printing
  -> Location.root
  -> Program.item list
  -> string * Document.location list

val result : Host.names -> Program.table -> path:string -> Python_syntax.statement
