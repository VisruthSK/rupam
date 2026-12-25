val names : ?digits:int -> Location.root -> Host.names
val byte_order : string

module Make (_ : Dplyr.TABLES) : sig
  val statements : Host.names -> Program.item list -> R_syntax.statement list

  val script
    :  ?printing:Host.printing
    -> Location.root
    -> Program.item list
    -> string * Document.location list

  val result : Host.names -> Program.table -> path:string -> R_syntax.statement
  val table : Host.names -> Program.table -> R_syntax.expr
end
