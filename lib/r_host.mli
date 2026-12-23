val names : ?digits:int -> Location.root -> Host.names
val byte_order : string

module Make (_ : Dplyr.TABLES) : sig
  val statements : Host.names -> TransformIR.item list -> R_syntax.statement list

  val script
    :  ?printing:Host.printing
    -> Location.root
    -> TransformIR.item list
    -> string * Document.location list

  val result : Host.names -> TransformIR.table -> path:string -> R_syntax.statement
  val table : Host.names -> TransformIR.table -> R_syntax.expr
end
