val vector_window
  :  Program.expr
  -> Program.expr
  -> Python_syntax.expr
  -> Python_syntax.expr

val table
  :  checked:bool
  -> scalar:(Program.expr -> Python_syntax.expr)
  -> name:(Program.id -> string)
  -> path:(string -> Python_syntax.expr)
  -> Program.table
  -> Python_syntax.expr

val written : Python_syntax.expr list -> Host_code.t -> Python_syntax.expr
val parse_date : Python_syntax.expr -> Python_syntax.expr -> Python_syntax.expr
