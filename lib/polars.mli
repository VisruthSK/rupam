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

val filled : Python_syntax.expr list -> Host_code.t -> Python_syntax.expr
val parse_date : Python_syntax.expr -> Python_syntax.expr -> Python_syntax.expr
val positional : Python_syntax.expr list -> Python_syntax.argument list

val expression
  :  ?fields:(int * Python_syntax.expr) list
  -> checked:bool
  -> scalar:(Program.expr -> Python_syntax.expr)
  -> Program.expr
  -> Python_syntax.expr

val replaced
  :  checked:bool
  -> scalar:(Program.expr -> Python_syntax.expr)
  -> span:Syntax.span
  -> every:bool
  -> Python_syntax.expr
  -> Replacement.t
  -> Python_syntax.expr

val broken
  :  ?fields:(int * Python_syntax.expr) list
  -> scalar:(Program.expr -> Python_syntax.expr)
  -> Checks.condition
  -> Python_syntax.expr
