val vector_window
  :  TransformIR.expr
  -> TransformIR.expr
  -> Python_syntax.expr
  -> Python_syntax.expr

val table
  :  checked:bool
  -> scalar:(TransformIR.expr -> Python_syntax.expr)
  -> name:(TransformIR.id -> string)
  -> path:(string -> Python_syntax.expr)
  -> TransformIR.table
  -> Python_syntax.expr

val parse_date : Python_syntax.expr -> Python_syntax.expr -> Python_syntax.expr
