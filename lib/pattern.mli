val check
  :  Scope.env
  -> int
  -> Syntax.span
  -> Types.t
  -> Syntax.pattern
  -> TransformIR.pattern * (string * TransformIR.id * Types.t) list
