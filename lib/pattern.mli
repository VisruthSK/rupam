val check
  :  Scope.env
  -> int
  -> Syntax.span
  -> Types.t
  -> Syntax.pattern
  -> Program.pattern * (string * Program.id * Types.t) list
