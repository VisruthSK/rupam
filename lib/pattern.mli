val check
  :  Scope.env
  -> int
  -> Syntax.span
  -> Types.t
  -> Syntax.pattern
  -> Draft.pattern * (string * Draft.id * Types.t) list
