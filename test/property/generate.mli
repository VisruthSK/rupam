val literal : Generated.scalar -> Generated.expr QCheck.Gen.t

val expression
  :  Generated.column list
  -> Generated.scalar
  -> int
  -> Generated.expr QCheck.Gen.t

val program : Generated.program QCheck.Gen.t
