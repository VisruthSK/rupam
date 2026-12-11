val table : file:string -> Program.table QCheck.Gen.t
val expression : Program.column list -> Program.scalar -> int -> Program.expr QCheck.Gen.t
val program : Program.program QCheck.Gen.t
