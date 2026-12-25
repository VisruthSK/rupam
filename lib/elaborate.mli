val environment
  :  ?inputs:Scope.inputs
  -> directory:string
  -> strict:bool
  -> unit
  -> Scope.env

val definition : string -> Program.policy -> (Program.id * Program.expr) option
val item : Scope.env -> Syntax.item -> Scope.env * Program.item list
val program : Scope.env -> Syntax.item list -> Scope.env * Program.item list
val builtins : unit -> (string * string) list
