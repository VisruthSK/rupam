val environment
  :  ?inputs:Scope.inputs
  -> directory:string
  -> strict:bool
  -> unit
  -> Scope.env

val definition : string -> Program.policy -> (Program.id * Program.expr) option

val window_definition
  :  Window_function.t
  -> element:Types.base
  -> Program.policy
  -> Program.id list * Program.expr

val item : Scope.env -> Syntax.item -> Scope.env * Program.item list
val program : Scope.env -> Syntax.item list -> Scope.env * Program.item list
val builtins : unit -> (string * string) list
