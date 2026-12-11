type shape =
  { width : int
  ; bindings : int
  ; depth : int
  }

val base : shape
val name : shape -> string
val columns : shape -> Rupam.Input.column list
val csv : shape -> string
val source : file:string -> shape -> string
val inputs : shape -> Rupam.Scope.inputs
