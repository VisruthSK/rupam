type shape =
  { width : int
  ; bindings : int
  ; depth : int
  }

val base : shape
val csv : shape -> string
val source : file:string -> shape -> string
val inputs : shape -> Rupam.Scope.inputs
