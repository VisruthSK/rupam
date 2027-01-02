type call =
  { name : string
  ; written : left:string -> right:string -> string
  }

val all : call list
val wrong : call list
val csv : string
val programs : file:string -> call -> string list
