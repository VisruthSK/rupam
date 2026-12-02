val make : Syntax.span -> Types.t -> TransformIR.node -> TransformIR.expr
val shape_failure : Diagnostic.span -> Types.use -> Types.use -> 'a
val expect : Diagnostic.span -> Types.t -> Types.t -> unit
val constrain : Diagnostic.span -> (unit -> 'a) -> 'a
val parts : ?allowed:Types.shape list -> Diagnostic.span -> int -> Types.t -> Types.parts
val closest : string -> string list -> string option
val did_you_mean : string option -> string
val column : int -> Diagnostic.span -> Types.row -> string -> Types.t
val exact_float : Diagnostic.span -> string -> float
val constant : Diagnostic.span -> Syntax.literal -> TransformIR.constant
val to_float : int -> TransformIR.expr -> TransformIR.expr

val common
  :  ?allowed:Types.shape list
  -> int
  -> Diagnostic.span
  -> TransformIR.expr
  -> TransformIR.expr
  -> TransformIR.expr * TransformIR.expr * Types.t

val vector_operator : Syntax.binary -> bool
val elementwise : Types.t -> bool
val row_signature : int -> Prelude.row -> Types.t list * Types.t
val builtin_type : int -> Prelude.builtin -> Types.t

val annotation
  :  Scope.env
  -> (string * Types.t) list
  -> int
  -> Syntax.annotation
  -> Types.t
