val make : Syntax.span -> Types.t -> TransformIR.node -> TransformIR.expr
val shape_failure : Diagnostic.span -> Types.use -> Types.use -> 'a
val expect : Diagnostic.span -> Types.t -> Types.t -> unit
val expect_base : Diagnostic.span -> Types.base -> Types.base -> unit
val constrain : Diagnostic.span -> (unit -> 'a) -> 'a
val parts : ?allowed:Types.shape list -> Diagnostic.span -> Types.t -> Types.t

val pointwise
  :  ?shaped:Types.t list
  -> Diagnostic.span
  -> int
  -> Types.t list
  -> Types.base
  -> Types.t

val closest : string -> string list -> string option
val did_you_mean : string option -> string
val column : int -> Diagnostic.span -> Types.row -> string -> Types.t
val exact_float : Diagnostic.span -> string -> float
val constant : Diagnostic.span -> Syntax.literal -> TransformIR.constant
val constant_base : int -> TransformIR.constant -> Types.base
val policy_of : ?span:Diagnostic.span -> TransformIR.policy option -> TransformIR.policy
val policy : Syntax.expr -> TransformIR.policy
val to_float : TransformIR.expr -> TransformIR.expr

val common
  :  ?allowed:Types.shape list
  -> Diagnostic.span
  -> TransformIR.expr
  -> TransformIR.expr
  -> TransformIR.expr * TransformIR.expr * Types.base

val vector_operator : Syntax.binary -> bool
val elementwise : Types.t -> bool
val row_signature : int -> Prelude.row -> Types.t list * Types.t

type operand =
  { value : TransformIR.expr
  ; vectors : bool
  ; strict : bool
  }

val operands
  :  TransformIR.expr
  -> (operand list * (TransformIR.expr list -> TransformIR.node)) option

val builtin_type : int -> Prelude.builtin -> Types.t

val annotation
  :  Scope.env
  -> (string * Types.t) list
  -> int
  -> Syntax.annotation
  -> Types.t
