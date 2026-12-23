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

val entries : (TransformIR.id * TransformIR.expr) list -> TransformIR.expr -> int list

val beside
  :  (TransformIR.id * TransformIR.expr) list
  -> int
  -> (TransformIR.expr * Types.t) list
  -> Types.t list

val closest : string -> string list -> string option
val did_you_mean : string option -> string
val column : int -> Diagnostic.span -> Types.row -> string -> Types.t
val regex : Diagnostic.span -> string -> Regex.t
val constant : Diagnostic.span -> Syntax.literal -> TransformIR.constant
val constant_base : int -> TransformIR.constant -> Types.base
val policy : Syntax.expr -> TransformIR.policy

type setting =
  | Missing of TransformIR.policy
  | Group_missing of TransformIR.policy

val setting : ?span:Diagnostic.span -> string -> string -> setting
val with_setting : Scope.env -> setting -> Scope.env
val to_float : TransformIR.expr -> TransformIR.expr
val converted : TransformIR.expr -> Types.base -> TransformIR.expr

val common
  :  ?allowed:Types.shape list
  -> Diagnostic.span
  -> TransformIR.expr
  -> TransformIR.expr
  -> TransformIR.expr * TransformIR.expr * Types.base

val single_valued : Types.t -> bool
val vector_operator : Syntax.binary -> bool

val annotation
  :  Scope.env
  -> (string * Types.t) list
  -> int
  -> Syntax.annotation
  -> Types.t

val requirement
  :  Scope.env
  -> (string * Types.t) list
  -> int
  -> Syntax.annotation
  -> Interval.t option
