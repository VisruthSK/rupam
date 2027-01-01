val make : Syntax.span -> Types.t -> Draft.node -> Draft.expr
val shape_failure : Diagnostic.span -> Types.use -> Types.use -> 'a
val expect : Diagnostic.span -> Types.t -> Types.t -> unit
val table_in_cell : Diagnostic.span -> 'a
val expect_base : Diagnostic.span -> Types.base -> Types.base -> unit
val expect_alike : Diagnostic.span -> Types.base -> Types.base -> unit
val constrain : Diagnostic.span -> (unit -> 'a) -> 'a
val parts : ?allowed:Types.shape list -> Diagnostic.span -> Types.t -> Types.t
val followed : Diagnostic.span -> int -> Types.t list -> Types.order_var
val tied : Diagnostic.span -> Types.t -> Types.t -> unit

val pointwise
  :  ?shaped:Types.t list
  -> ?ordered_as:Types.t list
  -> Diagnostic.span
  -> int
  -> Types.t list
  -> Types.base
  -> Types.t

val entries : (Draft.id * Draft.expr) list -> Draft.expr -> int list

val beside
  :  (string * Scope.defined) list
  -> (Draft.id * Draft.expr) list
  -> int
  -> (Draft.expr * Types.t) list
  -> Types.t list

val closest : string -> string list -> string option
val did_you_mean : string option -> string
val column : int -> Diagnostic.span -> Types.row -> string -> Types.t
val regex : Diagnostic.span -> string -> Regex.t
val constant : Diagnostic.span -> Syntax.literal -> Draft.constant
val constant_base : int -> Draft.constant -> Types.base
val policy : Syntax.expr -> Draft.policy

type setting =
  | Missing of Draft.policy
  | Group_missing of Draft.policy

val setting : ?span:Diagnostic.span -> string -> string -> setting
val with_setting : Scope.env -> setting -> Scope.env
val to_float : Draft.expr -> Draft.expr
val converted : Draft.expr -> Types.base -> Draft.expr
val wrapped : Draft.expr -> Types.newtype -> Draft.expr
val unwrapped : Draft.expr -> Draft.expr
val ordered : Draft.expr -> Draft.expr
val constructor : Scope.env -> Syntax.span -> Syntax.constructor -> Scope.binding option
val deconstruct : string -> string list -> Syntax.expr -> string * Syntax.expr

val common
  :  ?allowed:Types.shape list
  -> ?alike:bool
  -> Diagnostic.span
  -> Draft.expr
  -> Draft.expr
  -> Draft.expr * Draft.expr * Types.base

val text_is_not_a_level : Scope.env -> Syntax.span -> Types.enumeration -> string -> 'a

(** Reject text where a value of the enum belongs, naming the constructor to write. *)
val text_beside_enum : Scope.env -> Types.base -> Draft.expr -> unit

val single_valued : Types.t -> bool

(** Whether values of the type are built from others, such as records and lists. *)
val composite : Types.t -> bool

(** Whether [==] of the two types surely takes each side as one value. *)
val compares_wholes : Types.t -> Types.t -> bool

val comparison_kind : Syntax.binary -> Types.comparison option
val comparison : Syntax.span -> int -> Types.comparison -> Types.t -> Types.t -> Types.t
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
