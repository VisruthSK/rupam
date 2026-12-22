type t
type result
type draft

type event =
  | Bound of string * string
  | Output of string
  | Value of string * Types.t
  | Table of Page.t
  | Viewed of Syntax.expr * result
  | Schema of int * (string * Types.t) list
  | Typed of Types.t
  | Histogram of string * Arrow_result.summary
  | Bars of string * Arrow_result.frequencies
  | Validated of Validation.t list
  | Inspection_failed of Diagnostic.t

val session_target : Target.t -> Target.t
val create : project:Project.t -> directory:string -> t
val create_exact : project:Project.t -> directory:string -> t
val load : t -> string -> unit
val close : t -> unit
val env : t -> Scope.env
val directory : t -> string
val project : t -> Project.t
val target : t -> Target.t option
val warm : t -> unit
val set_target : t -> Target.t -> origin:string -> unit
val path : t -> string option
val revision : t -> int
val items : t -> TransformIR.item list
val submit : t -> Syntax.item list -> event list
val verify : t -> TransformIR.item list -> unit

(** [running] lets the check run the analysis up to a pivot that takes its columns
    from the data. Without it such a pivot is pending. *)
val check : ?running:bool -> t -> Syntax.item -> TransformIR.item list

val table : ?running:bool -> t -> string -> TransformIR.table

(** An environment whose pivots find their columns by running the analysis here. *)
val discovering : ?started:(Worker.t -> unit) -> t -> Scope.env -> Scope.env

val open_draft : t -> draft
val preview_draft : draft -> string -> result
val cancel_draft : draft -> unit
val reset_cancelled_draft : draft -> unit
val close_draft : draft -> unit
val release_draft : result -> unit
val result : t -> TransformIR.table -> result
val page : ?columns:string list -> result -> offset:int -> limit:int -> Page.t
val column_summary : result -> string -> Arrow_result.profile
val cell : result -> row:int -> string -> Types.t * Arrow_result.value
val total : result -> int
val table_of_result : result -> TransformIR.table
val preview : t -> TransformIR.table -> offset:int -> limit:int -> Page.t

type code =
  | Definition
  | Full
  | Expression

val code : t -> ?mode:code -> Target.t option -> string -> string
val undo : t -> bool
val redo : t -> bool
val save : t -> string -> unit
val lock : t -> Lock.entry

module Dev : sig
  val reset : t -> unit
end
