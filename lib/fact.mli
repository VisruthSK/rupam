type subject =
  | Column of string
  | Variable of TransformIR.id

type t

val empty : t
val with_rows : nonempty:bool -> t -> t

val with_helpers
  :  (TransformIR.id -> (TransformIR.id list * TransformIR.expr) option)
  -> t
  -> t

val numeric : Types.t -> bool
val same : subject -> subject -> bool
val subject_of : TransformIR.expr -> subject option
val of_table : TransformIR.table -> t
val columns : t -> (string * Interval.t) list
val relations : t -> (string * TransformIR.combination * string * Interval.t) list
val present_columns : t -> string list
val present_subjects : t -> subject list
val interval_of : t -> subject -> Interval.t option
val interval : t -> TransformIR.expr -> Interval.t
val assume : t -> TransformIR.expr -> bool -> t
val restrict : t -> subject -> Interval.t -> t

type obligation =
  | Within of TransformIR.expr * Interval.t
  | Power of TransformIR.expr * TransformIR.expr

type verdict =
  | Proven
  | Invalid
  | Unknown

val obligation : TransformIR.expr -> obligation list
val operands : obligation -> TransformIR.expr list
val map_obligation : (TransformIR.expr -> TransformIR.expr) -> obligation -> obligation
val check : t -> obligation -> verdict
val requirement_text : obligation -> string
val known_text : t -> obligation -> string
val drop_columns : t -> string list -> t
val keep_columns : t -> string list -> t
val rename_columns : t -> (string -> string) -> t
val set_column : t -> string -> Interval.t -> t
