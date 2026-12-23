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

val with_known : (TransformIR.id -> Interval.t option) -> t -> t
val numeric : Types.t -> bool
val same : subject -> subject -> bool
val subject_of : TransformIR.expr -> subject option
val of_table : TransformIR.table -> t
val columns : t -> (string * Interval.t) list
val relations : t -> (string * TransformIR.combination * string * Interval.t) list
val present_columns : t -> string list
val present_subjects : t -> subject list
val interval : t -> TransformIR.expr -> Interval.t
val assume : t -> TransformIR.expr -> bool -> t
val restrict : t -> subject -> Interval.t -> t

type domain =
  | Nonzero
  | Nonnegative
  | Positive

type obligation =
  | Domain of TransformIR.expr * domain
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

(** The obligations of [e] that its operands' own form does not prove. A session checks
    these on the data. *)
val unproven : TransformIR.expr -> obligation list

(** TRUE where the operands break the obligation. *)
val violation : obligation -> TransformIR.expr

val violation_text : obligation -> string
