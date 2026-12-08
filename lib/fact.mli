type subject =
  | Column of string
  | Variable of TransformIR.id

type t

type proposition =
  { parameters : TransformIR.id list
  ; when_true : t
  ; when_false : t
  ; requires : (TransformIR.id * Interval.t) list
  }

val empty : t
val numeric : Types.t -> bool
val same : subject -> subject -> bool
val subject_of : TransformIR.expr -> subject option
val of_table : TransformIR.table -> t
val columns : t -> (string * Interval.t) list
val relations : t -> (string * string * Interval.t) list
val present_columns : t -> string list
val present_subjects : t -> subject list
val interval_of : t -> subject -> Interval.t option
val interval : t -> TransformIR.expr -> Interval.t

val assume
  :  ?propositions:(TransformIR.id -> proposition option)
  -> t
  -> TransformIR.expr
  -> bool
  -> t

val restrict : t -> subject -> Interval.t -> t

val prove
  :  ?propositions:(TransformIR.id -> proposition option)
  -> TransformIR.id list
  -> TransformIR.expr
  -> proposition

val drop_columns : t -> string list -> t
val keep_columns : t -> string list -> t
val rename_columns : t -> (string -> string) -> t
val set_column : t -> string -> Interval.t -> t
