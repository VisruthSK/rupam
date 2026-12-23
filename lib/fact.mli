type subject =
  | Column of string
  | Variable of Program.id

type t

val empty : t
val with_rows : nonempty:bool -> t -> t
val with_helpers : (Program.id -> (Program.id list * Program.expr) option) -> t -> t
val with_known : (Program.id -> Interval.t option) -> t -> t
val numeric : Types.t -> bool
val same : subject -> subject -> bool
val subject_of : Program.expr -> subject option
val of_table : Program.table -> t
val columns : t -> (string * Interval.t) list
val relations : t -> (string * Program.combination * string * Interval.t) list
val present_columns : t -> string list
val present_subjects : t -> subject list
val interval : t -> Program.expr -> Interval.t
val assume : t -> Program.expr -> bool -> t
val restrict : t -> subject -> Interval.t -> t

type domain =
  | Nonzero
  | Nonnegative
  | Positive

type obligation =
  | Domain of Program.expr * domain
  | Power of Program.expr * Program.expr

type verdict =
  | Proven
  | Invalid
  | Unknown

val obligation : Program.expr -> obligation list
val operands : obligation -> Program.expr list
val map_obligation : (Program.expr -> Program.expr) -> obligation -> obligation
val check : t -> obligation -> verdict
val requirement_text : obligation -> string
val known_text : t -> obligation -> string
val unproven : Program.expr -> obligation list
val violation : obligation -> Program.expr
val violation_text : obligation -> string
