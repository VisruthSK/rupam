type subject =
  | Column of string
  | Variable of Grammar.id

type 't t

val draft : Types.t t
val solved : Ground.t t
val with_rows : nonempty:bool -> 't t -> 't t

val with_helpers
  :  (Grammar.id -> (Grammar.id list * 't Grammar.tree) option)
  -> 't t
  -> 't t

val with_known : (Grammar.id -> Interval.t option) -> 't t -> 't t
val numeric : 't t -> 't -> bool
val same : subject -> subject -> bool
val subject_of : 't t -> 't Grammar.tree -> subject option
val of_table : Draft.table -> Types.t t
val columns : 't t -> (string * Interval.t) list
val relations : 't t -> (string * Grammar.combination * string * Interval.t) list
val present_columns : 't t -> string list
val present_subjects : 't t -> subject list
val interval : 't t -> 't Grammar.tree -> Interval.t
val assume : 't t -> 't Grammar.tree -> bool -> 't t
val restrict : 't t -> subject -> Interval.t -> 't t

type domain = Function.domain =
  | Nonzero
  | Nonnegative
  | Positive

type 't obligation =
  | Domain of 't Grammar.tree * domain
  | Divisor of
      { dividend : 't Grammar.tree
      ; divisor : 't Grammar.tree
      }
  | Power of 't Grammar.tree * 't Grammar.tree
  | Row_exists of
      { read : 't Grammar.tree
      ; place : 't Grammar.tree
      ; offset : 't Grammar.tree
      }

type verdict =
  | Proven
  | Invalid
  | Unknown

val obligation : 't Grammar.tree -> 't obligation list
val operands : 't obligation -> 't Grammar.tree list
val domain : 't obligation -> ('t Grammar.tree * domain) option

val map_obligation
  :  ('t Grammar.tree -> 't Grammar.tree)
  -> 't obligation
  -> 't obligation

val check : 't t -> 't obligation -> verdict
val requirement_text : 't t -> 't obligation -> string
val known_text : 't t -> 't obligation -> string

val unproven
  :  ?values:(Program.id -> Program.expr option)
  -> Program.expr
  -> Ground.t obligation list

val violation : Ground.t obligation -> Program.expr
val violation_text : Ground.t obligation -> string
