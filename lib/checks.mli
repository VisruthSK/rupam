(** What a session verifies while a verb computes a column. Each condition is listed
    once here, with the rows that reach it, and every backend prints the same list.
    Exported code carries none of them. *)

type condition =
  | Int_range of TransformIR.expr
  | Int_sum of TransformIR.expr
  | Finite of TransformIR.expr
  | Date_range of TransformIR.expr
  | Whole_range of TransformIR.expr
  | Parsed of
      { text : TransformIR.expr
      ; value : TransformIR.expr
      ; expected : Prelude.parsed
      }
  | Condition_present of TransformIR.expr
  | Values_present of TransformIR.expr
  | In_domain of Fact.obligation

type t =
  { condition : condition
  ; rows : TransformIR.expr list (** Holds only at rows where all of these are TRUE. *)
  ; groups : TransformIR.expr list list
    (** Holds only in groups where, for each list, some row makes all of it TRUE. *)
  }

(** [stops e] leaves out a subexpression that the backend evaluates, and verifies,
    outside the table. The conditions come in evaluation order. *)
val conditions
  :  each_row:bool
  -> stops:(TransformIR.expr -> bool)
  -> TransformIR.expr
  -> t list

val domain_conditions : stops:(TransformIR.expr -> bool) -> TransformIR.grid -> t list
