(** What a session verifies while a verb computes a column. Each condition is listed
    once here, with the rows that reach it, and every backend prints the same list.
    Exported code carries none of them. *)

type condition =
  | Int_range of Program.expr
  | Int_sum of Program.expr
  | Finite of Program.expr
  | Date_range of Program.expr
  | Whole_range of Program.expr
  | Parsed of
      { text : Program.expr
      ; value : Program.expr
      ; expected : Prelude.parsed
      }
  | Condition_present of Program.expr
  | Values_present of Program.expr
  | In_domain of Ground.t Fact.obligation
  | In_match of
      { call : Program.expr
      ; inside : t
      }

and t =
  { condition : condition
  ; rows : Program.expr list (** Holds only at rows where all of these are TRUE. *)
  ; groups : Program.expr list list
    (** Holds only in groups where, for each list, some row makes all of it TRUE. *)
  }

(** [stops e] leaves out a subexpression that the backend evaluates, and verifies,
    outside the table. The conditions come in evaluation order. *)
val conditions : each_row:bool -> stops:(Program.expr -> bool) -> Program.expr -> t list

val map : (Program.expr -> Program.expr) -> t -> t
val domain_conditions : stops:(Program.expr -> bool) -> Program.grid -> t list
