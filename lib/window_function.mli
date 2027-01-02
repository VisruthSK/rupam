type kind =
  | Reads_a_row
  | Adds_up of { average : bool }

type forms =
  { present : Host_code.t
  ; skips : Host_code.t
  ; keeps : Host_code.t
  }

type native =
  { r : forms
  ; r_vector : forms
  ; polars : forms
  ; takes_order_in_r : bool
  }

type t

val all : t list
val lag : t
val lead : t
val name : t -> string
val kind : t -> kind
val native : t -> native
val so_far : Prelude.reduction -> native option
val sexp_of_t : t -> Sexplib0.Sexp.t
