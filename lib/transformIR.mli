open Core

type column_id

type join_kind =
  | Inner
  | Left
  | Right
  | Full
  | Anti

type combination =
  | Difference
  | Sum

type relationship =
  | One_to_one
  | Many_to_one
  | One_to_many
  | Many_to_many

type check =
  { condition : string
  ; policy : policy
  ; warn_above : float option
  ; stop_above : float option
  }

type ('t, 'e) relation =
  { source : ('t, 'e) origin
  ; stages_rev : ('t, 'e) staged list
  ; schema : (string * 't) list
  ; rest : 't option
  ; keys : string list list
  ; order : order option
  ; restricted : string list
  ; refinements : (string * Interval.t) list
  ; relations : (string * combination * string * Interval.t) list
  }

and order =
  { sorted : (column_id * direction) list
  ; whole : bool
  ; total : bool
  }

and ('t, 'e) origin =
  | Read of 't file
  | Load of
      { contract : Contract.t
      ; table : Contract.table
      ; file : 't file
      }
  | Bound of id
  | Join of ('t, 'e) pairing
  | Bind_rows of ('t, 'e) relation list
  | Rows of ('t, 'e) literal list
  | Called of ('t, 'e) called

and ('t, 'e) input =
  { id : id
  ; table : ('t, 'e) relation
  }

and ('t, 'e) call =
  | Semi_join of
      { left : ('t, 'e) input
      ; right : ('t, 'e) input
      ; by : (string * string) list
      }

and ('t, 'e) called = private
  { call : ('t, 'e) call
  ; meaning : ('t, 'e) relation
  }

and ('t, 'e) axis =
  | Observed of string list
  | Supplied of
      { name : string
      ; holds : 't
      ; values : 'e
      }

and ('t, 'e) cross =
  { among : (string * 't) list
  ; within : string list
  ; domains : ('t, 'e) axis list
  ; present : bool
  }

and ('t, 'e) literal =
  { column : string
  ; holds : 't
  ; cells : 'e list
  }

and 't file =
  { path : string
  ; location : string
  ; digest : string
  ; format : Input.format
  ; columns : (string * 't) list
  }

and ('t, 'e) pairing =
  { left : ('t, 'e) relation
  ; right : ('t, 'e) relation
  ; on : string list
  ; kind : join_kind
  ; relationship : relationship option
  ; covered : bool
  }

and ('t, 'e) staged =
  { step : ('t, 'e) operation
  ; at : Syntax.span
  }

and ('t, 'e) filling =
  { cell : 'e
  ; beside_missing : bool
  }

and ('t, 'e) operation =
  | Filter of 'e
  | Mutate of
      { name : string
      ; value : 'e
      ; by : string list
      }
  | Select of string list
  | Rename of (string * string) list
  | Summarize of
      { by : string list
      ; measures : (string * 'e) list
      }
  | Arrange of ('e * direction) list
  | Take of int
  | Sample of
      { n : 'e
      ; seed : 'e
      ; by : string list
      }
  | Distinct of string list
  | Pivot_longer of
      { ids : string list
      ; columns : string list
      ; names_to : string
      ; values_to : string
      ; promotes : bool
      }
  | Pivot_wider of
      { ids : string list
      ; names_from : string
      ; values_from : string
      ; levels : string list
      ; fill : ('t, 'e) filling option
      ; discovered : bool
      }
  | Expand of ('t, 'e) cross
  | Complete of
      { grid : ('t, 'e) cross
      ; fill : (string * 'e) list
      ; everywhere : bool
      }
  | Validate of (check * 'e) list
  | Assert_key of string list
  | Assert_present of string list
  | Assert_total of string list
  | Assert_cutoff of
      { place : string
      ; count : int
      ; columns : string list
      }

type ('t, 'e) query =
  | Table of ('t, 'e) relation
  | Lookup of ('t, 'e) relation
  | Pull of ('t, 'e) relation

type totality =
  | Unordered
  | Total
  | Unproved of string list
  | Unprovable

val join_name : join_kind -> string
val relationship_name : relationship -> string
val relationships : (string * relationship) list
val names : ('t, 'e) relation -> string list
val grid_columns : ('t, 'e) cross -> string list
val grid_expressions : ('t, 'e) cross -> 'e list
val stages : ('t, 'e) relation -> ('t, 'e) staged list

val add_stage
  :  Syntax.span
  -> ('t, 'e) operation
  -> ('t, 'e) relation
  -> ('t, 'e) relation

val inputs : ('t, 'e) call -> ('t, 'e) input list
val call_name : ('t, 'e) call -> string

val called : ('t, 'e) call -> meaning:('t, 'e) relation -> ('t, 'e) relation
val performed : ('t, 'e) called -> ('t, 'e) relation

val map_called
  :  (('t, 'e) relation -> ('t, 'e) relation)
  -> ('t, 'e) called
  -> ('t, 'e) called

val table_span : ('t, 'e) relation -> Syntax.span
val distinct_values : ('t, 'e) relation -> string -> ('t, 'e) relation
val column_id : ('t, 'e) relation -> string -> column_id option
val column_name : ('t, 'e) relation -> column_id -> string
val unique : ('t, 'e) relation -> string list -> bool
val sorted_by : ('t, 'e) relation -> string list option
val totality : ?by:string list -> ('t, 'e) relation -> totality
val keep_order : ('t, 'e) relation -> (column_id -> column_id option) -> order option
val project_order : ('t, 'e) relation -> column_id list -> order option
val sources : ('t, 'e) relation -> string list
val files : ('t, 'e) relation -> 't file list
val contracts : ('t, 'e) relation -> string list
val loaded_by : ('t, 'e) relation -> Contract.t list
val exists_table : ('e -> bool) -> ('t, 'e) relation -> bool
val exists : ('e -> bool) -> ('t, 'e) query -> bool
val operands : ('t, 'e) operation -> 'e list
val columns_after : ('t, 'e) operation -> string list -> string list option
val change : ('t, 'e) operation -> Rows.change
val changes : ('t, 'e) query -> Rows.change list
val reads : ('t, 'e) query -> string list

val violation
  :  typed:('e -> Ground.t)
  -> Ground.t
  -> (Ground.t, 'e) query
  -> string option

val map_table : ('e -> 'f) -> ('t, 'e) relation -> ('t, 'f) relation

val convert_table
  :  typ:('s -> 't)
  -> (Rows.t -> 'e -> 'f)
  -> ('s, 'e) relation
  -> ('t, 'f) relation

val map : ('e -> 'f) -> ('t, 'e) query -> ('t, 'f) query
val convert : typ:('s -> 't) -> (Rows.t -> 'e -> 'f) -> ('s, 'e) query -> ('t, 'f) query

val sexp_of_relation
  :  ('t -> Sexplib0.Sexp.t)
  -> ('e -> Sexplib0.Sexp.t)
  -> ('t, 'e) relation
  -> Sexplib0.Sexp.t

val sexp_of_query
  :  ('t -> Sexplib0.Sexp.t)
  -> ('e -> Sexplib0.Sexp.t)
  -> ('t, 'e) query
  -> Sexplib0.Sexp.t
