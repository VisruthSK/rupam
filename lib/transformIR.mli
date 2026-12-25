open Core

type column_id

type join_kind =
  | Inner
  | Left
  | Right
  | Full
  | Semi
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

type 'e relation =
  { source : 'e origin
  ; stages_rev : 'e staged list
  ; schema : (string * Types.t) list
  ; rest : Types.base option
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

and 'e origin =
  | Read of file
  | Load of
      { contract : Contract.t
      ; table : Contract.table
      ; file : file
      }
  | Bound of id
  | Join of 'e pairing
  | Bind_rows of 'e relation list
  | Rows of 'e literal list

and 'e axis =
  | Observed of string list
  | Supplied of
      { name : string
      ; holds : Types.t
      ; values : 'e
      }

and 'e cross =
  { among : string list
  ; within : string list
  ; domains : 'e axis list
  ; present : bool
  }

and 'e literal =
  { column : string
  ; holds : Types.t
  ; cells : 'e list
  }

and file =
  { path : string
  ; location : string
  ; digest : string
  ; format : Input.format
  ; columns : (string * Types.t) list
  }

and 'e pairing =
  { left : 'e relation
  ; right : 'e relation
  ; key : string
  ; kind : join_kind
  ; relationship : relationship option
  ; covered : bool
  }

and 'e staged =
  { step : 'e operation
  ; at : Syntax.span
  }

and 'e filling =
  { cell : 'e
  ; beside_missing : bool
  }

and 'e operation =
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
      ; fill : 'e filling option
      ; discovered : bool
      }
  | Expand of 'e cross
  | Complete of
      { grid : 'e cross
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

type 'e query =
  | Table of 'e relation
  | Lookup of 'e relation

type totality =
  | Unordered
  | Total
  | Unproved of string list
  | Unprovable

val join_name : join_kind -> string
val relationship_name : relationship -> string
val relationships : (string * relationship) list
val names : 'e relation -> string list
val grid_columns : 'e cross -> string list
val grid_expressions : 'e cross -> 'e list
val stages : 'e relation -> 'e staged list
val add_stage : Syntax.span -> 'e operation -> 'e relation -> 'e relation
val table_span : 'e relation -> Syntax.span
val distinct_values : 'e relation -> string -> 'e relation
val column_id : 'e relation -> string -> column_id option
val column_name : 'e relation -> column_id -> string
val unique : 'e relation -> string list -> bool
val sorted_by : 'e relation -> string list option
val totality : ?by:string list -> 'e relation -> totality
val keep_order : 'e relation -> (column_id -> column_id option) -> order option
val project_order : 'e relation -> column_id list -> order option
val row : 'e relation -> Types.row
val sources : 'e relation -> string list
val files : 'e relation -> file list
val contracts : 'e relation -> string list
val loaded_by : 'e relation -> Contract.t list
val exists_table : ('e -> bool) -> 'e relation -> bool
val map_table : ('e -> 'e) -> 'e relation -> 'e relation
val exists : ('e -> bool) -> 'e query -> bool
val map : ('e -> 'e) -> 'e query -> 'e query
val sexp_of_relation : ('e -> Sexplib0.Sexp.t) -> 'e relation -> Sexplib0.Sexp.t
val sexp_of_query : ('e -> Sexplib0.Sexp.t) -> 'e query -> Sexplib0.Sexp.t
