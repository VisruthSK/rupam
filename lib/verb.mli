type t =
  | Filter
  | Mutate
  | Select
  | Rename
  | Summarize
  | Count
  | Arrange
  | Slice_head
  | Distinct
  | Assert_key
  | Pivot_longer
  | Pivot_wider
  | Join of TransformIR.join_kind

type output =
  | Print
  | Write_parquet

type declaration =
  { name : string
  ; usage : string
  ; options : string list
  ; cases : string list
  }

val all : t list
val outputs : output list
val declaration : t -> declaration
val output : output -> declaration
val name : t -> string
val names : string list
val find : string -> t option
