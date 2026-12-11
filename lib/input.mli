type format =
  | Parquet
  | Csv
  | Tsv
[@@deriving sexp_of]

type physical =
  | Supported of Types.base
  | Beyond_int_range
  | Empty
  | Unsupported of string

type column =
  { name : string
  ; typ : physical
  ; nullable : bool
  }

val format : string -> format
val format_name : format -> string
