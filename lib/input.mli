type format =
  | Parquet
  | Csv
  | Tsv
[@@deriving sexp_of]

type physical =
  | Supported of Types.base
  | Beyond_int_range
  | Beyond_whole_seconds
  | Empty
  | Unsupported of string

type missing =
  | Never
  | Only_nan
  | Blank

type column =
  { name : string
  ; typ : physical
  ; missing : missing
  }

val format : string -> format
