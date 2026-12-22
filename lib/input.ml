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

let format path =
  match String.lowercase_ascii (Filename.extension path) with
  | ".parquet" -> Parquet
  | ".csv" -> Csv
  | ".tsv" | ".tab" -> Tsv
  | extension ->
    Diagnostic.fail Unreadable_input ("Unsupported data file extension " ^ extension)
;;
