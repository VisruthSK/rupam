type row =
  | Abs
  | Sign
  | Sqrt
  | Exp
  | Log
  | Log2
  | Log10
  | Floor
  | Ceiling
  | Trunc
  | Round
  | Round_digits
  | Pmin
  | Pmax
  | Present
  | Absent
  | Length
  | Lower
  | Upper
  | Trim
  | Starts
  | Ends
  | Detect
  | Absolute
  | Size
  | Reverse
  | Sorted
  | Deduplicate
  | Map_each
  | Retain
  | Accumulate
  | Sequence
  | Year_of
  | Month_of
  | Day_of
  | Wday
  | Yday
  | Hour_of
  | Minute_of
  | Second_of
  | Floor_year
  | Floor_month
  | Floor_week
  | Days
  | Months
  | Parse_date
  | Parse_date_or_none
[@@deriving sexp_of]

type combine =
  | Add
  | Multiply
  | Least
  | Greatest
[@@deriving sexp_of, enumerate]

type reduction =
  | Fold of combine
  | Mean
  | Median
  | Var
  | Sd
  | Distinct
  | First
  | Last
  | Count
[@@deriving sexp_of, enumerate]

type builtin =
  | Row of row
  | Reduction of reduction
  | Coalesce

let rows =
  [ "abs", Abs
  ; "sign", Sign
  ; "sqrt", Sqrt
  ; "exp", Exp
  ; "log", Log
  ; "log2", Log2
  ; "log10", Log10
  ; "floor", Floor
  ; "ceiling", Ceiling
  ; "trunc", Trunc
  ; "round", Round
  ; "round", Round_digits
  ; "pmin", Pmin
  ; "pmax", Pmax
  ; "some", Present
  ; "none", Absent
  ; "str_length", Length
  ; "str_to_lower", Lower
  ; "str_to_upper", Upper
  ; "str_trim", Trim
  ; "str_starts", Starts
  ; "str_ends", Ends
  ; "str_detect", Detect
  ; "absolute", Absolute
  ; "length", Size
  ; "rev", Reverse
  ; "sort", Sorted
  ; "unique", Deduplicate
  ; "map", Map_each
  ; "keep", Retain
  ; "reduce", Accumulate
  ; "seq", Sequence
  ; "year", Year_of
  ; "month", Month_of
  ; "day", Day_of
  ; "wday", Wday
  ; "yday", Yday
  ; "hour", Hour_of
  ; "minute", Minute_of
  ; "second", Second_of
  ; "floor_date", Floor_month
  ; "days", Days
  ; "months", Months
  ; "parse_date", Parse_date
  ; "parse_date_or_none", Parse_date_or_none
  ]
;;

let row_name row = fst (List.find (fun (_, r) -> r = row) rows)

let arithmetic = function
  | Abs
  | Sign
  | Sqrt
  | Exp
  | Log
  | Log2
  | Log10
  | Floor
  | Ceiling
  | Trunc
  | Round
  | Round_digits -> true
  | _ -> false
;;

let reduction_name = function
  | Fold Add -> "sum"
  | Fold Multiply -> "prod"
  | Mean -> "mean"
  | Median -> "median"
  | Var -> "var"
  | Sd -> "sd"
  | Fold Least -> "min"
  | Fold Greatest -> "max"
  | Distinct -> "n_distinct"
  | First -> "first"
  | Last -> "last"
  | Count -> "n"
;;

let reductions = List.map (fun r -> reduction_name r, r) all_of_reduction

let missing_is_value = function
  | Distinct | First | Last -> true
  | Fold _ | Mean | Median | Var | Sd | Count -> false
;;

let positional = function
  | First | Last -> true
  | Fold _ | Mean | Median | Var | Sd | Distinct | Count -> false
;;

let scalar = ("coalesce", Coalesce) :: List.map (fun (n, r) -> n, Row r) rows
let all = scalar @ List.map (fun (n, r) -> n, Reduction r) reductions
let find n = List.assoc_opt n all
