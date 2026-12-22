type parsed =
  | Date_text
  | Primitive_text of Primitive_text.kind

type invalid =
  | Fails
  | Is_missing

type conversion =
  | To_int
  | To_float
  | To_string

val conversion : string -> conversion option
val expected : parsed -> string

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
  | Fold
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
  | Years
  | Parse of parsed * invalid
[@@deriving sexp_of]

type reduction =
  | Sum
  | Mean
  | Median
  | Var
  | Sd
  | Min
  | Max
  | Distinct
  | First
  | Last
  | Count
[@@deriving sexp_of]

type builtin =
  | Row of row
  | Reduction of reduction
  | Coalesce

val missing_is_value : reduction -> bool
val positional : reduction -> bool
val all : (string * builtin) list
val reduction_name : reduction -> string
val find : string -> builtin option
