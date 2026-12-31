type parsed =
  | Date_text
  | Primitive_text of Primitive_text.kind
  | Stored_value of (string * Syntax.literal) list

type invalid =
  | Fails
  | Is_missing

type conversion =
  | To_int
  | To_float
  | To_string
  | To_bool
  | To_date
  | To_time

val conversion : string -> conversion option
val expected : parsed -> string

type row =
  | Abs
  | Sign
  | Floor
  | Ceiling
  | Trunc
  | Round
  | Round_digits
  | Pmin
  | Pmax
  | Present
  | Absent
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
  | Wday
  | Yday
  | Floor_year
  | Floor_month
  | Floor_week
  | Days
  | Months
  | Parse of parsed * invalid
[@@deriving sexp_of]

type combine =
  | Add
  | Multiply
  | Least
  | Greatest
  | Either
  | Both
[@@deriving sexp_of, enumerate]

type reduction =
  | Fold of combine
  | Defined of Definition.t
  | Median
  | Var
  | Distinct
  | First
  | Last
  | Count
[@@deriving sexp_of]

type builtin =
  | Row of row
  | Reduction of reduction
  | Library of Function.t
  | Coalesce

val enum_makers : (string * invalid) list
val enum_maker : string -> invalid option
val former_enum_makers : string list
val enum_reorder : string
val reads_missing : reduction -> bool
val positional : reduction -> bool
val all : (string * builtin) list
val row_name : row -> string

(** Numeric functions that a host with vector arithmetic applies to whole vectors. *)
val arithmetic : row -> bool

val reduction_name : reduction -> string
val find : string -> builtin option
