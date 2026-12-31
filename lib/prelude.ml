open Sexplib0.Sexp_conv

type parsed =
  | Date_text
  | Primitive_text of Primitive_text.kind
  | Stored_value of (string * Syntax.literal) list
[@@deriving sexp_of]

type invalid =
  | Fails
  | Is_missing
[@@deriving sexp_of]

type conversion =
  | To_int
  | To_float
  | To_string
  | To_bool
  | To_date
  | To_time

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
[@@deriving sexp_of, enumerate]

type builtin =
  | Row of row
  | Reduction of reduction
  | Coalesce

let parsers =
  List.concat_map
    (fun (name, parsed) ->
       [ name, Parse (parsed, Fails); name ^ "_or_none", Parse (parsed, Is_missing) ])
    [ "parse_date", Date_text
    ; "parse_int", Primitive_text Int
    ; "parse_float", Primitive_text Float
    ; "parse_bool", Primitive_text Bool
    ]
;;

let enum_makers = [ "as_enum", Fails; "as_enum_or_none", Is_missing; "as_factor", Fails ]
let enum_maker name = List.assoc_opt name enum_makers
let former_enum_makers = [ "parse_enum"; "parse_enum_or_none" ]
let enum_reorder = "enum_reorder"

let conversion = function
  | "Int" -> Some To_int
  | "Float" -> Some To_float
  | "String" -> Some To_string
  | "Bool" -> Some To_bool
  | "Date" -> Some To_date
  | "Time" -> Some To_time
  | _ -> None
;;

let expected = function
  | Date_text -> "a date in the given format"
  | Primitive_text kind -> Primitive_text.expected kind
  | Stored_value _ -> "a stored value of the enum"
;;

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
  ]
  @ parsers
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
  | Defined d -> d.name
  | Median -> "median"
  | Var -> "var"
  | Fold Least -> "min"
  | Fold Greatest -> "max"
  | Fold Either -> "any"
  | Fold Both -> "all"
  | Distinct -> "n_distinct"
  | First -> "first"
  | Last -> "last"
  | Count -> "n"
;;

let reductions = List.map (fun r -> reduction_name r, r) all_of_reduction

let reads_missing = function
  | Fold (Either | Both) | Distinct | First | Last -> true
  | Fold (Add | Multiply | Least | Greatest) | Defined _ | Median | Var | Count -> false
;;

let positional = function
  | First | Last -> true
  | Fold _ | Defined _ | Median | Var | Distinct | Count -> false
;;

let scalar = ("coalesce", Coalesce) :: List.map (fun (n, r) -> n, Row r) rows
let all = scalar @ List.map (fun (n, r) -> n, Reduction r) reductions
let find n = List.assoc_opt n all
