type scalar =
  | Int
  | Float
  | Bool
  | Text
  | Date

type value =
  | Missing
  | Integer of int
  | Real of float
  | Logical of bool
  | Chars of string
  | Day of int

type column =
  { name : string
  ; scalar : scalar
  ; optional : bool
  }

type table =
  { file : string
  ; columns : column list
  ; rows : value list list
  ; inline : bool
  }

type policy =
  | Skip
  | Keep
  | Error

type reduction =
  | Sum
  | Product
  | Mean
  | Min
  | Max
  | Median
  | Any
  | All
  | Distinct
  | Rows

type binary =
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | Less
  | Less_equal
  | Equal
  | Not_equal
  | And
  | Or

type expr =
  { form : form
  ; result : scalar
  ; nullable : bool
  }

and form =
  | Column of string
  | Literal of value
  | Binary of binary * expr * expr
  | Not of expr
  | Negate of expr
  | If of expr * expr * expr
  | Coalesce of expr * expr
  | Call of string * expr list
  | Shift of expr * int
  | Reduce of reduction * expr option

type join =
  | Inner
  | Left
  | Right
  | Full
  | Semi
  | Anti

type relationship =
  | One_to_one
  | One_to_many
  | Many_to_one
  | Many_to_many

type coverage =
  | Unchecked
  | Covered

type joining =
  { kind : join
  ; right : table
  ; keys : string list
  ; missing : policy option
  ; relationship : relationship
  ; coverage : coverage
  }

type domain =
  | Observed of string list
  | Supplied of string * value list

type combining =
  { domains : domain list
  ; within : string option
  ; completes : ((string * expr) list * bool) option
  ; policy : policy option
  }

type transform =
  | Rank of string option
  | Cumulative_sum
  | Cumulative_mean

type transforming =
  { output : string
  ; transform : transform
  ; input : string
  ; order : (string * bool) list
  ; per : string option
  ; missing : policy option
  }

type widening =
  { names_from : string
  ; values_from : string
  ; levels : string list option
  ; ids : string list option
  ; reduction : string option
  ; fill : expr option
  ; missing : policy option
  }

type verb =
  | Filter of expr * policy option
  | Validate of expr * policy option * string option
  | Mutate of (string * expr) list * string list * policy option
  | Across of string list * string * string list * policy option
  | Select of string list
  | Rename of (string * string) list
  | Arrange of (string * bool) list
  | Distinct of string list * policy option
  | Count of string list * policy option
  | Summarize of (string * expr) list * string list * policy option
  | Join of joining
  | Bind_rows of table
  | Assert_key of string list
  | Head of int
  | Pivot_longer of string list * string * string
  | Pivot_wider of widening
  | Combine of combining
  | Transform of transforming

type program =
  { input : table
  ; verbs : verb list
  }

type ordering =
  | Unordered
  | Sorted of string list

val scalar_name : scalar -> string
val expression : expr -> string
val source : program -> string
val csv : table -> string
val tables : program -> table list
val ordering : program -> ordering
val write : directory:string -> program -> unit
val shrink : program QCheck.Shrink.t
val helper_name : string

val extractions
  :  optional:(program -> string -> bool)
  -> program
  -> (string * program) list

val verb_name : verb -> string
val verb_names : string list
