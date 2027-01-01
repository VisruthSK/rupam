type span = Lexing.position * Lexing.position

val sexp_of_span : span -> Sexplib0.Sexp.t

type reference =
  | Bare
  | Lexical
  | Column
[@@deriving sexp_of]

type label =
  | Plain of string
  | Quoted of string
[@@deriving sexp_of]

type argument =
  | Configures of label
  | Defines of label
[@@deriving sexp_of]

val label_name : label -> string
val argument_label : argument -> label

type tap =
  | Print
  | View
  | Schema
  | Hist
  | Bar
[@@deriving sexp_of]

val taps : (string * tap) list
val tap_name : tap -> string

type literal =
  | Int of string
  | Float of string
  | Text of string
  | Bool of bool
  | Date of string
  | Time of string
  | Regex of string
  | Absent
[@@deriving sexp_of]

type unary =
  | Negate
  | Not
[@@deriving sexp_of]

type binary =
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | Power
  | Less
  | Greater
  | Less_equal
  | Greater_equal
  | Equal
  | Not_equal
  | Approx
  | And
  | Or
[@@deriving sexp_of]

type constructor =
  { owner : string option
  ; tag : string
  }
[@@deriving sexp_of]

type pattern =
  | Precord of string list
  | Wildcard
  | Bind of string
  | Tag of constructor * pattern list
  | Ptuple of pattern list
  | Pliteral of literal
  | Prange of range
  | Palt of pattern list
  | Pas of string * pattern
[@@deriving sexp_of]

and range =
  { low : bound option
  ; high : bound option
  }

and bound =
  { value : literal
  ; edge : edge
  }

and edge =
  { closed : bool
  ; marked : bool
  }

type annotation =
  | Arow of (string * annotation) list * string option
  | Atuple of annotation list
  | Alist of annotation
  | Aarrow of annotation * annotation
  | Named of string * annotation list
  | Optional of annotation
  | Refined of annotation * refinement

and refinement =
  | Within of range
  | Compared of comparison * literal
  | Excludes of literal

and comparison =
  | Above
  | At_least
  | Below
  | At_most
[@@deriving sexp_of]

type variant =
  { constructor : string
  ; fields : (string * annotation) list
  ; stored : literal option
  }
[@@deriving sexp_of]

val american : string -> string
val type_arguments : string list

type expr =
  { form : form
  ; span : span
  }
[@@deriving sexp_of]

and interval =
  { first : expr
  ; first_edge : edge
  ; last : expr
  ; last_edge : edge
  }

and index =
  | Element of expr
  | From of expr * edge
  | Upto of expr * edge

and arm =
  { pattern : pattern
  ; guard : expr option
  ; body : expr
  }

and piece =
  | Text_piece of string
  | Placeholder of placeholder
  | Slot of slot

and placeholder =
  { at : span
  ; name : string
  }

and slot =
  { value : expr
  ; format : string option
  ; echo : string option
  ; written : string
  }

and form =
  | Interpolate of piece list
  | Path of piece list
  | Match of expr * arm list
  | Member of expr * expr
  | Annotated of expr * annotation
  | Type_literal of annotation
  | Name of reference * string
  | Tuple of expr list
  | List of expr list
  | Record of (string * expr) list
  | Local of string * expr * expr
  | Set of string * string * expr
  | Assert of expr * expr * expr
  | Literal of literal
  | Field of expr * string
  | Call of expr * (argument option * expr) list
  | Pipe of expr * expr
  | Formula of expr option * expr
  | Range of expr * expr
  | Binary of binary * expr * expr
  | Chain of expr * (binary * expr) list
  | Fallback of expr * expr
  | Sequence of interval
  | Index of expr * index
  | Last
  | Tap of tap * (argument option * expr) list
  | Match_present of expr * arm list
  | Unary of unary * expr
  | If of expr * expr * expr
  | Lambda of string list * expr
  | Spread of string
  | Others

type parameter =
  { name : string
  ; annotation : annotation option
  ; pack : bool
  }

type declaration =
  | Alias of string * string list * annotation
  | Type of string * string list * variant list * string list
  | Newtype of string * annotation * string list
  | Import of string * string
  | Contract of string * string
  | Setting of string * string
  | Let of string * parameter list option * expr
  | Evaluate of expr
[@@deriving sexp_of]

type item =
  { declaration : declaration
  ; span : span
  }
[@@deriving sexp_of]

val literal_text : literal -> string
val unary_symbol : unary -> string
val binary_verb : binary -> string
val binary_symbol : binary -> string
val map : (expr -> expr) -> expr -> expr
val iter : (expr -> unit) -> expr -> unit

type comment =
  { line : int
  ; text : string
  }
