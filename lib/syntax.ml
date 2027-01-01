open Sexplib0.Sexp_conv

type span = Lexing.position * Lexing.position

let sexp_of_span ((start, finish) : span) =
  let point (p : Lexing.position) =
    Printf.sprintf "%d:%d" p.pos_lnum (p.pos_cnum - p.pos_bol + 1)
  in
  Sexplib0.Sexp.Atom (point start ^ "-" ^ point finish)
;;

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

let label_name = function
  | Plain name | Quoted name -> name
;;

let argument_label = function
  | Configures label | Defines label -> label
;;

type tap =
  | Print
  | View
  | Schema
  | Hist
  | Bar
[@@deriving sexp_of]

let taps = [ "print", Print; "view", View; "schema", Schema; "hist", Hist; "bar", Bar ]
let tap_name tap = fst (List.find (fun (_, t) -> t = tap) taps)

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

let type_arguments = [ "schema" ]

let american name =
  match name with
  | "summarise" -> "summarize"
  | "standardise" -> "standardize"
  | "normalise" -> "normalize"
  | "categorise" -> "categorize"
  | "colour" -> "color"
  | "colours" -> "colors"
  | "column_names" -> "col_names"
  | name -> name
;;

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

let sexp_of_parameter { name; annotation; pack } =
  let name = Sexplib0.Sexp.Atom (if pack then "..." ^ name else name) in
  match annotation with
  | None -> name
  | Some a -> Sexplib0.Sexp.List [ name; sexp_of_annotation a ]
;;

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

let literal_text = function
  | Int s | Float s -> s
  | Text s -> Display.literal s
  | Date s -> Display.date_literal s
  | Time s -> Display.time_literal s
  | Regex s -> Display.regex_literal s
  | Bool true -> "TRUE"
  | Bool false -> "FALSE"
  | Absent -> "None"
;;

let unary_symbol = function
  | Negate -> "-"
  | Not -> "not"
;;

let binary_verb = function
  | Add -> "add"
  | Sub -> "subtract"
  | Mul -> "multiply"
  | Div | Mod -> "divide"
  | Less | Greater | Less_equal | Greater_equal | Equal | Not_equal | Approx -> "compare"
  | Power | And | Or -> "combine"
;;

let binary_symbol = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Mod -> "%"
  | Power -> "^"
  | Less -> "<"
  | Greater -> ">"
  | Less_equal -> "<="
  | Greater_equal -> ">="
  | Equal -> "=="
  | Not_equal -> "!="
  | Approx -> "~="
  | And -> "and"
  | Or -> "or"
;;

let piece f = function
  | Slot s -> Slot { s with value = f s.value }
  | (Text_piece _ | Placeholder _) as piece -> piece
;;

let map f x =
  let arm a = { a with guard = Option.map f a.guard; body = f a.body } in
  let form =
    match x.form with
    | Match (s, arms) -> Match (f s, List.map arm arms)
    | Interpolate pieces -> Interpolate (List.map (piece f) pieces)
    | Path pieces -> Path (List.map (piece f) pieces)
    | Member (a, b) -> Member (f a, f b)
    | Annotated (a, t) -> Annotated (f a, t)
    | Type_literal _ as form -> form
    | Tuple xs -> Tuple (List.map f xs)
    | List xs -> List (List.map f xs)
    | Record fs -> Record (List.map (fun (n, v) -> n, f v) fs)
    | Local (n, a, b) -> Local (n, f a, f b)
    | Set (setting, value, body) -> Set (setting, value, f body)
    | Assert (condition, message, body) -> Assert (f condition, f message, f body)
    | Field (a, n) -> Field (f a, n)
    | Call (g, args) -> Call (f g, List.map (fun (n, v) -> n, f v) args)
    | Pipe (a, b) -> Pipe (f a, f b)
    | Formula (a, b) -> Formula (Option.map f a, f b)
    | Range (a, b) -> Range (f a, f b)
    | Binary (op, a, b) -> Binary (op, f a, f b)
    | Fallback (a, b) -> Fallback (f a, f b)
    | Sequence r -> Sequence { r with first = f r.first; last = f r.last }
    | Index (x, Element i) -> Index (f x, Element (f i))
    | Index (x, From (i, edge)) -> Index (f x, From (f i, edge))
    | Index (x, Upto (i, edge)) -> Index (f x, Upto (f i, edge))
    | Last -> Last
    | Tap (t, args) -> Tap (t, List.map (fun (n, x) -> n, f x) args)
    | Match_present (x, arms) -> Match_present (f x, List.map arm arms)
    | Chain (a, links) -> Chain (f a, List.map (fun (op, x) -> op, f x) links)
    | Unary (op, a) -> Unary (op, f a)
    | If (c, a, b) -> If (f c, f a, f b)
    | Lambda (ps, b) -> Lambda (ps, f b)
    | (Name _ | Spread _ | Others | Literal _) as form -> form
  in
  { x with form }
;;

let rec iter f x =
  f x;
  ignore
    (map
       (fun child ->
          iter f child;
          child)
       x)
;;

type comment =
  { line : int
  ; text : string
  }
