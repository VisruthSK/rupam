type alignment =
  | Left
  | Right
  | Center
  | After_sign

type sign =
  | Negative_only
  | Always
  | Space

type kind =
  | Default_number
  | Decimal
  | Fixed of int
  | Scientific of int
  | General of int
  | Percent of int
  | Text

type t = private
  { fill : string
  ; alignment : alignment
  ; sign : sign
  ; width : int
  ; grouping : bool
  ; kind : kind
  }

type spec

type number =
  | Int
  | Float
  | Numeric

val parse : string -> (spec, string) result
val requires_integer : spec -> bool
val number : number -> spec -> (t, string) result
val text : spec -> (t, string) result
val python : t -> string
val render_int : t -> Integer.t -> string
val render_float : t -> float -> string
val render_text : t -> string -> string
val sexp_of_t : t -> Sexplib0.Sexp.t
