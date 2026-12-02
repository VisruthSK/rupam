type kind =
  | Any
  | Number

type shape =
  | Scalar
  | Vector
  | Column

type span = Lexing.position * Lexing.position

type use =
  { at : span
  ; allowed : shape list
  }

type shape_var
type presence_var

type t =
  | Int
  | Float
  | Bool
  | String
  | Date
  | Duration
  | Period
  | Option of t
  | List of t
  | Column of t
  | Tuple of t list
  | Record of row
  | Table of row
  | Variant of string * t list
  | Arrow of t list * t
  | Var of var ref
  | Shaped of shape_var * t
  | Maybe of presence_var * t

and row =
  { fields : (string * t) list
  ; rest : t option
  }

and var =
  | Unbound of
      { level : int
      ; kind : kind
      }
  | Link of t

type scheme =
  { quantified : var ref list
  ; shapes : shape_var list
  ; presences : presence_var list
  ; body : t
  }

type parts =
  { shape : shape_var
  ; presence : presence_var
  ; value : t
  }

exception Mismatch
exception Shapes of use * use

val every : shape list
val collection : shape list
val fresh : ?kind:kind -> int -> t
val fresh_shape : ?allowed:shape list -> int -> shape_var
val known_shape : shape -> shape_var
val known_presence : bool -> presence_var
val fresh_presence : int -> presence_var
val shape_now : shape_var -> shape option
val presence_now : presence_var -> bool option
val allows : shape_var -> shape -> bool
val mono : t -> scheme
val closed : (string * t) list -> row
val repr : t -> t
val optional : t -> t
val present : t -> t
val is_optional : t -> bool
val element : t -> t
val scalar : t -> t
val resolve : t -> t
val resolve_row : row -> row
val default : ?numbers:bool -> t -> unit
val default_numbers : t -> unit
val display : t -> string
val numeric : t -> bool
val unify : ?at:span -> t -> t -> unit
val restrict : ?at:span -> shape list -> shape_var -> unit
val merge_shapes : shape_var -> shape_var -> unit
val join_shapes : int -> shape_var list -> shape_var
val join_presence : int -> presence_var list -> presence_var
val at_most : presence_var -> presence_var -> unit

val select_presence
  :  presence_var
  -> by:shape_var
  -> column:presence_var
  -> other:presence_var
  -> unit

val set_presence : presence_var -> bool -> unit
val parts : ?at:span -> ?allowed:shape list -> int -> t -> parts
val assemble : parts -> t
val generic : int -> t -> bool
val generalize : int -> t -> scheme
val generalize_over : int -> t -> t list -> scheme
val instantiation : int -> scheme -> t -> t
val instantiate : int -> scheme -> t
val field : int -> row -> string -> t option
val known : row -> (string * t) list
val sexp_of_t : t -> Sexplib0.Sexp.t
