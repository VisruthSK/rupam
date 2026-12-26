type kind =
  | Any
  | Sortable
  | Comparable
  | Number
  | Date_or_duration
  | Date_or_period

type shape =
  | Scalar
  | Vector
  | Column

type span = Lexing.position * Lexing.position

type use =
  { at : span
  ; allowed : shape list
  }

type index
type shape_var
type presence_var

type t =
  { base : base
  ; shape : shape_var
  ; presence : presence_var
  }

and base =
  | Int
  | Float
  | Bool
  | String
  | Path
  | Date
  | Time
  | Regex
  | Duration
  | Period
  | Tuple of t list
  | Record of row
  | Table of row
  | Variant of string * t list
  | Enum of enumeration
  | Newtype of newtype
  | Arrow of t list * t
  | Nested of t
  | Var of var ref

and enumeration =
  { name : string option
  ; levels : (string * Syntax.literal) list
  ; ordered : bool
  }

and newtype =
  { name : string
  ; holds : base
  ; comparable : bool
  ; within : Interval.t option
  }

and row =
  { fields : (string * t) list
  ; rest : base option
  }

and var =
  | Unbound of
      { level : int
      ; kind : kind
      ; width : index option
      ; stamp : int
      }
  | Link of base

type scheme =
  { quantified : var ref list
  ; indices : index list
  ; body : t
  }

exception Mismatch
exception Shapes of use * use

val every : shape list
val collection : shape list
val fresh_base : ?kind:kind -> int -> base
val widest : int -> base list -> base
val same_width : base -> base -> bool
val has_width : base -> bool
val fresh : ?kind:kind -> int -> t
val fresh_element : int -> t
val single : base -> t
val vector : t -> t
val column : t -> t
val fresh_shape : ?allowed:shape list -> int -> shape_var
val known_shape : shape -> shape_var
val known_presence : bool -> presence_var
val fresh_presence : int -> presence_var
val shape_now : shape_var -> shape option
val presence_now : presence_var -> bool option
val allows : shape_var -> shape -> bool
val mono : t -> scheme
val closed : (string * t) list -> row
val repr : base -> base
val same_enum : enumeration -> enumeration -> bool
val ordered_levels : enumeration -> string
val stored_base : enumeration -> base
val unordered_enum : base -> enumeration option
val needs_order : base -> bool
val representation : base -> base
val optional : t -> t
val present : t -> t
val is_optional : t -> bool
val option_value : t -> t option
val vector_element : t -> t option
val element : t -> t
val scalar : t -> base
val resolve : t -> t
val resolve_row : row -> row
val default : ?numbers:bool -> t -> unit
val default_numbers : t -> unit
val display : ?constant:bool list -> t -> string
val display_base : base -> string
val numeric : base -> bool
val unify : ?at:span -> t -> t -> unit
val unify_base : ?at:span -> base -> base -> unit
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
val parts : ?at:span -> ?allowed:shape list -> t -> t
val generic : int -> t -> bool
val generalize : int -> t -> scheme
val generalize_over : int -> t -> t list -> scheme
val simplify_presences : int -> kept:t list -> unit
val instantiation : int -> scheme -> t -> t
val instantiate : int -> scheme -> t
val field : int -> row -> string -> t option
val known : row -> (string * t) list
val sexp_of_t : t -> Sexplib0.Sexp.t
val sexp_of_base : base -> Sexplib0.Sexp.t
