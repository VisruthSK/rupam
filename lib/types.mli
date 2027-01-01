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
type order_var

type order =
  { enum : string
  ; listing : string list
  ; ordered : bool
  ; reordered : span option
  }

type t =
  { base : base
  ; shape : shape_var
  ; presence : presence_var
  ; order : order_var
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
  { name : string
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
      ; alike : var ref list
      }
  | Link of base

type scheme =
  { quantified : var ref list
  ; indices : index list
  ; body : t
  }

type comparison = Solve.comparison =
  | Whole
  | Item_by_item of Syntax.binary

exception Mismatch
exception Both_vectors of Syntax.binary
exception Shapes of use * use
exception Orders of order * order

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

(** Unify two types whose enums may list their levels in different orders, as [==]
    does. *)
val unify_alike : ?at:span -> base -> base -> unit

val restrict : ?at:span -> shape list -> shape_var -> unit
val merge_shapes : shape_var -> shape_var -> unit
val join_shapes : int -> shape_var list -> shape_var
val join_presence : int -> presence_var list -> presence_var

(** The shape and presence of a comparison of two values. *)
val compare_shapes : comparison -> int -> t -> t -> shape_var * presence_var

(** Whether the value can still be a single value or a vector. *)
val either_shape : t -> bool

(** Whether a function of these types does the same to a vector as to each item. *)
val by_item : t list -> t -> bool

val follow_orders : int -> t list -> order_var
val tie_orders : t -> t -> unit
val fresh_order : int -> order_var
val known_order : order -> order_var
val declared_order : enumeration -> order
val enum_order : t -> order option
val listed : order -> enumeration -> enumeration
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
