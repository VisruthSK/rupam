type shape =
  | Scalar
  | Vector
  | Column of Rows.t

type t =
  { base : base
  ; shape : shape option
  ; optional : bool option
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
  | Enum of Types.enumeration
  | Newtype of newtype
  | Arrow of t list * t
  | Nested of t
  | Parameter of
      { stamp : int
      ; kind : Types.kind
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

val of_solved : ?parameter:(int -> Types.base -> unit) -> ?rows:Rows.t -> Types.t -> t
val to_solver : parameter:(int -> Types.kind -> Types.base) -> t -> Types.t
val solver : unit -> t -> Types.t
val closed : (string * t) list -> row
val single : base -> t
val vector : t -> t
val column : Rows.t -> t -> t
val rows : t -> Rows.t option
val beside : t -> t -> t
val optional : t -> t
val required : t -> t
val present : t -> t
val is_optional : t -> bool
val never_optional : t -> bool
val is_vector : t -> bool
val option_value : t -> t option
val vector_element : t -> t option
val element : t -> t
val cell : t -> t
val held : t -> bool
val position : t -> t
val numeric : base -> bool
val display : t -> string
val display_base : base -> string
val sexp_of_t : t -> Sexplib0.Sexp.t
val sexp_of_base : base -> Sexplib0.Sexp.t
val scalar : t -> base
val anything : t
val payload : t -> base

type scale =
  { names : string list
  ; ordered : bool
  }

val scale : t -> scale option
val levels : t -> string list option
val agree : t -> t -> bool
val agree_all : t list -> t list -> bool
val holds : base -> t -> bool
val fits : t list * t -> t list -> t -> bool
