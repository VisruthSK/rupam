type t

type bound =
  { value : float
  ; closed : bool
  }

val top : integral:bool -> t
val point : integral:bool -> float -> t
val above : integral:bool -> closed:bool -> float -> t
val below : integral:bool -> closed:bool -> float -> t
val nonzero : integral:bool -> t
val congruent : modulus:int -> residue:int -> t
val integral : t -> bool
val whole : t -> bool
val whole_values : t
val for_values : integral:bool -> t -> t
val rounded : low:(float -> float) -> high:(float -> float) -> t -> t
val low : t -> bound option
val high : t -> bound option
val is_empty : t -> bool
val is_top : t -> bool
val excludes_zero : t -> bool
val as_point : t -> float option
val meet : t -> t -> t
val join : t -> t -> t
val subset : t -> of_:t -> bool
val negate : t -> t
val abs : t -> t
val add : t -> t -> t
val sub : t -> t -> t
val mul : t -> t -> t
val to_float : t -> t
val modulo : t -> t -> t
val complement : t -> t option
val display : t -> string
val describe : subject:string -> t -> string
val notation : t -> string
