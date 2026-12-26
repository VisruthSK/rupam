type policy =
  | Skip
  | Keep
  | Error

type t =
  { name : string
  ; bound : float list -> float
  }

type planted =
  { error : string
  ; of_ : t
  ; wrong : string
  }

val all : t list
val planted : planted list
val policy_name : policy -> string
val expression : t -> policy -> string
