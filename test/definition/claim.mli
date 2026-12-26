type policy =
  | Skip
  | Keep
  | Error

type t =
  { reduction : Rupam.Prelude.reduction
  ; bound : float list -> float
  }

type planted =
  { error : string
  ; of_ : t
  ; kind : Columns.kind
  ; wrong : string
  }

val all : t list
val profiled : t list
val planted : planted list
val name : t -> string
val policies : t -> policy list
val expression : t -> policy -> string
