type policy =
  | Skip
  | Keep
  | Error

type form =
  | Summary
  | Window

type call =
  { policy : policy option
  ; source : string
  }

type t =
  { name : string
  ; form : form
  ; calls : call list
  ; bound : float list -> float
  }

type planted =
  { error : string
  ; of_ : t
  ; kind : Columns.kind
  ; right : string
  ; wrong : string
  }

val all : t list
val profiled : t list
val overflowing : t list
val planted : planted list
