type kind =
  | Policy
  | Order
  | Group

type t =
  { stamp : int
  ; kind : kind
  ; reduced : Types.t
  ; depends : TransformIR.id list
  ; origin : Syntax.span
  ; reduction : Prelude.reduction
  ; via : (string * Syntax.span) option
  }

type ledger
type mark

val ledger : ?parameters:TransformIR.id list -> stamp:(unit -> int) -> unit -> ledger
val outside : ledger -> ledger
val defining : ledger -> bool
val raised : ledger -> t list
val remember : ledger -> TransformIR.id -> TransformIR.expr -> unit

val reduction
  :  ledger
  -> Syntax.span
  -> Prelude.reduction
  -> TransformIR.policy option
  -> TransformIR.expr
  -> TransformIR.decision

val instantiate
  :  ledger
  -> via:string * Syntax.span
  -> parameters:TransformIR.id list
  -> arguments:TransformIR.expr list
  -> copy:(Types.t -> Types.t)
  -> missing:TransformIR.policy option
  -> t list
  -> TransformIR.expr
  -> TransformIR.expr

val mark : ledger -> mark
val raised_since : ledger -> mark -> kind -> bool
val close : ledger -> TransformIR.expr -> TransformIR.expr
