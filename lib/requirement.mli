type kind =
  | Policy
  | Order
  | Group

type t =
  { stamp : int
  ; kind : kind
  ; reduced : Types.t
  ; result : Types.presence_var option
  ; depends : TransformIR.id list
  ; origin : Syntax.span
  ; reader : string
  ; via : (string * Syntax.span) option
  }

type ledger

val ledger : ?parameters:TransformIR.id list -> stamp:(unit -> int) -> unit -> ledger
val outside : ledger -> ledger
val raised : ledger -> t list
val remember : ledger -> TransformIR.id -> TransformIR.expr -> unit

val reduction
  :  ?result:Types.presence_var
  -> ledger
  -> Syntax.span
  -> Prelude.reduction
  -> TransformIR.policy option
  -> TransformIR.expr
  -> TransformIR.decision

(** The missing-value decision of a transform that reads a whole column, such as
    [rank], and with [positional] the order it needs. *)
val transform
  :  ledger
  -> Syntax.span
  -> name:string
  -> positional:bool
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

val close : ledger -> TransformIR.expr -> TransformIR.expr
