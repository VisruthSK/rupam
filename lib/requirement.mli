type kind =
  | Policy
  | Order
  | Group

type t =
  { stamp : int
  ; kind : kind
  ; reduced : Types.t
  ; result : Types.presence_var option
  ; depends : Draft.id list
  ; origin : Syntax.span
  ; reader : string
  ; via : (string * Syntax.span) option
  }

type ledger

val ledger : ?parameters:Draft.id list -> stamp:(unit -> int) -> unit -> ledger
val outside : ledger -> ledger
val raised : ledger -> t list
val remember : ledger -> Draft.id -> Draft.expr -> unit

val reduction
  :  ?result:Types.presence_var
  -> ledger
  -> Syntax.span
  -> Prelude.reduction
  -> Draft.policy option
  -> Draft.expr
  -> Types.t Draft.decision

(** The missing-value decision of a transform that reads a whole column, such as
    [rank], and with [positional] the order it needs. *)
val transform
  :  ledger
  -> Syntax.span
  -> name:string
  -> positional:bool
  -> Draft.policy option
  -> Draft.expr
  -> Types.t Draft.decision

val instantiate
  :  ledger
  -> via:string * Syntax.span
  -> parameters:Draft.id list
  -> arguments:Draft.expr list
  -> copy:(Types.t -> Types.t)
  -> missing:Draft.policy option
  -> t list
  -> Draft.expr
  -> Draft.expr

val close : ledger -> Draft.expr -> Draft.expr
