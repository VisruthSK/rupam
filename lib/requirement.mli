type kind =
  | Policy
  | Order
  | Group

type t =
  { stamp : int
  ; kind : kind
  ; reduced : Types.t
  ; result : Types.presence_var option
  ; depends : Program.id list
  ; origin : Syntax.span
  ; reader : string
  ; via : (string * Syntax.span) option
  }

type ledger

val ledger : ?parameters:Program.id list -> stamp:(unit -> int) -> unit -> ledger
val outside : ledger -> ledger
val raised : ledger -> t list
val remember : ledger -> Program.id -> Program.expr -> unit

val reduction
  :  ?result:Types.presence_var
  -> ledger
  -> Syntax.span
  -> Prelude.reduction
  -> Program.policy option
  -> Program.expr
  -> Program.decision

(** The missing-value decision of a transform that reads a whole column, such as
    [rank], and with [positional] the order it needs. *)
val transform
  :  ledger
  -> Syntax.span
  -> name:string
  -> positional:bool
  -> Program.policy option
  -> Program.expr
  -> Program.decision

val instantiate
  :  ledger
  -> via:string * Syntax.span
  -> parameters:Program.id list
  -> arguments:Program.expr list
  -> copy:(Types.t -> Types.t)
  -> missing:Program.policy option
  -> t list
  -> Program.expr
  -> Program.expr

val close : ledger -> Program.expr -> Program.expr
