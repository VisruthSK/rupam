type reduction =
  { reduction : Prelude.reduction
  ; input : Program.expr
  ; policy : Program.policy
  ; require_present : bool
  ; drop_missing : bool
  ; missing_if_any : bool
  }

val reduction
  :  checked:bool
  -> Prelude.reduction
  -> Ground.t Program.decision
  -> Program.expr
  -> reduction

val lifted : (Program.id * Program.expr) list -> Program.expr -> Program.expr

type rowwise =
  | Reduction of Prelude.reduction * Ground.t Program.decision * Program.expr
  | Expression of Program.expr

val rowwise : Program.expr list -> Program.expr -> rowwise
val asserts : Program.expr -> bool
val with_asserts : Program.expr -> Program.expr
val table : checked:bool -> Program.table -> Program.table
