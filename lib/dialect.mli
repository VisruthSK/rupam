type reduction =
  { reduction : Prelude.reduction
  ; input : TransformIR.expr
  ; policy : TransformIR.policy
  ; require_present : bool
  ; drop_missing : bool
  ; missing_if_any : bool
  }

val reduction
  :  checked:bool
  -> Prelude.reduction
  -> TransformIR.decision
  -> TransformIR.expr
  -> reduction

val lifted
  :  (TransformIR.id * TransformIR.expr) list
  -> TransformIR.expr
  -> TransformIR.expr

val table : checked:bool -> TransformIR.table -> TransformIR.table
