type names

val names : string list -> names
val checking : names -> names
val unchecked : names -> names
val checked : names -> bool
val policy_name : names -> TransformIR.policy -> string
val name : names -> TransformIR.id -> string
val descriptor : Types.t -> Yojson.Basic.t
val float : TransformIR.expr -> bool
val integer : TransformIR.expr -> bool
val number_format : TransformIR.expr -> string -> string
val reduction_kind : names -> Prelude.reduction -> TransformIR.expr -> string
val risky : TransformIR.expr -> bool
val nonportable : TransformIR.item list -> string list

val patterns
  :  Regex.dialect
  -> Prelude.row
  -> TransformIR.expr list
  -> TransformIR.expr list
