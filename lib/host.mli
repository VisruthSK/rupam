type names

val names : Location.root -> string list -> names
val checking : names -> names
val unchecked : names -> names
val checked : names -> bool
val rooted : Location.root -> names -> names
val root : names -> Location.root

type file =
  | Fixed of string
  | Under_root of string

val file : names -> string -> file
val found_root : names -> Location.root option
val policy_name : names -> TransformIR.policy -> string
val name : names -> TransformIR.id -> string
val descriptor : Types.t -> Yojson.Basic.t
val float : TransformIR.expr -> bool
val integer : TransformIR.expr -> bool
val number_format : TransformIR.expr -> string -> string
val date_picture : TransformIR.expr -> string -> string option
val reduction_kind : names -> Prelude.reduction -> TransformIR.expr -> string
val risky : TransformIR.expr -> bool
val nonportable : TransformIR.item list -> string list

val patterns
  :  Regex.dialect
  -> Prelude.row
  -> TransformIR.expr list
  -> TransformIR.expr list
