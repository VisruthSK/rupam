type names

type printing =
  | Native
  | Rupam

val names : ?digits:int -> Location.root -> string list -> names
val digits : names -> int
val checking : names -> names
val unchecked : names -> names
val checked : names -> bool
val prints_natively : names -> bool
val compiling : printing -> names -> TransformIR.item list -> names
val describes_variants : names -> bool
val rooted : Location.root -> names -> names
val root : names -> Location.root

type file =
  | Fixed of string
  | Under_root of string

val file : names -> string -> file
val uses_root : names -> bool
val policy_name : names -> TransformIR.policy -> string
val name : names -> TransformIR.id -> string

type display =
  | Integer
  | Floating
  | Boolean
  | Quoted
  | Date
  | Time
  | Regex
  | Duration
  | Period
  | Function
  | Dynamic
  | List of display
  | Option of display
  | Tuple of display list
  | Record of (string * display) list

val display : Types.t -> display
val descriptor : display -> Yojson.Basic.t
val float : TransformIR.expr -> bool
val integer : TransformIR.expr -> bool
val number_format : TransformIR.expr -> string -> string
val reduction_kind : names -> Prelude.reduction -> TransformIR.expr -> string
val risky : TransformIR.expr -> bool
val inserted_text : TransformIR.piece list -> TransformIR.piece list
val printed_constant : digits:int -> TransformIR.expr -> string option
val nonportable : TransformIR.item list -> string list

val patterns
  :  Regex.dialect
  -> Prelude.row
  -> TransformIR.expr list
  -> TransformIR.expr list
