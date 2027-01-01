type names

type printing =
  | Native
  | Rupam of { digits : int }

val names : ?digits:int -> Location.root -> string list -> names
val digits : names -> int
val checking : names -> names
val unchecked : names -> names
val checked : names -> bool
val printing : printing -> names -> names
val prints_natively : names -> bool

val stored
  :  Syntax.span
  -> (string * Syntax.literal) list
  -> (string * Program.constant) list

val stored_as_named : (string * Program.constant) list -> bool
val needs_inline : names -> Program.expr -> bool
val rooted : Location.root -> names -> names
val root : names -> Location.root

type file =
  | Fixed of string
  | Under_root of string

val file : names -> string -> file
val uses_root : names -> bool
val policy_name : names -> Program.policy -> string
val name : names -> Program.id -> string
val bind : names -> (Program.id * Program.expr) list -> unit
val unproven : names -> Program.expr -> Ground.t Fact.obligation list

val unproven_domain
  :  names
  -> Program.expr
  -> Program.expr
  -> (Fact.domain * string) option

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
  | Enumerated
  | Wrapped of string * display

val display : Ground.t -> display
val descriptor : display -> Yojson.Basic.t
val float : Program.expr -> bool
val integer : Program.expr -> bool
val number_format : Program.expr -> string -> string
val reduction_kind : names -> Prelude.reduction -> Program.expr -> string
val risky : Program.expr -> bool
val inserted_text : Program.piece list -> Program.piece list
val printed_constant : digits:int -> Program.expr -> string option
val nonportable : Program.item list -> string list

val replacement
  :  Prelude.row
  -> Program.expr list
  -> (Program.expr * bool * Replacement.t) option

val patterns : Regex.dialect -> Prelude.row -> Program.expr list -> Program.expr list
