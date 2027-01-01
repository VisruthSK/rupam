val scalars : Prelude.row -> R_syntax.expr list -> R_syntax.expr option

val parsed_value
  :  checked:bool
  -> Prelude.parsed
  -> R_syntax.expr
  -> R_syntax.expr
  -> R_syntax.expr

val primitive_value
  :  checked:bool
  -> Primitive_text.kind
  -> Prelude.invalid
  -> R_syntax.expr
  -> R_syntax.expr

val filled : R_syntax.expr list -> Host_code.t -> R_syntax.expr
val parse_date : R_syntax.expr -> Date_format.t -> R_syntax.expr
val add_months : R_syntax.expr -> R_syntax.expr -> R_syntax.expr
val add_days : R_syntax.expr -> R_syntax.expr -> R_syntax.expr

val date_arithmetic
  :  add_months:(R_syntax.expr -> R_syntax.expr -> R_syntax.expr)
  -> add_days:(R_syntax.expr -> R_syntax.expr -> R_syntax.expr)
  -> Syntax.binary
  -> Ground.t
  -> Ground.t
  -> R_syntax.expr
  -> R_syntax.expr
  -> R_syntax.expr option

val double : R_syntax.expr -> R_syntax.expr
val integer : Integer.t -> R_syntax.expr
val integer_text : R_syntax.expr -> R_syntax.expr
val missing : Ground.t -> R_syntax.expr
val clock : R_syntax.expr -> R_syntax.expr
val constant : Program.constant -> R_syntax.expr
val approximately : R_syntax.expr -> R_syntax.expr -> R_syntax.expr
val format_number : R_syntax.expr -> string -> R_syntax.expr
val date_text : R_syntax.expr -> R_syntax.expr
val format_date : R_syntax.expr -> Date_format.t -> R_syntax.expr list

val ranking
  :  ?vector:bool
  -> Program.ties
  -> Program.expr
  -> Ground.t Program.decision
  -> R_syntax.expr
  -> R_syntax.expr

val running : ?vector:bool -> average:bool -> skips:bool -> R_syntax.expr -> R_syntax.expr

val vector_reduction
  :  checked:bool
  -> Prelude.reduction
  -> Program.policy
  -> Program.expr
  -> R_syntax.expr
  -> R_syntax.expr

val integer_columns : Program.table -> string list
val file_path : Host.names -> string -> R_syntax.expr

type column =
  { name : string
  ; levels : Ground.scale option
  ; values : R_syntax.expr
  }

type domain =
  | Observed of string list
  | Observed_levels of string
  | Supplied of column
  | Computed of string * R_syntax.expr

(** The combinations [expand] and [complete] span. [present] leaves out missing
    values, and [masks] says a supplied value reads a binding that shares its
    name with a column. *)
type grid =
  { within : string list
  ; domains : domain list
  ; present : bool
  ; masks : bool
  }

(** A value for new cells, written to run among a table's columns or outside. *)
type filling =
  { filled : string
  ; among : Ground.scale option
  ; masked : R_syntax.expr
  ; plain : R_syntax.expr
  }

val group_number : Replacement.t -> string -> int
val extracted : R_syntax.expr -> string -> int -> R_syntax.expr
val all_matches : R_syntax.expr -> Replacement.t -> R_syntax.expr
val between_matches : R_syntax.expr -> Replacement.t -> R_syntax.expr
val pasted : ?collapse:string -> R_syntax.expr list -> R_syntax.expr
val around_match : Replacement.t -> string
val after_match : Replacement.t -> int
val replacement_text : dialect:Regex.dialect -> Replacement.t -> string option

val replaced_text
  :  dialect:Regex.dialect
  -> every:bool
  -> R_syntax.expr
  -> Replacement.t
  -> string
  -> R_syntax.expr

module type TABLES = sig
  val adapters : string
  val inline_helpers : bool
  val dialect : Regex.dialect
  val integer_text : R_syntax.expr -> R_syntax.expr
  val float_text : R_syntax.expr -> R_syntax.expr
  val read : Ground.t Program.file -> path:R_syntax.expr -> R_syntax.expr
  val write : R_syntax.expr -> path:R_syntax.expr -> ints:string list -> R_syntax.expr
  val choose : R_syntax.expr -> R_syntax.expr -> R_syntax.expr -> R_syntax.expr
  val distinct : R_syntax.expr -> drop_missing:bool -> R_syntax.expr
  val product : R_syntax.expr -> R_syntax.expr
  val range : R_syntax.expr -> R_syntax.expr -> R_syntax.expr
  val places : R_syntax.expr
  val time_extreme : R_syntax.expr -> R_syntax.expr
  val across_row : Dialect.reduction -> R_syntax.expr list -> R_syntax.expr
  val replaces_in_polars : bool
  val rows_keep_missing : Prelude.reduction -> bool

  val exactly
    :  Definition.exact
    -> (R_syntax.expr -> R_syntax.expr)
    -> R_syntax.expr
    -> R_syntax.expr

  val captured_date : R_syntax.expr -> R_syntax.expr

  val choose_dates
    :  scalar:bool
    -> R_syntax.expr
    -> R_syntax.expr
    -> R_syntax.expr
    -> R_syntax.expr

  val orders_text : bool

  val named
    :  ordered:bool
    -> total:bool
    -> (string * R_syntax.expr) list
    -> R_syntax.expr
    -> R_syntax.expr

  val leveled : Ground.scale -> R_syntax.expr -> R_syntax.expr
  val settle : (string * Ground.scale) list -> R_syntax.expr -> R_syntax.expr
  val add_months : R_syntax.expr -> R_syntax.expr -> R_syntax.expr
  val add_days : R_syntax.expr -> R_syntax.expr -> R_syntax.expr

  val computed
    :  R_syntax.expr
    -> by:string list
    -> string
    -> Ground.t
    -> Program.expr
    -> (Program.expr -> R_syntax.expr)
    -> R_syntax.expr

  val summarise
    :  R_syntax.expr
    -> by:string list
    -> R_syntax.argument list
    -> R_syntax.expr

  val join
    :  R_syntax.expr
    -> R_syntax.expr
    -> on:string list
    -> kind:Program.join_kind
    -> relationship:Program.relationship option
    -> columns:string list
    -> R_syntax.expr

  val rows : column list -> R_syntax.expr
  val bind_rows : R_syntax.expr list -> R_syntax.expr
  val builtin : Prelude.row -> R_syntax.expr list -> R_syntax.expr option
  val template : Function.native -> Host_code.t
  val order_by : (string * Program.direction) list -> R_syntax.expr
  val order_name : (string * Program.direction) list -> string option
  val nests_ordered_windows : bool

  val sample
    :  R_syntax.expr
    -> by:string list
    -> n:R_syntax.expr
    -> seed:R_syntax.expr
    -> R_syntax.expr

  val drop : R_syntax.expr -> string list -> R_syntax.expr

  val with_orders
    :  R_syntax.expr
    -> (string * Program.direction) list list
    -> R_syntax.expr

  val running
    :  R_syntax.expr
    -> name:string
    -> column:string
    -> order:string
    -> by:string list
    -> average:bool
    -> keeps:bool
    -> R_syntax.expr

  val expand : R_syntax.expr -> grid -> R_syntax.expr

  val complete
    :  R_syntax.expr
    -> grid
    -> fill:filling list
    -> everywhere:bool
    -> columns:string list
    -> R_syntax.expr

  val pivot_wider
    :  R_syntax.expr
    -> ids:string list
    -> key:string
    -> value:string
    -> levels:string list
    -> fill:(R_syntax.expr * bool) option
    -> R_syntax.expr
end

module Make (_ : TABLES) : sig
  val table
    :  scalar:(Program.expr -> R_syntax.expr)
    -> Host.names
    -> Program.table
    -> R_syntax.expr

  val tibble
    :  scalar:(Program.expr -> R_syntax.expr)
    -> Host.names
    -> Program.table
    -> R_syntax.expr

  val write
    :  scalar:(Program.expr -> R_syntax.expr)
    -> Host.names
    -> Program.table
    -> path:string
    -> R_syntax.expr
end

module Tibbles : TABLES
module Tidypolars : TABLES
