val scalars : Prelude.row -> R_syntax.expr list -> R_syntax.expr option
val parse_date : R_syntax.expr -> Date_format.t -> R_syntax.expr
val add_months : R_syntax.expr -> R_syntax.expr -> R_syntax.expr
val add_days : R_syntax.expr -> R_syntax.expr -> R_syntax.expr

val date_arithmetic
  :  add_months:(R_syntax.expr -> R_syntax.expr -> R_syntax.expr)
  -> add_days:(R_syntax.expr -> R_syntax.expr -> R_syntax.expr)
  -> Syntax.binary
  -> Types.t
  -> Types.t
  -> R_syntax.expr
  -> R_syntax.expr
  -> R_syntax.expr option

val double : R_syntax.expr -> R_syntax.expr
val integer : Integer.t -> R_syntax.expr
val integer_text : R_syntax.expr -> R_syntax.expr
val missing : Types.t -> R_syntax.expr
val clock : R_syntax.expr -> R_syntax.expr
val constant : TransformIR.constant -> R_syntax.expr
val approximately : R_syntax.expr -> R_syntax.expr -> R_syntax.expr
val format_value : integer:bool -> R_syntax.expr -> Value_format.t -> R_syntax.expr
val format_date : R_syntax.expr -> Date_format.t -> R_syntax.expr

val vector_reduction
  :  checked:bool
  -> Prelude.reduction
  -> TransformIR.policy
  -> TransformIR.expr
  -> R_syntax.expr
  -> R_syntax.expr

val integer_columns : TransformIR.table -> string list
val file_path : Host.names -> string -> R_syntax.expr

module type TABLES = sig
  val adapters : string
  val inline_helpers : bool
  val dialect : Regex.dialect
  val read : TransformIR.file -> path:R_syntax.expr -> R_syntax.expr
  val write : R_syntax.expr -> path:R_syntax.expr -> ints:string list -> R_syntax.expr
  val choose : R_syntax.expr -> R_syntax.expr -> R_syntax.expr -> R_syntax.expr
  val format_value : integer:bool -> R_syntax.expr -> Value_format.t -> R_syntax.expr
  val format_callbacks : bool
  val distinct : R_syntax.expr -> drop_missing:bool -> R_syntax.expr

  val choose_dates
    :  scalar:bool
    -> R_syntax.expr
    -> R_syntax.expr
    -> R_syntax.expr
    -> R_syntax.expr

  val add_months : R_syntax.expr -> R_syntax.expr -> R_syntax.expr
  val add_days : R_syntax.expr -> R_syntax.expr -> R_syntax.expr

  val summarise
    :  R_syntax.expr
    -> by:string list
    -> R_syntax.argument list
    -> R_syntax.expr

  val join
    :  R_syntax.expr
    -> R_syntax.expr
    -> key:string
    -> kind:TransformIR.join_kind
    -> relationship:TransformIR.relationship option
    -> columns:string list
    -> R_syntax.expr

  val builtin : Prelude.row -> R_syntax.expr list -> R_syntax.expr option

  val pivot_wider
    :  R_syntax.expr
    -> ids:string list
    -> key:string
    -> value:string
    -> levels:string list
    -> R_syntax.expr
end

module Make (_ : TABLES) : sig
  val table : Host.names -> TransformIR.table -> R_syntax.expr
  val write : Host.names -> TransformIR.table -> path:string -> R_syntax.expr
end

module Tibbles : TABLES
module Tidypolars : TABLES
