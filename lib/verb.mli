type t =
  | Filter
  | Mutate
  | Select
  | Summarize
  | Arrange
  | Slice_head
  | Slice_min
  | Slice_max
  | Slice_sample
  | Distinct
  | Assert_key
  | Pivot_longer
  | Pivot_wider
  | Validate
  | Expand
  | Complete
  | Join of Program.join_kind
  | Bind_rows

type native = Semi_join

type output =
  | Print
  | Write_parquet

type ties =
  | Keep_ties
  | Drop_ties

type _ option_ =
  | Missing : Program.policy option_
  | Group_missing : Program.policy option_
  | By : string list option_
  | Join_by : (string * string) list option_
  | Relationship : Program.relationship option_
  | Unmatched : bool option_
  | N : int option_
  | Size : Syntax.expr option_
  | Seed : Syntax.expr option_
  | Ties : ties option_
  | Order_by : (string * Program.direction) list option_
  | Cols : Syntax.expr list option_
  | Names_to : string option_
  | Values_to : string option_
  | Names_from : string option_
  | Values_from : string option_
  | Levels : Syntax.expr option_
  | Id_cols : string list option_
  | Values_fn : Syntax.expr option_
  | Values_fill : Syntax.expr option_
  | Fill : (string * Syntax.expr) list option_
  | Explicit : bool option_
  | Warn_above : float option_
  | Stop_above : float option_

type any_option = Option : 'a option_ -> any_option

type labels =
  | Options_only
  | Column_names

type declaration =
  { name : string
  ; usage : string
  ; options : any_option list
  ; labels : labels
  ; cases : string list
  }

type selector =
  | Starts_with
  | Ends_with
  | Contains
  | Matches
  | Where

val label : 'a option_ -> string
val column_labels : string list
val selector : string -> selector option
val selector_name : selector -> string
val labels : declaration -> string list
val canonical : declaration -> Syntax.argument -> Syntax.argument
val all : t list
val outputs : output list
val declaration : t -> declaration
val output : output -> declaration
val names : string list
val find : string -> t option
val native : string -> native option
