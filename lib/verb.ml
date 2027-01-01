module C = Program

type t =
  | Filter
  | Mutate
  | Select
  | Rename
  | Summarize
  | Count
  | Arrange
  | Slice_head
  | Slice_min
  | Slice_max
  | Slice_sample
  | Distinct
  | Assert_key
  | Pivot_longer
  | Pivot_wider
  | Unnest
  | Validate
  | Expand
  | Complete
  | Join of C.join_kind
  | Bind_rows

type output =
  | Print
  | Write_parquet

type ties =
  | Keep_ties
  | Drop_ties

type _ option_ =
  | Missing : C.policy option_
  | Group_missing : C.policy option_
  | By : string list option_
  | Join_by : (string * string) list option_
  | Relationship : C.relationship option_
  | Unmatched : bool option_
  | N : int option_
  | Size : Syntax.expr option_
  | Seed : Syntax.expr option_
  | Ties : ties option_
  | Order_by : (string * C.direction) list option_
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
  | Empty : bool option_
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

let label : type a. a option_ -> string = function
  | Missing -> "missing"
  | Group_missing -> "group_missing"
  | By | Join_by -> "by"
  | Relationship -> "relationship"
  | Unmatched -> "unmatched"
  | N | Size -> "n"
  | Seed -> "seed"
  | Ties -> "ties"
  | Order_by -> "order_by"
  | Cols -> "cols"
  | Names_to -> "names_to"
  | Values_to -> "values_to"
  | Names_from -> "names_from"
  | Values_from -> "values_from"
  | Levels -> "levels"
  | Id_cols -> "id_cols"
  | Values_fn -> "values_fn"
  | Values_fill -> "values_fill"
  | Fill -> "fill"
  | Explicit -> "explicit"
  | Empty -> "empty"
  | Warn_above -> "warn_above"
  | Stop_above -> "stop_above"
;;

let labels d = List.map (fun (Option o) -> label o) d.options
let column_labels = [ label Names_to; label Values_to ]

let declares d (l : Syntax.label) =
  match l with
  | Plain name when List.mem name column_labels -> true
  | Plain _ | Quoted _ -> d.labels = Column_names
;;

let configures d (l : Syntax.label) =
  match l with
  | Plain name when List.mem name column_labels -> false
  | Plain name -> List.mem name (labels d)
  | Quoted _ -> false
;;

type selector =
  | Starts_with
  | Ends_with
  | Contains
  | Matches
  | Where
[@@deriving enumerate]

let selector_name = function
  | Starts_with -> "starts_with"
  | Ends_with -> "ends_with"
  | Contains -> "contains"
  | Matches -> "matches"
  | Where -> "where"
;;

let selector name = List.find_opt (fun s -> selector_name s = name) all_of_selector

let canonical d (argument : Syntax.argument) : Syntax.argument =
  match argument with
  | Defines label when not (declares d label) -> Configures label
  | Configures label when (not (configures d label)) && declares d label -> Defines label
  | Defines _ | Configures _ -> argument
;;

let declare ?(cases = []) ?(labels = Options_only) name usage options =
  { name; usage; options; labels; cases }
;;

let policies = [ Option Missing; Option Group_missing ]
let grouped = Option By :: policies

let join kind =
  let relationship =
    match kind with
    | C.Inner | Left -> Some "many_to_one"
    | Right -> Some "one_to_many"
    | Full -> Some "one_to_one"
    | Semi | Anti -> None
  in
  let cases =
    match kind with
    | Left ->
      [ "left-join-missing-keys"; "join-duplicated-non-key"; "left-join-coverage" ]
    | Inner -> [ "inner-join" ]
    | Right -> [ "right-join" ]
    | Full -> [ "full-join" ]
    | Semi -> [ "semi-join" ]
    | Anti -> [ "anti-join" ]
  in
  declare
    ~cases
    (C.join_name kind ^ "_join")
    (match relationship with
     | Some r -> "other, by = key, relationship = " ^ r
     | None -> "other, by = key")
    [ Option Join_by; Option Missing; Option Relationship; Option Unmatched ]
;;

let extreme ~cases name which =
  declare
    ~cases
    name
    ("column, n = rows with the " ^ which ^ " values, ties = keep | drop, by = key")
    (Option N :: Option Ties :: Option Order_by :: grouped)
;;

let declaration = function
  | Filter ->
    declare
      ~cases:
        [ "optional-filter-needs-policy"; "sum-all-missing-group"; "count-empty-table" ]
      "filter"
      "condition, missing = skip | keep | error"
      [ Option Missing ]
  | Select ->
    declare
      ~cases:[ "select-column-range"; "unknown-column-suggestions"; "unknown-column-fix" ]
      ~labels:Column_names
      "select"
      "columns to keep, in order"
      []
  | Mutate ->
    declare
      ~cases:
        [ "scalar-helper-over-column"
        ; "lifting-keeps-column-optional"
        ; "coalesce-removes-missingness"
        ; "later-mutate-sees-earlier"
        ; "mutate-replaces-in-place"
        ; "binding-and-column-share-name"
        ]
      ~labels:Column_names
      "mutate"
      "name := value, ..., by = key"
      grouped
  | Rename ->
    declare ~cases:[ "rename-columns" ] ~labels:Column_names "rename" "new := old" []
  | Summarize ->
    declare
      ~cases:
        [ "sum-all-missing-group"
        ; "count-empty-table"
        ; "helper-inherits-missing-policy"
        ; "keeping-missing-group"
        ]
      ~labels:Column_names
      "summarize"
      "name := reduction, ..., by = key"
      grouped
  | Arrange ->
    declare
      ~cases:[ "sort-then-head"; "text-order-by-bytes" ]
      "arrange"
      "key, desc(key)"
      []
  | Slice_head ->
    declare
      ~cases:[ "sort-then-head"; "head-unordered-table" ]
      "slice_head"
      "n = rows of an arranged table, by = key"
      (Option N :: grouped)
  | Slice_min ->
    extreme
      ~cases:
        [ "slice-drops-ties-inside"
        ; "slice-drops-ties-at-cutoff"
        ; "slice-tie-breaker"
        ; "slice-keeps-missing"
        ; "slice-missing-needs-policy"
        ]
      "slice_min"
      "smallest"
  | Slice_max ->
    extreme
      ~cases:
        [ "slice-keeps-ties"
        ; "slice-by-group"
        ; "slice-skips-missing"
        ; "slice-text-descending"
        ]
      "slice_max"
      "largest"
  | Slice_sample ->
    declare
      ~cases:[ "sample-by-group"; "sample-in-helper"; "sample-needs-seed" ]
      "slice_sample"
      "n = rows to draw, seed = whole number, by = key"
      (Option Size :: Option Seed :: grouped)
  | Count -> declare ~cases:[ "count-rows" ] "count" "columns to count rows by" policies
  | Distinct ->
    declare
      ~cases:[ "distinct-keeps-one-missing-row"; "distinct-keeps-only-columns" ]
      ~labels:Column_names
      "distinct"
      "columns"
      policies
  | Assert_key ->
    declare ~cases:[ "sort-then-head" ] "assert_key" "columns that identify each row" []
  | Pivot_longer ->
    declare
      ~cases:[ "pivot-longer"; "pivot-longer-with-selector" ]
      "pivot_longer"
      "cols = columns or selectors, names_to := k, values_to := v"
      [ Option Cols; Option Names_to; Option Values_to ]
  | Pivot_wider ->
    declare
      ~cases:
        [ "pivot-wider"
        ; "duplicate-pivot-cell"
        ; "duplicate-pivot-without-reduction"
        ; "pivot-fills-absent-cells"
        ]
      "pivot_wider"
      "names_from = k, values_from = v, levels = [..], values_fn = reduction"
      [ Option Names_from
      ; Option Values_from
      ; Option Levels
      ; Option Id_cols
      ; Option Values_fn
      ; Option Values_fill
      ; Option Missing
      ]
  | Unnest ->
    declare
      ~cases:
        [ "unnest-drops-empty"
        ; "unnest-keeps-empty"
        ; "unnest-records"
        ; "unnest-pairs-columns"
        ]
      "unnest"
      "columns of vectors, empty = drop | keep, missing = skip | keep | error"
      [ Option Empty; Option Missing ]
  | Validate ->
    declare
      ~cases:
        [ "validation-fractions"
        ; "failure-fraction-per-check"
        ; "unknown-row-under-keep"
        ; "unknown-row-under-error"
        ; "optional-check-needs-policy"
        ]
      "validate"
      "condition, ..., warn_above = fraction, stop_above = fraction, missing = skip | \
       keep | error"
      [ Option Warn_above; Option Stop_above; Option Missing ]
  | Expand ->
    declare
      ~cases:
        [ "expand-crosses-columns"; "observed-keeps-combinations"; "expand-over-missing" ]
      ~labels:Column_names
      "expand"
      "columns, observed(a, b), name := values, by = key"
      grouped
  | Complete ->
    declare
      ~cases:
        [ "complete-fills-absent-rows"
        ; "complete-inside-groups"
        ; "complete-fills-existing-gaps"
        ; "complete-retains-skipped-rows"
        ]
      ~labels:Column_names
      "complete"
      "columns, name := values, fill = {name = value}, explicit = new_only | all, by = \
       key"
      (Option Fill :: Option Explicit :: grouped)
  | Join kind -> join kind
  | Bind_rows ->
    declare
      ~cases:
        [ "bind-different-columns"
        ; "bind-promotes-int-to-float"
        ; "bind-incompatible-columns"
        ]
      "bind_rows"
      "other, ..."
      []
;;

let output = function
  | Print -> declare "print" "show the table" []
  | Write_parquet -> declare "write_parquet" "path" []
;;

let all =
  [ Filter
  ; Select
  ; Mutate
  ; Rename
  ; Summarize
  ; Arrange
  ; Slice_head
  ; Slice_min
  ; Slice_max
  ; Slice_sample
  ; Count
  ; Distinct
  ; Assert_key
  ]
  @ List.map (fun k -> Join k) [ Left; Inner; Right; Full; Semi; Anti ]
  @ [ Bind_rows; Pivot_longer; Pivot_wider; Unnest; Expand; Complete; Validate ]
;;

let outputs = [ Print; Write_parquet ]
let name v = (declaration v).name
let names = List.map name all
let find n = List.find_opt (fun v -> name v = n) all
