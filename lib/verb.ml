module C = TransformIR

type t =
  | Filter
  | Mutate
  | Select
  | Rename
  | Summarize
  | Count
  | Arrange
  | Slice_head
  | Distinct
  | Assert_key
  | Pivot_longer
  | Pivot_wider
  | Join of C.join_kind

type output =
  | Print
  | Write_parquet

type declaration =
  { name : string
  ; usage : string
  ; options : string list
  }

let declare name usage options = { name; usage; options }
let grouped = [ "by"; "missing"; "group_missing" ]

let join kind =
  let relationship =
    match kind with
    | C.Inner | Left -> Some "many_to_one"
    | Right -> Some "one_to_many"
    | Full -> Some "one_to_one"
    | Semi | Anti -> None
  in
  declare
    (C.join_name kind ^ "_join")
    (match relationship with
     | Some r -> "other, by = key, relationship = " ^ r
     | None -> "other, by = key")
    (if relationship = None then [ "by" ] else [ "by"; "relationship" ])
;;

let declaration = function
  | Filter -> declare "filter" "condition, missing = skip | keep | error" [ "missing" ]
  | Select -> declare "select" "columns to keep, in order" []
  | Mutate -> declare "mutate" "name = value, ..., by = key" grouped
  | Rename -> declare "rename" "new = old" []
  | Summarize -> declare "summarize" "name = reduction, ..., by = key" grouped
  | Arrange -> declare "arrange" "key, desc(key)" []
  | Slice_head -> declare "slice_head" "n = rows of an arranged table" [ "n" ]
  | Count -> declare "count" "columns to count rows by" []
  | Distinct -> declare "distinct" "columns" []
  | Assert_key -> declare "assert_key" "columns that identify each row" []
  | Pivot_longer ->
    declare
      "pivot_longer"
      "cols = (a, b), names_to = k, values_to = v"
      [ "cols"; "names_to"; "values_to" ]
  | Pivot_wider ->
    declare
      "pivot_wider"
      "names_from = k, values_from = v, levels = [..]"
      [ "names_from"; "values_from"; "levels" ]
  | Join kind -> join kind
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
  ; Count
  ; Distinct
  ; Assert_key
  ]
  @ List.map (fun k -> Join k) [ Left; Inner; Right; Full; Semi; Anti ]
  @ [ Pivot_longer; Pivot_wider ]
;;

let outputs = [ Print; Write_parquet ]
let name v = (declaration v).name
let names = List.map name all
let find n = List.find_opt (fun v -> name v = n) all
