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
  ; cases : string list
  }

let declare ?(cases = []) name usage options = { name; usage; options; cases }
let grouped = [ "by"; "missing"; "group_missing" ]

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
    | Left -> [ "C15"; "C16"; "C67" ]
    | Inner -> [ "C172" ]
    | Right -> [ "C173" ]
    | Full -> [ "C174" ]
    | Semi -> [ "C175" ]
    | Anti -> [ "C176" ]
  in
  declare
    ~cases
    (C.join_name kind ^ "_join")
    (match relationship with
     | Some r -> "other, by = key, relationship = " ^ r
     | None -> "other, by = key")
    (if relationship = None then [ "by" ] else [ "by"; "relationship" ])
;;

let declaration = function
  | Filter ->
    declare
      ~cases:[ "C07"; "C13"; "C14" ]
      "filter"
      "condition, missing = skip | keep | error"
      [ "missing" ]
  | Select ->
    declare ~cases:[ "C08"; "C09"; "C130" ] "select" "columns to keep, in order" []
  | Mutate ->
    declare
      ~cases:[ "C02"; "C03"; "C04"; "C05"; "C06"; "C10" ]
      "mutate"
      "name = value, ..., by = key"
      grouped
  | Rename -> declare ~cases:[ "C168" ] "rename" "new = old" []
  | Summarize ->
    declare
      ~cases:[ "C13"; "C14"; "C59"; "C104" ]
      "summarize"
      "name = reduction, ..., by = key"
      grouped
  | Arrange -> declare ~cases:[ "C18"; "C38" ] "arrange" "key, desc(key)" []
  | Slice_head ->
    declare ~cases:[ "C18"; "C19" ] "slice_head" "n = rows of an arranged table" [ "n" ]
  | Count -> declare ~cases:[ "C169" ] "count" "columns to count rows by" []
  | Distinct -> declare ~cases:[ "C17"; "C70" ] "distinct" "columns" []
  | Assert_key ->
    declare ~cases:[ "C18" ] "assert_key" "columns that identify each row" []
  | Pivot_longer ->
    declare
      ~cases:[ "C170" ]
      "pivot_longer"
      "cols = (a, b), names_to = k, values_to = v"
      [ "cols"; "names_to"; "values_to" ]
  | Pivot_wider ->
    declare
      ~cases:[ "C171" ]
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
