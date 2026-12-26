type part =
  | Tables
  | Operations
  | Programs
  | Errors
[@@deriving enumerate]

type standing =
  | Passing
  | Pending
  | Failing

type item =
  { part : part
  ; name : string
  ; cases : (Case.t * Case.description) list
  }

let chapter = "b2t2.md"
let parts = all_of_part

let heading = function
  | Tables -> "Example tables"
  | Operations -> "Table API"
  | Programs -> "Example programs"
  | Errors -> "Errors"
;;

let anchor = function
  | Tables -> "example-tables"
  | Operations -> "table-api"
  | Programs -> "example-programs"
  | Errors -> "errors"
;;

let names = function
  | Tables ->
    [ "students"
    ; "studentsMissing"
    ; "employees"
    ; "departments"
    ; "jellyAnon"
    ; "jellyNamed"
    ; "gradebook"
    ; "gradebookMissing"
    ; "gradebookSeq"
    ; "gradebookTable"
    ]
  | Operations ->
    [ "emptyTable"
    ; "addRows"
    ; "addColumn"
    ; "buildColumn"
    ; "vcat"
    ; "hcat"
    ; "values"
    ; "crossJoin"
    ; "leftJoin"
    ; "nrows"
    ; "ncols"
    ; "header"
    ; "getRow"
    ; "getValue"
    ; "getColumn (by number)"
    ; "getColumn (by name)"
    ; "selectRows (by number)"
    ; "selectRows (by Boolean)"
    ; "selectColumns (by Boolean)"
    ; "selectColumns (by number)"
    ; "selectColumns (by name)"
    ; "head"
    ; "distinct"
    ; "dropColumn"
    ; "dropColumns"
    ; "tfilter"
    ; "tsort"
    ; "sortByColumns"
    ; "orderBy"
    ; "count"
    ; "bin"
    ; "pivotTable"
    ; "groupBy"
    ; "completeCases"
    ; "dropna"
    ; "fillna"
    ; "pivotLonger"
    ; "pivotWider"
    ; "flatten"
    ; "transformColumn"
    ; "renameColumns"
    ; "find"
    ; "groupByRetentive"
    ; "groupBySubtractive"
    ; "update"
    ; "select"
    ; "selectMany"
    ; "groupJoin"
    ; "join"
    ]
  | Programs ->
    [ "dotProduct"
    ; "sampleRows"
    ; "pHackingHomogeneous"
    ; "pHackingHeterogeneous"
    ; "quizScoreFilter"
    ; "quizScoreSelect"
    ; "groupByRetentive"
    ; "groupBySubtractive"
    ]
  | Errors ->
    [ "missingSchema"
    ; "missingRow"
    ; "missingCell"
    ; "swappedColumns"
    ; "schemaTooShort"
    ; "schemaTooLong"
    ; "midFinal"
    ; "blackAndWhite"
    ; "pieCount"
    ; "brownGetAcne"
    ; "getOnlyRow"
    ; "favoriteColor"
    ; "brownJellybeans"
    ; "employeeToDepartment"
    ]
;;

let suite cases =
  let cases =
    List.filter_map
      (fun (c : Case.t) ->
         match c.description with
         | Some d when d.section.chapter = chapter -> Some (c, d)
         | _ -> None)
      cases
    |> List.sort (fun ((a : Case.t), _) ((b : Case.t), _) -> String.compare a.id b.id)
  in
  let belongs part name (_, (d : Case.description)) =
    d.section.heading = Some (anchor part) && d.title = name
  in
  let items =
    List.concat_map
      (fun part ->
         List.map
           (fun name -> { part; name; cases = List.filter (belongs part name) cases })
           (names part))
      parts
  in
  List.iter
    (fun { part; name; cases } ->
       if cases = [] then failwith (heading part ^ ": no case covers " ^ name))
    items;
  List.iter
    (fun (((c : Case.t), (d : Case.description)) as case) ->
       if not (List.exists (fun { part; name; _ } -> belongs part name case) items)
       then failwith (c.id ^ ": the benchmark has no item " ^ d.title ^ " there");
       if c.status = Pending && c.reason = None
       then failwith (c.id ^ ": a pending benchmark case gives a reason"))
    cases;
  items
;;

let standing ~failed { cases; _ } =
  if List.exists (fun ((c : Case.t), _) -> failed c.id) cases
  then Failing
  else if List.for_all (fun ((c : Case.t), _) -> c.status = Active) cases
  then Passing
  else Pending
;;

let count ~failed wanted items =
  List.length (List.filter (fun item -> standing ~failed item = wanted) items)
;;
