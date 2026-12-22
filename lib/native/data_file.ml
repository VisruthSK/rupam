external query : string -> string array * string option array array = "rupam_duckdb_query"

open Input

let literal text = "'" ^ String.concat "''" (String.split_on_char '\'' text) ^ "'"

let reader path =
  match format path with
  | Parquet -> "read_parquet(" ^ literal path ^ ")"
  | Csv -> "read_csv(" ^ literal path ^ ")"
  | Tsv -> "read_csv(" ^ literal path ^ ", delim = '\\t')"
;;

let digest path =
  Work.record Inputs_digested;
  In_channel.with_open_bin path (fun channel ->
    let buffer = Bytes.create 65536 in
    let rec feed context =
      match In_channel.input channel buffer 0 (Bytes.length buffer) with
      | 0 -> Digestif.SHA256.(to_hex (get context))
      | n -> feed (Digestif.SHA256.feed_bytes context buffer ~off:0 ~len:n)
    in
    feed Digestif.SHA256.empty)
;;

let times = [ "TIME"; "TIME_NS" ]

let columns path : Input.column list =
  if not (Sys.file_exists path)
  then Diagnostic.fail Unreadable_input ("No such data file " ^ path);
  Work.record Inputs_scanned;
  let names, rows = query ("DESCRIBE SELECT * FROM " ^ reader path) in
  let field name row =
    match Array.find_index (String.equal name) names with
    | Some i -> Option.value row.(i) ~default:""
    | None -> invalid_arg ("DuckDB DESCRIBE has no " ^ name ^ " column")
  in
  let described =
    Array.to_list rows
    |> List.map (fun row -> field "column_name" row, field "column_type" row)
  in
  let quote name = "\"" ^ String.concat "\"\"" (String.split_on_char '"' name) ^ "\"" in
  let missing (name, physical) =
    let column = quote name in
    if physical = "DOUBLE"
    then "count(*) FILTER (WHERE " ^ column ^ " IS NULL OR isnan(" ^ column ^ "))"
    else "count(*) - count(" ^ column ^ ")"
  in
  let limit = Integer.to_string Integer.max in
  let outside (name, physical) =
    if physical = "BIGINT"
    then
      "count(*) FILTER (WHERE "
      ^ quote name
      ^ " NOT BETWEEN -"
      ^ limit
      ^ " AND "
      ^ limit
      ^ ")"
    else if List.mem physical times
    then (
      let text = "CAST(" ^ quote name ^ " AS VARCHAR)" in
      "count(*) FILTER (WHERE " ^ text ^ " LIKE '%.%' OR " ^ text ^ " LIKE '24:%')")
    else "0"
  in
  let blank (name, _) = "count(*) - count(" ^ quote name ^ ")" in
  let present (name, _) = "count(" ^ quote name ^ ")" in
  let _, counts =
    query
      ("SELECT "
       ^ String.concat
           ", "
           (List.map missing described
            @ List.map outside described
            @ List.map present described
            @ List.map blank described)
       ^ " FROM "
       ^ reader path)
  in
  let columns = List.length described in
  let count i = Option.value counts.(0).(i) ~default:"0" in
  let nonzero i = count i <> "0" in
  let textual = format path <> Parquet in
  let typ i = function
    | "VARCHAR" when textual && count ((2 * columns) + i) = "0" -> Empty
    | "BIGINT" when nonzero (columns + i) -> Beyond_int_range
    | "BIGINT" | "INTEGER" -> Supported Types.Int
    | "DOUBLE" -> Supported Types.Float
    | "BOOLEAN" -> Supported Types.Bool
    | "VARCHAR" -> Supported Types.String
    | "DATE" -> Supported Types.Date
    | time when List.mem time times ->
      if nonzero (columns + i) then Beyond_whole_seconds else Supported Types.Time
    | other -> Unsupported other
  in
  let missing i =
    if nonzero ((3 * columns) + i) then Blank else if nonzero i then Only_nan else Never
  in
  List.mapi
    (fun i (name, physical) -> { name; typ = typ i physical; missing = missing i })
    described
;;
