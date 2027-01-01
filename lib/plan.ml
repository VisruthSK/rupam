module C = Program

let explain (t : C.table) =
  let rec source (t : C.table) =
    match t.source with
    | Read f -> [ Printf.sprintf "read %s" (Filename.basename f.path) ]
    | Load { table; contract; _ } ->
      [ Printf.sprintf "load %s from %s" table.name (Filename.basename contract.path) ]
    | Bound id -> [ "start from " ^ id.name ]
    | Join j ->
      source j.left
      @ source j.right
      @ [ Printf.sprintf "%s join on %s" (C.join_name j.kind) (String.concat ", " j.on) ]
    | Rows _ -> [ "build a table from records" ]
    | Bind_rows tables ->
      List.concat_map source tables
      @ [ Printf.sprintf "bind the rows of %d tables" (List.length tables) ]
  in
  let step (s : C.stage) =
    match s.step with
    | Filter _ -> "filter rows"
    | Mutate { name; by = []; _ } -> "mutate " ^ name
    | Mutate { name; by; _ } ->
      Printf.sprintf "mutate %s by %s" name (String.concat ", " by)
    | Select names -> "select " ^ String.concat ", " names
    | Rename changes ->
      "rename "
      ^ String.concat ", " (List.map (fun (fresh, old) -> old ^ " to " ^ fresh) changes)
    | Summarize { by; measures } ->
      "summarize "
      ^ String.concat ", " (List.map fst measures)
      ^ if by = [] then "" else " by " ^ String.concat ", " by
    | Arrange _ -> "arrange"
    | Take n -> Printf.sprintf "take the first %d rows" n
    | Sample { by = []; _ } -> "sample rows"
    | Sample { by; _ } -> "sample rows by " ^ String.concat ", " by
    | Distinct _ -> "distinct rows"
    | Assert_key columns -> "check that " ^ String.concat ", " columns ^ " is a key"
    | Assert_present columns ->
      "check that " ^ String.concat ", " columns ^ " is never missing"
    | Assert_cutoff { count; columns; _ } ->
      Printf.sprintf
        "check that rows %d and %d do not tie on %s"
        count
        (count + 1)
        (String.concat ", " columns)
    | Assert_total columns ->
      "check that no two rows tie on " ^ String.concat ", " columns
    | Assert_aligned columns ->
      "check that "
      ^ String.concat " and " columns
      ^ " hold the same number of items in each row"
    | Unnest { columns; _ } ->
      "give each item of " ^ String.concat ", " (List.map fst columns) ^ " its own row"
    | Pivot_longer _ -> "pivot longer"
    | Pivot_wider { names_from; levels; discovered = true; _ } ->
      Printf.sprintf
        "pivot wider into %s, the values of %s in the data"
        (String.concat ", " levels)
        names_from
    | Pivot_wider _ -> "pivot wider"
    | Validate checks ->
      "count the rows where these hold: "
      ^ String.concat ", " (List.map (fun ((c : C.check), _) -> c.condition) checks)
    | Expand grid -> "every combination of " ^ String.concat ", " (C.grid_columns grid)
    | Complete { grid; _ } ->
      "add the missing combinations of " ^ String.concat ", " (C.grid_columns grid)
  in
  source t @ List.map step (Program.stages t)
;;
