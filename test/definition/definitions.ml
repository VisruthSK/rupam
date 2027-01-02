open Rupam
open Rupam_native
module F = Rupam_fixture.Fixture

type engine =
  { name : string
  ; checked : bool
  ; run : string -> F.outcome
  }

type output =
  { label : string
  ; claim : Claim.t
  ; policy : Claim.policy option
  ; expected : string
  ; actual : string
  }

let faithful claims =
  List.concat_map
    (fun (claim : Claim.t) ->
       List.map
         (fun ({ policy; source } : Claim.call) ->
            { label = source; claim; policy; expected = source; actual = source })
         claim.calls)
    claims
;;

let planted form kind =
  List.filter_map
    (fun (p : Claim.planted) ->
       if p.kind = kind && p.of_.form = form
       then
         Some
           { label = Printf.sprintf "%s that %s" p.of_.name p.error
           ; claim = p.of_
           ; policy = Some Skip
           ; expected = p.right
           ; actual = p.wrong
           }
       else None)
    Claim.planted
;;

type layout =
  | Grouped
  | Whole

let program (form : Claim.form) layout kind file sources =
  let named = List.mapi (Printf.sprintf "y%d := %s") sources in
  let grouping =
    match layout with
    | Grouped -> [ "by = case" ]
    | Whole -> []
  in
  let arguments = String.concat ", " (named @ grouping) in
  Printf.sprintf
    "t := read_csv(%S, schema = {case: Int, row: Int, x: %s?, reversed: %s?}) |> \
     arrange(row) |> %s"
    file
    (Columns.kind_name kind)
    (Columns.kind_name kind)
    (match form with
     | Summary -> Printf.sprintf "summarize(%s)" arguments
     | Window ->
       Printf.sprintf
         "mutate(%s) |> select(%s)"
         arguments
         (String.concat
            ", "
            ("row" :: List.mapi (fun i _ -> Printf.sprintf "y%d" i) sources)))
;;

let write directory name columns =
  let path = Filename.concat directory name in
  Out_channel.with_open_bin path (fun channel ->
    output_string channel (Columns.csv columns));
  String.map (fun c -> if c = '\\' then '/' else c) path
;;

let timed engine source =
  let start = Unix.gettimeofday () in
  let (outcome : F.outcome) = engine.run source in
  let seconds = Unix.gettimeofday () -. start in
  match outcome with
  | { diagnostic = Some code; message; _ } ->
    failwith
      (Printf.sprintf "%s: %s: %s" engine.name code (Option.value message ~default:""))
  | { value = Some table; _ } -> table, seconds
  | _ -> failwith "the program gave no table"
;;

let reference = { name = "reference"; checked = true; run = (fun s -> F.evaluate s) }

let with_session ?threads target use =
  let name = Target.name target in
  let name =
    match threads with
    | None -> name
    | Some n ->
      Unix.putenv "POLARS_MAX_THREADS" (string_of_int n);
      Printf.sprintf "%s, threads = %d" name n
  in
  let session = Session.create ~project:Project.standalone ~directory:"." in
  Fun.protect
    ~finally:(fun () -> Session.close session)
    (fun () ->
       Session.set_target session target ~origin:"definitions";
       ignore (F.on_session session "1");
       use { name; checked = true; run = F.on_session session })
;;

let with_sessions ?threads use =
  let rec opened targets use =
    match targets with
    | [] -> use []
    | target :: rest ->
      with_session ?threads target (fun first ->
        opened rest (fun others -> use (first :: others)))
  in
  opened Target.sessions use
;;

let with_directory use =
  let directory = Filename.temp_dir "rupam-definitions" "" in
  Fun.protect
    ~finally:(fun () ->
      Array.iter
        (fun name -> Sys.remove (Filename.concat directory name))
        (Sys.readdir directory);
      Sys.rmdir directory)
    (fun () -> use directory)
;;

let scripts =
  List.filter_map
    (fun (name, target) ->
       if List.mem target Target.sessions
       then None
       else
         Some { name; checked = false; run = (fun source -> F.on_script target source) })
    Target.targets
;;

let answers form layout table =
  match String.split_on_char '\n' table with
  | [] -> invalid_arg "Definitions.answers: a table has a header"
  | _ :: rows ->
    let found = Hashtbl.create (List.length rows) in
    List.iter
      (fun row ->
         match (form : Claim.form), layout, String.split_on_char ',' row with
         | Summary, Whole, cells -> Hashtbl.add found 1 (Array.of_list cells)
         | (Summary | Window), _, key :: cells ->
           Hashtbl.add found (int_of_string key) (Array.of_list cells)
         | _, _, [] -> invalid_arg "Definitions.answers: a row has cells")
      rows;
    found
;;

type subject =
  { column : Columns.cell list
  ; row : int option
  }

let subjects (form : Claim.form) columns =
  match form with
  | Summary -> List.map (fun column -> { column; row = None }) columns
  | Window ->
    List.concat_map
      (fun column -> List.mapi (fun i _ -> { column; row = Some (i + 1) }) column)
      columns
;;

type disagreement =
  { subject : subject
  ; wanted : Comparison.answer
  ; given : Comparison.answer
  }

type verdict =
  { output : output
  ; disagreements : disagreement list
  }

let compare_tables form layout outputs subjects expected actual =
  let expected = answers form layout expected
  and actual = answers form layout actual in
  if
    Hashtbl.length expected <> List.length subjects
    || Hashtbl.length actual <> List.length subjects
  then failwith "a table has the wrong number of rows";
  List.mapi
    (fun i output ->
       let disagreements =
         List.concat
           (List.mapi
              (fun key subject ->
                 let wanted = (Hashtbl.find expected (key + 1)).(i)
                 and given = (Hashtbl.find actual (key + 1)).(i) in
                 if Comparison.agree ~bound:output.claim.bound subject.column wanted given
                 then []
                 else [ { subject; wanted; given } ])
              subjects)
       in
       { output; disagreements })
    outputs
;;

let report engine verdict =
  match verdict.disagreements with
  | [] -> true
  | first :: _ as all ->
    Printf.printf
      "%s: %s differs %d times, first on [%s]%s: %s, and the reference gives %s\n%!"
      engine.name
      verdict.output.label
      (List.length all)
      (String.concat ", " (List.map (Option.value ~default:"None") first.subject.column))
      (Option.fold ~none:"" ~some:(Printf.sprintf " at row %d") first.subject.row)
      first.given
      first.wanted;
    false
;;

let run_on form layout kind file engine outputs side =
  timed engine (program form layout kind file (List.map side outputs))
;;

let form_name : Claim.form -> string = function
  | Summary -> "summary"
  | Window -> "window"
;;

let calls_per_program = 10

let rec batches outputs =
  match List.filteri (fun i _ -> i < calls_per_program) outputs with
  | [] -> []
  | batch -> batch :: batches (List.filteri (fun i _ -> i >= calls_per_program) outputs)
;;

let table ~directory ?(layout = Grouped) ~name form kind engines outputs columns judge =
  let file = write directory (name ^ Columns.kind_name kind ^ ".csv") columns in
  let subjects = subjects form columns in
  let on engine side =
    let tables =
      List.map
        (fun batch -> run_on form layout kind file engine batch side)
        (batches outputs)
    in
    Printf.printf
      "%-8s %-8s %-6s %-26s %5d answers of %3d calls %7.2f s\n%!"
      name
      (form_name form)
      (Columns.kind_name kind)
      engine.name
      (List.length subjects)
      (List.length outputs)
      (List.fold_left (fun total (_, seconds) -> total +. seconds) 0. tables);
    List.map fst tables
  in
  let expected = on reference (fun o -> o.expected) in
  let agrees engine =
    let actual = on engine (fun o -> o.actual) in
    List.combine (batches outputs) (List.combine expected actual)
    |> List.concat_map (fun (batch, (expected, actual)) ->
      compare_tables form layout batch subjects expected actual)
    |> List.map (judge engine)
    |> List.for_all Fun.id
  in
  List.map agrees engines |> List.for_all Fun.id
;;

let caught engine verdict =
  verdict.disagreements <> []
  ||
  (Printf.printf "%s: %s was not caught\n%!" engine.name verdict.output.label;
   false)
;;

let rejects ~directory engines form kind name column outputs =
  let file = write directory (name ^ Columns.kind_name kind ^ ".csv") [ column ] in
  List.for_all
    Fun.id
    (List.concat_map
       (fun output ->
          let source = program form Grouped kind file [ output.expected ] in
          let diagnostic engine = (engine.run source).diagnostic in
          let expected = diagnostic reference in
          if expected = None
          then failwith (Printf.sprintf "the reference accepts %s: %s" name output.label);
          List.map
            (fun engine ->
               let actual = diagnostic engine in
               actual = expected
               ||
               (Printf.printf
                  "%s: %s on %s gives %s, and the reference gives %s\n%!"
                  engine.name
                  output.label
                  name
                  (Option.value actual ~default:"no error")
                  (Option.value expected ~default:"no error");
                false))
            (List.filter (fun engine -> engine.checked) engines))
       outputs)
;;

let accepted ~directory kind =
  let value = List.find Option.is_some (Columns.values kind) in
  let file =
    write directory ("accepted" ^ Columns.kind_name kind ^ ".csv") [ [ value ] ]
  in
  List.filter
    (fun output ->
       let source = program output.claim.form Grouped kind file [ output.expected ] in
       match (reference.run source).diagnostic with
       | None -> true
       | Some ("type-mismatch" | "unsupported-type") -> false
       | Some code -> failwith (Printf.sprintf "%s: %s" output.label code))
    (faithful Claim.all)
;;

let calls ~directory engines =
  let file = Filename.concat directory "calls.csv" in
  Out_channel.with_open_bin file (fun channel -> output_string channel Calls.csv);
  let file = String.map (fun c -> if c = '\\' then '/' else c) file in
  let on engine call =
    List.map (fun source -> fst (timed engine source)) (Calls.programs ~file call)
  in
  let agree expected (engine, (call : Calls.call)) =
    on engine call = expected
    ||
    (Printf.printf "%s: %s differs from its meaning\n%!" engine.name call.name;
     false)
  in
  let differs expected (engine, (call : Calls.call)) =
    on engine call <> expected
    ||
    (Printf.printf "%s: %s was not caught\n%!" engine.name call.name;
     false)
  in
  let with_engines calls =
    List.concat_map (fun call -> List.map (fun engine -> engine, call) engines) calls
  in
  let expected = on reference (List.hd Calls.all) in
  let found =
    List.map (agree expected) (with_engines Calls.all)
    @ List.map (differs expected) (with_engines Calls.wrong)
  in
  Printf.printf "%-8s %d comparisons, %d engines\n%!" "calls" (List.length found) (List.length engines);
  List.for_all Fun.id found
;;

let check length =
  with_directory
  @@ fun directory ->
  with_sessions ~threads:1
  @@ fun one_thread ->
  with_sessions ~threads:4
  @@ fun four_threads ->
  let single = one_thread @ scripts in
  let covered = List.map (fun kind -> kind, accepted ~directory kind) Columns.kinds in
  List.iter
    (fun (claim : Claim.t) ->
       match
         List.filter
           (fun (_, outputs) -> List.exists (fun o -> o.claim == claim) outputs)
           covered
       with
       | [] -> failwith (claim.name ^ " accepts no type")
       | kinds ->
         Printf.printf
           "%-8s %-12s %s\n%!"
           (form_name claim.form)
           claim.name
           (String.concat ", " (List.map (fun (kind, _) -> Columns.kind_name kind) kinds)))
    Claim.all;
  let check_kind form (kind, outputs) =
    let outputs = List.filter (fun o -> o.claim.form = form) outputs in
    let errors, others = List.partition (fun o -> o.policy = Some Claim.Error) outputs in
    let values = Columns.values kind in
    let columns = Columns.up_to length values in
    let complete = List.filter (List.for_all Option.is_some) columns in
    let small = Columns.up_to 3 values in
    let engines =
      match kind with
      | Columns.Float -> four_threads @ single
      | Int | Bool | String | Date | Time -> single
    in
    let table ?layout ~name = table ~directory ?layout ~name form kind in
    let wrong = planted form kind in
    List.for_all Fun.id
    @@ List.map
         (fun run -> run ())
         [ (fun () -> others = [] || table ~name:"grouped" engines others columns report)
         ; (fun () ->
             errors = [] || table ~name:"complete" engines errors complete report)
         ; (fun () ->
             outputs = []
             || table ~layout:Whole ~name:"empty" single outputs [ [] ] report)
         ; (fun () -> wrong = [] || table ~name:"planted" single wrong small caught)
         ; (fun () ->
             rejects
               ~directory
               single
               form
               kind
               "a missing value"
               [ List.find Option.is_some values; None ]
               errors)
         ]
  in
  let overflow () =
    rejects
      ~directory
      single
      Summary
      Int
      "an overflow"
      [ Some "9007199254740991"; Some "1" ]
      (List.filter (fun o -> o.policy = Some Claim.Skip) (faithful Claim.overflowing))
  in
  List.for_all
    Fun.id
    (overflow ()
     :: calls ~directory single
     :: List.concat_map
          (fun form -> List.map (check_kind form) covered)
          [ Claim.Summary; Window ])
;;

let profile lengths =
  with_directory
  @@ fun directory ->
  with_sessions
  @@ fun sessions ->
  let engines = (reference :: sessions) @ scripts in
  List.iter
    (fun length ->
       let columns = Columns.up_to length (Columns.values Float) in
       let file = write directory (Printf.sprintf "cases%d.csv" length) columns in
       let outputs =
         List.filter (fun o -> o.policy = Some Claim.Skip) (faithful Claim.profiled)
       in
       List.iter
         (fun engine ->
            let _, seconds =
              run_on Summary Grouped Float file engine outputs (fun o -> o.actual)
            in
            Printf.printf
              "%-14s %6d columns %7d rows %8.3f s %10.0f comparisons/s\n%!"
              engine.name
              (Columns.count columns)
              (Columns.rows columns)
              seconds
              (float (Columns.count columns * List.length outputs) /. seconds))
         engines)
    lengths
;;

let () =
  match Array.to_list Sys.argv with
  | [ _; "check"; length ] -> if not (check (int_of_string length)) then exit 1
  | _ :: "profile" :: (_ :: _ as lengths) -> profile (List.map int_of_string lengths)
  | _ ->
    prerr_endline "Usage: definitions check LENGTH | definitions profile LENGTH...";
    exit 2
;;
