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
  ; expected : string
  ; actual : string
  }

let faithful claims policies =
  List.concat_map
    (fun (claim : Claim.t) ->
       List.map
         (fun policy ->
            let source = Claim.expression claim policy in
            { label = source; claim; expected = source; actual = source })
         policies)
    claims
;;

let planted =
  List.map
    (fun (p : Claim.planted) ->
       { label = Printf.sprintf "%s that %s" p.of_.name p.error
       ; claim = p.of_
       ; expected = Claim.expression p.of_ Skip
       ; actual = p.wrong
       })
    Claim.planted
;;

let program ?(grouped = true) file expressions =
  Printf.sprintf
    "t := read_csv(%S, schema = {case: Int, x: Float?}) |> summarize(%s%s)"
    file
    (String.concat ", " (List.mapi (Printf.sprintf "y%d := %s") expressions))
    (if grouped then ", by = case" else "")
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

let cell = function
  | "None" -> None
  | text -> Some (float_of_string text)
;;

let answers ~grouped table =
  match String.split_on_char '\n' table with
  | [] -> invalid_arg "Definitions.answers: a table has a header"
  | _ :: rows ->
    let found = Hashtbl.create (List.length rows) in
    List.iter
      (fun row ->
         match grouped, String.split_on_char ',' row with
         | true, case :: cells ->
           Hashtbl.add found (int_of_string case) (Array.of_list (List.map cell cells))
         | _, cells -> Hashtbl.add found 1 (Array.of_list (List.map cell cells)))
      rows;
    found
;;

type disagreement =
  { column : Columns.cell list
  ; wanted : Comparison.answer
  ; given : Comparison.answer
  }

type verdict =
  { output : output
  ; disagreements : disagreement list
  }

let shown = function
  | None -> "None"
  | Some x -> Printf.sprintf "%.17g" x
;;

let compare_tables ~grouped outputs columns expected actual =
  let expected = answers ~grouped expected
  and actual = answers ~grouped actual in
  if
    Hashtbl.length expected <> List.length columns
    || Hashtbl.length actual <> List.length columns
  then failwith "a table has the wrong number of groups";
  List.mapi
    (fun i output ->
       let disagreements =
         List.concat
           (List.mapi
              (fun case column ->
                 let wanted = (Hashtbl.find expected (case + 1)).(i)
                 and given = (Hashtbl.find actual (case + 1)).(i) in
                 if Comparison.agree ~bound:output.claim.bound column wanted given
                 then []
                 else [ { column; wanted; given } ])
              columns)
       in
       { output; disagreements })
    outputs
;;

let report engine verdict =
  match verdict.disagreements with
  | [] -> true
  | first :: _ as all ->
    Printf.printf
      "%s: %s differs on %d columns, first on [%s]: %s, and the reference gives %s\n%!"
      engine.name
      verdict.output.label
      (List.length all)
      (String.concat ", " (List.map (Option.value ~default:"None") first.column))
      (shown first.given)
      (shown first.wanted);
    false
;;

let run_on ?(grouped = true) file engine outputs side =
  timed engine (program ~grouped file (List.map side outputs))
;;

let table ~directory ?(grouped = true) ~name engines outputs columns judge =
  let file = write directory (name ^ ".csv") columns in
  let on engine side = run_on ~grouped file engine outputs side in
  let expected, seconds = on reference (fun o -> o.expected) in
  let time engine seconds =
    let comparisons = Columns.count columns * List.length outputs in
    Printf.printf
      "%-10s %-28s %6d columns %7d comparisons %7.2f s\n%!"
      name
      engine.name
      (Columns.count columns)
      comparisons
      seconds
  in
  time reference seconds;
  List.for_all
    Fun.id
    (List.map
       (fun engine ->
          let actual, seconds = on engine (fun o -> o.actual) in
          time engine seconds;
          List.for_all
            Fun.id
            (List.map
               (judge engine)
               (compare_tables ~grouped outputs columns expected actual)))
       engines)
;;

let caught engine verdict =
  verdict.disagreements <> []
  ||
  (Printf.printf "%s: %s was not caught\n%!" engine.name verdict.output.label;
   false)
;;

let rejects_missing ~directory engines =
  let file = write directory "missing.csv" [ [ Some "1"; None ] ] in
  List.for_all
    Fun.id
    (List.concat_map
       (fun claim ->
          let source = program file [ Claim.expression claim Error ] in
          let diagnostic engine = (engine.run source).diagnostic in
          let expected = diagnostic reference in
          if expected = None then failwith "the reference accepts a missing value";
          List.map
            (fun engine ->
               let actual = diagnostic engine in
               actual = expected
               ||
               (Printf.printf
                  "%s: %s of a missing value gives %s, and the reference gives %s\n%!"
                  engine.name
                  claim.Claim.name
                  (Option.value actual ~default:"no error")
                  (Option.value expected ~default:"no error");
                false))
            (List.filter (fun engine -> engine.checked) engines))
       Claim.all)
;;

let check length =
  with_directory
  @@ fun directory ->
  with_sessions ~threads:1
  @@ fun one_thread ->
  with_sessions ~threads:4
  @@ fun four_threads ->
  let single = one_thread @ scripts in
  let every = four_threads @ single in
  let columns = Columns.up_to length Columns.floats in
  let complete = List.filter (List.for_all Option.is_some) columns in
  let small = Columns.up_to (min length 3) Columns.floats in
  let compare = table ~directory in
  let results =
    List.map
      (fun run -> run ())
      [ (fun () ->
          compare ~name:"grouped" every (faithful Claim.all [ Skip; Keep ]) columns report)
      ; (fun () ->
          compare ~name:"complete" every (faithful Claim.all [ Error ]) complete report)
      ; (fun () ->
          compare
            ~grouped:false
            ~name:"empty"
            every
            (faithful Claim.all [ Skip; Keep; Error ])
            [ [] ]
            report)
      ; (fun () -> compare ~name:"planted" single planted small caught)
      ; (fun () -> rejects_missing ~directory single)
      ]
  in
  List.for_all Fun.id results
;;

let profile lengths =
  with_directory
  @@ fun directory ->
  with_sessions
  @@ fun sessions ->
  let engines = (reference :: sessions) @ scripts in
  List.iter
    (fun length ->
       let columns = Columns.up_to length Columns.floats in
       let file = write directory (Printf.sprintf "cases%d.csv" length) columns in
       let outputs = faithful Claim.all [ Skip ] in
       List.iter
         (fun engine ->
            let _, seconds = run_on file engine outputs (fun o -> o.actual) in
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
