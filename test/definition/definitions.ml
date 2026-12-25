open Rupam
open Rupam_native
module F = Rupam_fixture.Fixture

let functions = [ "mean"; "sd" ]

let program file =
  Printf.sprintf
    "t := read_csv(%S, schema = {case: Int, x: Float?}) |> summarize(%s, by = case)"
    file
    (String.concat
       ", "
       (List.map (fun f -> Printf.sprintf "%s_x := %s(x, missing = skip)" f f) functions))
;;

let write path text =
  Out_channel.with_open_bin path (fun channel -> output_string channel text)
;;

let timed run =
  let start = Unix.gettimeofday () in
  let (outcome : F.outcome) = run () in
  Option.iter
    (fun code ->
       failwith (code ^ ": " ^ Option.value outcome.message ~default:"no message"))
    outcome.diagnostic;
  Unix.gettimeofday () -. start
;;

let session name =
  let session = Session.create ~project:Project.standalone ~directory:"." in
  Session.set_target session (List.assoc name Target.targets) ~origin:"definitions";
  ignore (F.on_session session "1");
  name, F.on_session session
;;

let engines () =
  let sessions = List.map (fun t -> session (Target.name t)) Target.sessions in
  let scripts =
    List.filter_map
      (fun (name, target) ->
         if List.mem_assoc name sessions
         then None
         else Some (name, fun source -> F.on_script target source))
      Target.targets
  in
  (("reference", fun source -> F.evaluate source) :: sessions) @ scripts
;;

let profile lengths =
  let engines = engines () in
  let directory = Filename.temp_dir "rupam-definitions" "" in
  List.iter
    (fun length ->
       let columns = Columns.up_to length Columns.floats in
       let file = Filename.concat directory (Printf.sprintf "cases%d.csv" length) in
       write file (Columns.csv columns);
       let source = program (String.map (fun c -> if c = '\\' then '/' else c) file) in
       List.iter
         (fun (name, run) ->
            let seconds = timed (fun () -> run source) in
            Printf.printf
              "%-14s %6d columns %7d rows %8.3f s %10.0f comparisons/s\n%!"
              name
              (Columns.count columns)
              (Columns.rows columns)
              seconds
              (float (Columns.count columns * List.length functions) /. seconds))
         engines)
    lengths
;;

let () =
  match Array.to_list Sys.argv with
  | _ :: "profile" :: lengths when lengths <> [] ->
    profile (List.map int_of_string lengths)
  | _ -> prerr_endline "Usage: definitions profile LENGTH..."
;;
