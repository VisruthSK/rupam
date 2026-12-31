open Rupam_fixture
open Rupam_case
module Target = Rupam.Target

let usage problem =
  prerr_endline
    (problem
     ^ "\n\
        usage: conformance [--pending | --triage | --b2t2 | --targets | --target \
        NAME...] [ID...]\n\
       \       conformance --emit DIRECTORY --target NAME ID...\n\
       \       conformance --recorded DIRECTORY --target NAME ID...\n"
     ^ "NAME is one of "
     ^ String.concat ", " (List.map fst Target.targets));
  exit 2
;;

type scripts =
  | Run_here
  | Emit of string
  | Recorded of string

let scripts, arguments =
  match List.tl (Array.to_list Sys.argv) with
  | "--emit" :: directory :: rest -> Emit directory, rest
  | "--recorded" :: directory :: rest -> Recorded directory, rest
  | arguments -> Run_here, arguments
;;

let chosen_targets, chosen_ids =
  let rec chosen (targets, ids) = function
    | "--target" :: name :: rest ->
      (match List.assoc_opt name Target.targets with
       | Some target -> chosen (target :: targets, ids) rest
       | None -> usage ("unknown target " ^ name))
    | [ "--target" ] -> usage "--target needs a target name"
    | ("--pending" | "--triage" | "--b2t2" | "--targets") :: rest ->
      chosen (targets, ids) rest
    | argument :: _ when String.starts_with ~prefix:"-" argument ->
      usage ("unknown argument " ^ argument)
    | id :: rest -> chosen (targets, id :: ids) rest
    | [] -> List.rev targets, List.rev ids
  in
  chosen ([], []) arguments
;;

let targets = if chosen_targets = [] then Target.all else chosen_targets

let triage fixtures =
  let groups = Hashtbl.create 16 in
  List.iter
    (fun (f : Fixture.t) ->
       match f.status, f.source with
       | Pending, Some source ->
         let outcome = Fixture.evaluate source in
         let key = Option.value outcome.diagnostic ~default:"wrong or missing value" in
         Hashtbl.replace
           groups
           key
           (f.id :: Option.value (Hashtbl.find_opt groups key) ~default:[])
       | Pending, None ->
         let key = "needs a program" in
         Hashtbl.replace
           groups
           key
           (f.id :: Option.value (Hashtbl.find_opt groups key) ~default:[])
       | _ -> ())
    fixtures;
  Hashtbl.to_seq groups
  |> List.of_seq
  |> List.sort (fun (_, a) (_, b) -> compare (List.length b) (List.length a))
  |> List.iter (fun (key, ids) ->
    Printf.printf
      "%3d  %-28s %s\n"
      (List.length ids)
      key
      (String.concat " " (List.rev ids)));
  []
;;

let reference fixtures =
  let results = List.map (fun (f : Fixture.t) -> f, Fixture.check f) fixtures in
  let count p = List.length (List.filter p results) in
  Printf.printf
    "conformance: %d active, %d pending (%d runnable)\n"
    (count (fun (f, _) -> f.Fixture.status <> Pending))
    (count (fun (f, _) -> f.status = Pending))
    (count (fun (f, r) -> f.status = Pending && r <> Fixture.Unspecified));
  List.filter_map
    (function
      | { Fixture.id; status = Active | Dialect _; _ }, Fixture.Failed problems ->
        Some (id, id ^ ": " ^ String.concat "; " problems)
      | { id; status = Active | Dialect _; _ }, Unspecified ->
        Some (id, id ^ ": no program or expectation")
      | { id; status = Pending; _ }, Passed ->
        Some (id, id ^ ": now passes; mark it active")
      | { id; status = Pending; _ }, Failed problems when Array.mem "--pending" Sys.argv
        ->
        print_endline (id ^ " (pending): " ^ String.concat "; " problems);
        None
      | _ -> None)
    results
;;

let run_on target fixtures =
  match scripts with
  | Recorded directory ->
    List.map (fun f -> f, Fixture.on_recorded ~directory target f) fixtures
  | Run_here | Emit _ -> Fixture.on_targets target fixtures
;;

let on_targets fixtures =
  let runs =
    List.concat_map
      (fun (f : Fixture.t) ->
         List.filter_map
           (fun target ->
              match f.status with
              | Active -> Some (target, f)
              | Dialect listed when List.mem target listed -> Some (target, f)
              | Dialect _ | Pending -> None)
           targets)
      fixtures
  in
  let results =
    List.concat_map
      (fun target ->
         run_on
           target
           (List.filter_map (fun (t, f) -> if t = target then Some f else None) runs)
         |> List.map (fun (f, result) -> target, f, result))
      targets
  in
  let count wanted =
    List.length
      (List.filter
         (fun (_, _, result) ->
            match wanted, result with
            | `Passed, Fixture.Passed | `Unspecified, Unspecified -> true
            | _ -> false)
         results)
  in
  Printf.printf
    "conformance on targets: %d fixture runs, %d passed, %d not applicable\n"
    (List.length runs)
    (count `Passed)
    (count `Unspecified);
  List.filter_map
    (fun (target, (f : Fixture.t), result) ->
       match result with
       | Fixture.Failed problems ->
         Some
           ( f.id
           , Printf.sprintf
               "%s on %s: %s"
               f.id
               (Target.name target)
               (String.concat "; " problems) )
       | Passed | Unspecified -> None)
    results
;;

let declared fixtures =
  List.concat_map
    (fun verb ->
       let ({ name; cases; _ } : Rupam.Verb.declaration) = Rupam.Verb.declaration verb in
       let calls (f : Fixture.t) =
         match f.source with
         | Some source -> Astring.String.is_infix ~affix:(name ^ "(") source
         | None -> false
       in
       (if cases = [] then [ name ^ ": declares no conformance case" ] else [])
       @ List.filter_map
           (fun id ->
              match List.find_opt (fun (f : Fixture.t) -> f.id = id) fixtures with
              | None -> Some (name ^ ": declares " ^ id ^ ", which does not exist")
              | Some { status = Pending | Dialect _; _ } ->
                Some (name ^ ": declares " ^ id ^ ", which is not active on every target")
              | Some f when not (calls f) ->
                Some (name ^ ": declares " ^ id ^ ", which never calls it")
              | Some _ -> None)
           cases)
    Rupam.Verb.all
;;

let messages = List.map snd
let on_requested_targets = Array.mem "--targets" Sys.argv || chosen_targets <> []

let b2t2 fixtures =
  let items = B2t2.suite (Case.all "conformance") in
  let ids =
    List.concat_map
      (fun (item : B2t2.item) -> List.map (fun ((c : Case.t), _) -> c.id) item.cases)
      items
  in
  let suite = List.filter (fun (f : Fixture.t) -> List.mem f.id ids) fixtures in
  let failures =
    reference suite @ if on_requested_targets then on_targets suite else []
  in
  let failed id = List.mem_assoc id failures in
  let row name items =
    let count standing = B2t2.count ~failed standing items in
    Printf.printf
      "%-17s %7d %7d %7d %7d\n"
      name
      (count Passing)
      (count Pending)
      (count Failing)
      (List.length items)
  in
  Printf.printf "\n%-17s %7s %7s %7s %7s\n" "B2T2" "passing" "pending" "failing" "total";
  List.iter
    (fun part ->
       row
         (B2t2.heading part)
         (List.filter (fun (item : B2t2.item) -> item.part = part) items))
    B2t2.parts;
  row "All" items;
  failures
;;

let () =
  let fixtures = Fixture.all "conformance" in
  let selected =
    match chosen_ids with
    | [] -> fixtures
    | ids ->
      List.map
        (fun id ->
           match List.find_opt (fun (f : Fixture.t) -> f.id = id) fixtures with
           | Some f -> f
           | None -> usage ("no fixture " ^ id))
        ids
  in
  let failures =
    match scripts with
    | Emit directory ->
      List.iter
        (fun target -> List.iter (Fixture.emit ~directory target) selected)
        targets;
      []
    | Run_here | Recorded _ ->
      if Array.mem "--triage" Sys.argv
      then triage selected
      else if Array.mem "--b2t2" Sys.argv
      then messages (b2t2 fixtures)
      else if on_requested_targets
      then messages (on_targets selected)
      else if chosen_ids <> []
      then messages (reference selected)
      else declared fixtures @ messages (reference fixtures)
  in
  List.iter prerr_endline failures;
  if failures <> [] then exit 1
;;
