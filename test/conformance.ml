open Rupam_fixture
module Target = Rupam.Target

let usage problem =
  prerr_endline
    (problem
     ^ "\n\
        usage: conformance [--pending | --triage | --targets | --target NAME...] [ID...]\n"
     ^ "NAME is one of "
     ^ String.concat ", " (List.map fst Target.targets));
  exit 2
;;

let chosen_targets, chosen_ids =
  let rec chosen (targets, ids) = function
    | "--target" :: name :: rest ->
      (match List.assoc_opt name Target.targets with
       | Some target -> chosen (target :: targets, ids) rest
       | None -> usage ("unknown target " ^ name))
    | [ "--target" ] -> usage "--target needs a target name"
    | ("--pending" | "--triage" | "--targets") :: rest -> chosen (targets, ids) rest
    | argument :: _ when String.starts_with ~prefix:"-" argument ->
      usage ("unknown argument " ^ argument)
    | id :: rest -> chosen (targets, id :: ids) rest
    | [] -> List.rev targets, List.rev ids
  in
  chosen ([], []) (List.tl (Array.to_list Sys.argv))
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
        Some (id ^ ": " ^ String.concat "; " problems)
      | { id; status = Active | Dialect _; _ }, Unspecified ->
        Some (id ^ ": no program or expectation")
      | { id; status = Pending; _ }, Passed -> Some (id ^ ": now passes; mark it active")
      | { id; status = Pending; _ }, Failed problems when Array.mem "--pending" Sys.argv
        ->
        print_endline (id ^ " (pending): " ^ String.concat "; " problems);
        None
      | _ -> None)
    results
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
         Fixture.on_targets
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
           (Printf.sprintf
              "%s on %s: %s"
              f.id
              (Target.name target)
              (String.concat "; " problems))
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
    if Array.mem "--triage" Sys.argv
    then triage selected
    else if Array.mem "--targets" Sys.argv || chosen_targets <> []
    then on_targets selected
    else if chosen_ids <> []
    then reference selected
    else declared fixtures @ reference fixtures
  in
  List.iter prerr_endline failures;
  if failures <> [] then exit 1
;;
