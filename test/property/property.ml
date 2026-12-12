open Rupam
open Rupam_native
module F = Rupam_fixture.Fixture
module G = QCheck.Gen

let ( let* ) = G.( >>= )
let mode = if Array.length Sys.argv > 1 then Sys.argv.(1) else "reference"

let scale =
  Option.value
    ~default:(if mode = "targets" then 5 else 1)
    (Option.bind (Sys.getenv_opt "RUPAM_PROPERTY_SCALE") int_of_string_opt)
;;

let seed =
  match Sys.getenv_opt "RUPAM_PROPERTY_SEED" with
  | Some "random" ->
    Random.self_init ();
    Random.bits ()
  | Some s ->
    (match int_of_string_opt s with
     | Some s -> s
     | None -> failwith ("RUPAM_PROPERTY_SEED must be an integer or random, not " ^ s))
  | None -> 0
;;

let scope () = Scope.empty ~inputs:Native.inputs ~directory:"." ~strict:true ()

let signatures source =
  match Elaborate.program (scope ()) (Frontend.read source) with
  | env, _ ->
    Ok (List.map (fun (name, _, description) -> name, description) (Scope.bindings env))
  | exception Diagnostic.Error d -> Error (Diagnostic.name d.code, d.message)
;;

let reasons = Hashtbl.create 8

let checks source =
  match signatures source with
  | Ok _ -> true
  | Error (reason, message) ->
    Hashtbl.replace
      reasons
      reason
      ((source ^ message ^ "\n")
       :: Option.value (Hashtbl.find_opt reasons reason) ~default:[]);
    false
;;

type tally =
  { mutable programs : int
  ; mutable rejected : int
  ; mutable failed : int
  }

let tallies = Hashtbl.create 8

let tally name =
  match Hashtbl.find_opt tallies name with
  | Some t -> t
  | None ->
    let t = { programs = 0; rejected = 0; failed = 0 } in
    Hashtbl.replace tallies name t;
    t
;;

let cells line =
  let buffer = Buffer.create 16 in
  let cells = ref [] in
  let quoted = ref false in
  String.iteri
    (fun i c ->
       match c with
       | '"' ->
         Buffer.add_char buffer c;
         if not (!quoted && i + 1 < String.length line && line.[i + 1] = '"')
         then quoted := not !quoted
       | ',' when not !quoted ->
         cells := Buffer.contents buffer :: !cells;
         Buffer.clear buffer
       | c -> Buffer.add_char buffer c)
    line;
  List.rev (Buffer.contents buffer :: !cells)
;;

let approximate cell =
  String.exists (fun c -> c = '.' || c = 'e') cell && Float.of_string_opt cell <> None
;;

let close a b =
  a = b
  ||
  match Float.of_string_opt a, Float.of_string_opt b with
  | Some x, Some y when approximate a && approximate b ->
    Float.abs (x -. y) <= Float.max 1e-12 (1e-8 *. Float.max (Float.abs x) (Float.abs y))
  | _ -> false
;;

let same_row a b = List.length a = List.length b && List.for_all2 close a b

let exact_part row =
  List.map (fun cell -> if approximate cell then None else Some cell) row
;;

let perfect_matching same xs ys =
  let xs = Array.of_list xs
  and ys = Array.of_list ys in
  let owner = Array.make (Array.length ys) None in
  let rec augment seen x =
    Seq.exists
      (fun y ->
         (not seen.(y))
         && same xs.(x) ys.(y)
         && (seen.(y) <- true;
             match owner.(y) with
             | None -> true
             | Some other -> augment seen other)
         &&
         (owner.(y) <- Some x;
          true))
      (Seq.init (Array.length ys) Fun.id)
  in
  Array.length xs = Array.length ys
  && Seq.for_all
       (fun x -> augment (Array.make (Array.length ys) false) x)
       (Seq.init (Array.length xs) Fun.id)
;;

let same_bag rows rows' =
  let partition rows =
    let parts = Hashtbl.create 16 in
    List.iter
      (fun row ->
         let part = exact_part row in
         Hashtbl.replace
           parts
           part
           (row :: Option.value (Hashtbl.find_opt parts part) ~default:[]))
      rows;
    parts
  in
  let parts = partition rows
  and parts' = partition rows' in
  Hashtbl.length parts = Hashtbl.length parts'
  && Hashtbl.fold
       (fun part block same ->
          same
          &&
          match Hashtbl.find_opt parts' part with
          | Some block' -> perfect_matching same_row block block'
          | None -> false)
       parts
       true
;;

let blocks keys header rows =
  let positions =
    List.filter_map (fun k -> List.find_index (fun h -> h = k) header) keys
  in
  let key row = List.map (List.nth row) positions in
  List.fold_left
    (fun acc row ->
       match acc with
       | (k, block) :: rest when same_row k (key row) -> (k, row :: block) :: rest
       | _ -> (key row, [ row ]) :: acc)
    []
    rows
  |> List.rev_map snd
;;

let table_equal ordering expected actual =
  match String.split_on_char '\n' expected, String.split_on_char '\n' actual with
  | header :: rows, header' :: rows' when header = header' ->
    let parse = List.map cells in
    let rows = parse rows
    and rows' = parse rows' in
    let header = cells header in
    let grouped rows =
      match ordering with
      | Program.Unordered -> [ rows ]
      | Sorted keys -> blocks keys header rows
    in
    let a = grouped rows
    and b = grouped rows' in
    List.length a = List.length b && List.for_all2 same_bag a b
  | _ -> false
;;

let agree ordering (expected : F.outcome) (actual : F.outcome) =
  match expected.diagnostic, actual.diagnostic, expected.value, actual.value with
  | Some d, Some d', _, _ -> d = d'
  | None, None, Some v, Some v' -> v = v' || table_equal ordering v v'
  | None, None, None, None -> true
  | _ -> false
;;

let show (o : F.outcome) =
  let typ = Option.fold ~none:"" ~some:(fun t -> "type " ^ t ^ "\n") o.typ in
  typ
  ^
  match o.diagnostic, o.value with
  | Some d, _ -> d ^ ": " ^ Option.value o.message ~default:""
  | None, Some v -> String.escaped v
  | None, None -> "<nothing>"
;;

let targets = List.map Target.name Target.sessions
let scripted = ref 0

let sessions =
  lazy
    (List.map
       (fun name ->
          let session = Session.create ~project:Project.standalone ~directory:"." in
          Session.set_target session (List.assoc name Target.targets) ~origin:"property";
          name, session)
       targets)
;;

let cases = ref 0

let relocate (p : Program.program) =
  incr cases;
  let directory = Printf.sprintf "case%d" !cases in
  if not (Sys.file_exists directory) then Sys.mkdir directory 0o755;
  let move (t : Program.table) =
    { t with file = directory ^ "/" ^ Filename.basename t.file }
  in
  let verbs =
    List.map
      (function
        | Program.Join j -> Program.Join { j with right = move j.right }
        | v -> v)
      p.verbs
  in
  let p = { Program.input = move p.input; verbs } in
  Program.write ~directory:"." p;
  p
;;

type counterexample =
  | Pipeline of Program.program
  | Source of string

let latest = ref None

let refute counterexample report =
  latest := Some (counterexample, report);
  QCheck.Test.fail_report report
;;

let guarded counterexample property x =
  let before = !latest in
  match property x with
  | holds -> holds
  | exception exn when !latest == before ->
    refute (counterexample x) (Printexc.to_string exn)
;;

let failures = ref []

let record test (counterexample, report) =
  let slug = String.map (fun c -> if c = ' ' then '-' else c) test in
  let directory = Printf.sprintf "failures/%s" slug in
  let rec mkdirs d =
    if not (Sys.file_exists d)
    then (
      mkdirs (Filename.dirname d);
      Sys.mkdir d 0o755)
  in
  mkdirs (directory ^ "/conformance/data");
  let source =
    match counterexample with
    | Source source -> source
    | Pipeline p ->
      let move (t : Program.table) =
        { t with
          file =
            Printf.sprintf
              "conformance/data/property-%d-%s-%s"
              seed
              slug
              (Filename.basename t.file)
        }
      in
      let p =
        { Program.input = move p.input
        ; verbs =
            List.map
              (function
                | Program.Join j -> Program.Join { j with right = move j.right }
                | v -> v)
              p.verbs
        }
      in
      Program.write ~directory p;
      Program.source p
  in
  Out_channel.with_open_bin (directory ^ "/case.rp") (fun oc -> output_string oc source);
  Out_channel.with_open_bin (directory ^ "/outcomes.txt") (fun oc ->
    output_string oc report);
  failures := directory :: !failures
;;

let coverage = Hashtbl.create 16

let cover (p : Program.program) =
  List.iter
    (fun v ->
       let name = Program.verb_name v in
       Hashtbl.replace
         coverage
         name
         (1 + Option.value (Hashtbl.find_opt coverage name) ~default:0))
    p.verbs
;;

let disagreement ~ordering source (expected : F.outcome) =
  let differs name (actual : F.outcome) =
    if agree ordering expected actual
    then None
    else
      Some
        (Printf.sprintf
           "%s\nreference:\n%s\n%s:\n%s"
           source
           (show expected)
           name
           (show actual))
  in
  match
    List.find_map
      (fun (name, session) -> differs name (F.on_session session source))
      (Lazy.force sessions)
  with
  | Some _ as found -> found
  | None when expected.diagnostic = None ->
    incr scripted;
    if !scripted mod 4 = 0
    then differs "compiled r-dplyr" (F.on_script Target.r_dplyr source)
    else None
  | None -> None
;;

let targets_agree (p : Program.program) =
  let p = relocate p in
  let source = Program.source p in
  let t = tally "generated pipelines" in
  t.programs <- t.programs + 1;
  if not (checks source)
  then (
    t.rejected <- t.rejected + 1;
    true)
  else (
    cover p;
    let expected = F.evaluate source in
    if expected.diagnostic <> None then t.failed <- t.failed + 1;
    match disagreement ~ordering:(Program.ordering p) source expected with
    | None -> true
    | Some report -> refute (Pipeline p) report)
;;

let values =
  let closed =
    let* scalar = G.oneof_list Program.[ Int; Float; Bool; Text; Date ] in
    let* depth = G.int_range 0 4 in
    G.return (Generate.expression [] scalar depth)
  in
  let* shape = G.int_range 0 2 in
  let* expr = closed in
  match shape with
  | 0 -> G.map Program.expression expr
  | 1 ->
    G.map
      (fun es -> "[" ^ String.concat ", " (List.map Program.expression es) ^ "]")
      (G.list_size (G.int_range 1 4) expr)
  | _ ->
    let* other = closed in
    G.map2
      (fun a b -> Printf.sprintf "(%s, %s)" (Program.expression a) (Program.expression b))
      expr
      other
;;

let value_source body = "x := " ^ body

let values_agree body =
  let source = value_source body in
  let t = tally "generated values" in
  t.programs <- t.programs + 1;
  if not (checks source)
  then (
    t.rejected <- t.rejected + 1;
    true)
  else (
    let expected = F.evaluate source in
    if expected.diagnostic <> None then t.failed <- t.failed + 1;
    match disagreement ~ordering:Program.Unordered source expected with
    | None -> true
    | Some report -> refute (Source source) report)
;;

let values_run body =
  let source = value_source body in
  let t = tally "generated values on the reference" in
  t.programs <- t.programs + 1;
  if not (checks source)
  then (
    t.rejected <- t.rejected + 1;
    true)
  else (
    let outcome = F.evaluate source in
    if outcome.diagnostic <> None then t.failed <- t.failed + 1;
    match outcome.diagnostic, outcome.value with
    | Some d, _ when d = Diagnostic.name Internal_error ->
      refute (Source source) (Printf.sprintf "%s\nreference:\n%s" source (show outcome))
    | None, None -> refute (Source source) (Printf.sprintf "%s\nproduced no value" source)
    | _ -> true)
;;

let reference_runs (p : Program.program) =
  let p = relocate p in
  let source = Program.source p in
  let t = tally "checked pipelines on the reference" in
  t.programs <- t.programs + 1;
  if not (checks source)
  then (
    t.rejected <- t.rejected + 1;
    true)
  else (
    cover p;
    let outcome = F.evaluate source in
    if outcome.diagnostic <> None then t.failed <- t.failed + 1;
    outcome.diagnostic <> Some (Diagnostic.name Internal_error)
    || refute (Pipeline p) (Printf.sprintf "%s\nreference:\n%s" source (show outcome)))
;;

let round_trips (p : Program.program) =
  let source = Program.source p in
  let t = tally "format round trips" in
  t.programs <- t.programs + 1;
  match Frontend.read source with
  | exception Diagnostic.Error _ ->
    t.rejected <- t.rejected + 1;
    true
  | items ->
    let printed = Format.program items in
    let reprinted = Format.program (Frontend.read printed) in
    (printed = reprinted
     || refute
          (Source source)
          (Printf.sprintf "printed:\n%s\nreprinted:\n%s" printed reprinted))
    && (signatures source = signatures printed
        || refute
             (Source source)
             (Printf.sprintf "%s\nchecks differently once printed as\n%s" source printed)
       )
;;

let helpers =
  let* count = G.int_range 2 4 in
  let* bodies =
    G.list_size
      (G.return count)
      (let* s = G.oneof_list Program.[ Int; Float; Bool; Text ] in
       Generate.expression [ { name = "x"; scalar = s; optional = false } ] s 3)
  in
  G.return
    (List.mapi (fun i e -> Printf.sprintf "h%d(x) := %s" i (Program.expression e)) bodies)
;;

let checking_order definitions =
  let t = tally "independent definitions in any order" in
  t.programs <- t.programs + 1;
  let forward = signatures (String.concat "\n" definitions)
  and backward = signatures (String.concat "\n" (List.rev definitions)) in
  let sorted = Result.map (List.sort compare) in
  if Result.is_error forward then t.rejected <- t.rejected + 1;
  sorted forward = sorted backward
  ||
  let source = String.concat "\n" definitions in
  refute
    (Source source)
    (source ^ "\nschemes depend on the order of independent definitions")
;;

let report_failure (QCheck2.Test.Test cell as test) =
  latest := None;
  match QCheck.Test.check_exn ~rand:(Random.State.make [| seed |]) test with
  | () -> false
  | exception exn ->
    prerr_endline (Printexc.to_string exn);
    Option.iter (record (QCheck2.Test.get_name cell)) !latest;
    true
;;

let acceptance = 0.9

let thinly_accepted () =
  Hashtbl.fold
    (fun name t thin ->
       if
         t.programs > 0
         && float_of_int (t.programs - t.rejected) < acceptance *. float_of_int t.programs
       then name :: thin
       else thin)
    tallies
    []
;;

let () =
  let directory =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "rupam-property-%d" seed)
  in
  if not (Sys.file_exists directory) then Sys.mkdir directory 0o755;
  Sys.chdir directory;
  Printf.printf
    "property seed %d (RUPAM_PROPERTY_SEED=%d reproduces it) in %s; rerun a failing \
     program there with scripts/dev eval\n\
     %!"
    seed
    seed
    directory;
  let program =
    QCheck.make ~print:Program.source ~shrink:Program.shrink Generate.program
  in
  let reference =
    [ QCheck.Test.make
        ~count:(200 * scale)
        ~name:"checked pipelines on the reference"
        program
        (guarded (fun p -> Pipeline p) reference_runs)
    ; QCheck.Test.make
        ~count:(200 * scale)
        ~name:"generated values on the reference"
        (QCheck.make ~print:value_source values)
        (guarded (fun body -> Source (value_source body)) values_run)
    ; QCheck.Test.make
        ~count:(100 * scale)
        ~name:"format round trips"
        program
        (guarded (fun p -> Pipeline p) round_trips)
    ; QCheck.Test.make
        ~count:(100 * scale)
        ~name:"independent definitions in any order"
        (QCheck.make ~print:(String.concat "\n") helpers)
        (guarded
           (fun definitions -> Source (String.concat "\n" definitions))
           checking_order)
    ]
  in
  let targets =
    [ QCheck.Test.make
        ~count:(40 * scale)
        ~name:"generated pipelines"
        program
        (guarded (fun p -> Pipeline p) targets_agree)
    ; QCheck.Test.make
        ~count:(60 * scale)
        ~name:"generated values"
        (QCheck.make ~print:value_source values)
        (guarded (fun body -> Source (value_source body)) values_agree)
    ]
  in
  let tests = if mode = "targets" then targets else reference in
  let failed = List.filter report_failure tests in
  Hashtbl.iter
    (fun name t ->
       Printf.printf
         "property %s: %d programs, %d rejected by the checker, %d failed in the reference\n"
         name
         t.programs
         t.rejected
         t.failed)
    tallies;
  if Hashtbl.length coverage > 0
  then
    Printf.printf
      "verbs in checked programs: %s\n"
      (String.concat
         ", "
         (List.map
            (fun (name, n) -> Printf.sprintf "%s %d" name n)
            (List.sort compare (List.of_seq (Hashtbl.to_seq coverage)))));
  Hashtbl.iter
    (fun reason sources ->
       Printf.printf
         "rejected %d times with %s, for example:\n%s"
         (List.length sources)
         reason
         (List.hd sources))
    reasons;
  List.iter
    (fun d -> Printf.printf "failure recorded in %s\n" (Filename.concat directory d))
    !failures;
  if Lazy.is_val sessions
  then List.iter (fun (_, s) -> Session.close s) (Lazy.force sessions);
  if failed <> [] then exit 1;
  (match thinly_accepted () with
   | [] -> ()
   | thin ->
     Printf.printf
       "the checker accepted fewer than %.0f%% of the programs generated for %s\n"
       (100. *. acceptance)
       (String.concat ", " thin);
     exit 1);
  let floor = if mode = "targets" then scale else 3 * scale in
  match
    List.filter
      (fun name -> Option.value (Hashtbl.find_opt coverage name) ~default:0 < floor)
      Program.verb_names
  with
  | [] -> ()
  | thin ->
    Printf.printf
      "verbs in fewer than %d checked programs: %s\n"
      floor
      (String.concat ", " thin);
    exit 1
;;
