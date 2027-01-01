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

let scope () = Elaborate.environment ~inputs:F.inputs ~directory:"." ~strict:true ()

let signatures source =
  match Elaborate.program (scope ()) (Frontend.read source) with
  | env, items ->
    F.consistent items;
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
  let escaped = ref false in
  String.iteri
    (fun i c ->
       match c with
       | c when !escaped ->
         escaped := false;
         Buffer.add_char buffer c
       | '\\' when !quoted ->
         escaped := true;
         Buffer.add_char buffer c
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

let close limit a b =
  a = b
  ||
  match Float.of_string_opt a, Float.of_string_opt b with
  | Some x, Some y when approximate a && approximate b ->
    limit > 0. && Float.abs (x -. y) <= limit
  | _ -> false
;;

let rec same_row limits a b =
  match limits, a, b with
  | [], [], [] -> true
  | limit :: limits, a :: rest, b :: rest' ->
    close limit a b && same_row limits rest rest'
  | _ -> false
;;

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

let same_bag limits rows rows' =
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
          | Some block' -> perfect_matching (same_row limits) block block'
          | None -> false)
       parts
       true
;;

let blocks keys header limits rows =
  let positions =
    List.filter_map (fun k -> List.find_index (fun h -> h = k) header) keys
  in
  let key row = List.map (List.nth row) positions in
  let limits = key limits in
  List.fold_left
    (fun acc row ->
       match acc with
       | (k, block) :: rest when same_row limits k (key row) -> (k, row :: block) :: rest
       | _ -> (key row, [ row ]) :: acc)
    []
    rows
  |> List.rev_map snd
;;

let table_equal ~limits ordering expected actual =
  match String.split_on_char '\n' expected, String.split_on_char '\n' actual with
  | header :: rows, header' :: rows' when header = header' ->
    let parse = List.map cells in
    let rows = parse rows
    and rows' = parse rows' in
    let header = cells header in
    let limits =
      List.map (fun name -> Option.value (List.assoc_opt name limits) ~default:0.) header
    in
    let grouped rows =
      match ordering with
      | Generated.Unordered -> [ rows ]
      | Sorted keys -> blocks keys header limits rows
    in
    let a = grouped rows
    and b = grouped rows' in
    List.length a = List.length b && List.for_all2 (same_bag limits) a b
  | _ -> false
;;

let unsigned_zeros text =
  let length = String.length text in
  let part c = (c >= '0' && c <= '9') || c = 'e' || c = '.' in
  let zero i =
    i + 4 <= length
    && String.sub text i 4 = "-0.0"
    && (i + 4 = length || not (part text.[i + 4]))
    && (i = 0 || not (part text.[i - 1]))
  in
  String.to_seqi text
  |> Seq.filter_map (fun (i, c) -> if zero i then None else Some c)
  |> String.of_seq
;;

let agree
      ?(limits = lazy [])
      ?(either_error = fun _ -> false)
      ordering
      (expected : F.outcome)
      (actual : F.outcome)
  =
  match expected.diagnostic, actual.diagnostic, expected.value, actual.value with
  | Some d, Some d', _, _ -> d = d' || either_error d'
  | None, None, Some v, Some v' ->
    let v = unsigned_zeros v
    and v' = unsigned_zeros v' in
    v = v'
    || table_equal ~limits:[] ordering v v'
    || table_equal ~limits:(Lazy.force limits) ordering v v'
  | None, None, None, None -> true
  | _ -> false
;;

let show (o : F.outcome) =
  let typ = Option.fold ~none:"" ~some:(fun t -> "type " ^ t ^ "\n") o.typ in
  typ
  ^
  match o.diagnostic, o.value with
  | Some d, _ -> d ^ ": " ^ Option.value o.message ~default:""
  | None, Some v ->
    String.escaped v ^ Option.fold ~none:"" ~some:(( ^ ) "\n") o.validations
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

let place directory (p : Generated.program) =
  if not (Sys.file_exists directory) then Sys.mkdir directory 0o755;
  let move (t : Generated.table) =
    { t with file = directory ^ "/" ^ Filename.basename t.file }
  in
  let verbs =
    List.map
      (function
        | Generated.Join j -> Generated.Join { j with right = move j.right }
        | Generated.Bind_rows other -> Generated.Bind_rows (move other)
        | v -> v)
      p.verbs
  in
  let p = { Generated.input = move p.input; verbs } in
  Generated.write ~directory:"." p;
  p
;;

let relocate p =
  incr cases;
  place (Printf.sprintf "case%d" !cases) p
;;

let reference_cells p =
  match (F.evaluate (Generated.source p)).value with
  | None -> None
  | Some text ->
    (match String.split_on_char '\n' text with
     | [] -> None
     | header :: rows ->
       let rows = List.map cells rows in
       Some
         (List.mapi
            (fun i name -> name, List.map (fun row -> List.nth row i) rows)
            (cells header)))
;;

let rec subsets = function
  | [] -> Seq.return []
  | row :: rest ->
    Seq.concat_map (fun kept -> List.to_seq [ kept; row :: kept ]) (subsets rest)
;;

let with_right_rows choose (p : Generated.program) =
  let change (t : Generated.table) = { t with rows = choose t.rows } in
  { p with
    verbs =
      List.map
        (function
          | Generated.Join j -> Generated.Join { j with right = change j.right }
          | Generated.Bind_rows t -> Generated.Bind_rows (change t)
          | v -> v)
        p.verbs
  }
;;

let with_some_rows (p : Generated.program) =
  let with_input p rows = { p with Generated.input = { p.Generated.input with rows } } in
  let largest =
    List.fold_left
      (fun n (t : Generated.table) -> max n (List.length t.rows))
      0
      (Generated.tables p)
  in
  let positions = subsets (List.init largest Fun.id) in
  let kept positions rows = List.filteri (fun i _ -> List.mem i positions) rows in
  Seq.concat_map
    (fun p -> Seq.map (with_input p) (subsets p.Generated.input.rows))
    (List.to_seq [ p; with_right_rows (Fun.const []) p ])
  |> Seq.append
       (Seq.concat_map
          (fun chosen ->
             let p = with_right_rows (kept chosen) p in
             List.to_seq [ p; with_input p [] ])
          positions)
;;

let first_failing_step (p : Generated.program) =
  let through n = { p with verbs = List.filteri (fun i _ -> i < n) p.verbs } in
  Seq.init (List.length p.verbs + 1) through
  |> Seq.find (fun p -> (F.evaluate (Generated.source p)).diagnostic <> None)
;;

let probes = ref 0

let other_rows_fail_with p diagnostic =
  match first_failing_step p with
  | None -> false
  | Some step ->
    Seq.exists
      (fun p ->
         incr probes;
         let p = place (Printf.sprintf "probe%d" !probes) p in
         (F.evaluate (Generated.source p)).diagnostic = Some diagnostic)
      (with_some_rows step)
;;

let optional_column p name =
  match Elaborate.program (scope ()) (Frontend.read (Generated.source p)) with
  | _, items ->
    List.exists
      (function
        | Program.Define (_, { typ = { base = Table { fields; _ }; _ }; _ }) ->
          Option.fold ~none:false ~some:Ground.is_optional (List.assoc_opt name fields)
        | _ -> false)
      items
;;

let extractions = Generated.extractions ~optional:optional_column

type counterexample =
  | Pipeline of Generated.program
  | Helper of string * Generated.program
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
  let written (p : Generated.program) =
    let move (t : Generated.table) =
      { t with file = "conformance/data/property-" ^ Filename.basename t.file }
    in
    let p =
      { Generated.input = move p.input
      ; verbs =
          List.map
            (function
              | Generated.Join j -> Generated.Join { j with right = move j.right }
              | Generated.Bind_rows other -> Generated.Bind_rows (move other)
              | v -> v)
            p.verbs
      }
    in
    Generated.write ~directory p;
    Generated.source p
  in
  let source =
    match counterexample with
    | Source source -> source
    | Pipeline p -> written p
    | Helper (definition, p) -> definition ^ "\n" ^ written p
  in
  Out_channel.with_open_bin (directory ^ "/case.rp") (fun oc -> output_string oc source);
  Out_channel.with_open_bin (directory ^ "/outcomes.txt") (fun oc ->
    output_string oc report);
  failures := directory :: !failures
;;

let coverage = Hashtbl.create 16

let cover (p : Generated.program) =
  List.iter
    (fun v ->
       let name = Generated.verb_name v in
       Hashtbl.replace
         coverage
         name
         (1 + Option.value (Hashtbl.find_opt coverage name) ~default:0))
    p.verbs
;;

let disagreement ?program ~ordering source (expected : F.outcome) =
  let limits =
    lazy (Option.fold ~none:[] ~some:(Rounding.limits ~table:reference_cells) program)
  in
  let either_error diagnostic =
    Option.fold ~none:false ~some:(fun p -> other_rows_fail_with p diagnostic) program
  in
  let differs ?(reported = true) name (actual : F.outcome) =
    if
      agree ~limits ~either_error ordering expected actual
      && ((not reported)
          || expected.diagnostic <> None
          || expected.validations = actual.validations)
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
    then differs ~reported:false "compiled r-dplyr" (F.on_script Target.r_dplyr source)
    else None
  | None -> None
;;

let targets_agree (p : Generated.program) =
  let p = relocate p in
  let source = Generated.source p in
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
    match disagreement ~program:p ~ordering:(Generated.ordering p) source expected with
    | None -> true
    | Some report -> refute (Pipeline p) report)
;;

let column_cells (page : Page.t) =
  List.map (fun (c : Page.column) -> c.name, Ground.display c.typ, c.cells) page.columns
;;

let joined pages =
  match pages with
  | [] -> []
  | first :: _ ->
    List.mapi
      (fun i (name, typ, _) ->
         ( name
         , typ
         , Array.concat
             (List.map
                (fun page ->
                   let _, _, cells = List.nth (column_cells page) i in
                   cells)
                pages) ))
      (column_cells first)
;;

let pages_agree (p : Generated.program) =
  let p = relocate p in
  let source = Generated.source p in
  let t = tally "paged results" in
  t.programs <- t.programs + 1;
  if not (checks source)
  then (
    t.rejected <- t.rejected + 1;
    true)
  else (
    let random = Random.State.make [| seed; !cases |] in
    List.for_all
      (fun (name, session) ->
         match
           ignore (Session.submit session (Frontend.read source));
           Session.result session (Session.table session "t")
         with
         | exception Diagnostic.Error _ ->
           t.failed <- t.failed + 1;
           true
         | result ->
           let total = Session.total result in
           let whole = Session.page result ~offset:0 ~limit:total in
           let rec pages offset =
             if offset >= total
             then []
             else (
               let limit = 1 + Random.State.int random (1 + (total / 2)) in
               (offset, Session.page result ~offset ~limit) :: pages (offset + limit))
           in
           let parts = pages 0 in
           let names = List.map (fun (c : Page.column) -> c.name) whole.columns in
           let chosen =
             List.filter (fun _ -> Random.State.bool random) (List.rev names)
           in
           let projected = Session.page ~columns:chosen result ~offset:0 ~limit:total in
           let past = Session.page result ~offset:total ~limit:3 in
           let fail message =
             refute (Pipeline p) (Printf.sprintf "%s\n%s: %s" source name message)
           in
           (List.for_all
              (fun (offset, (page : Page.t)) ->
                 page.offset = offset && page.total = total)
              parts
            || fail "a page reports another offset or total than the one asked for")
           && (total = 0
               || joined (List.map snd parts) = column_cells whole
               || fail "pages differ from the whole result")
           && ((List.for_all
                  (fun (column, typ, cells) ->
                     List.exists (fun c -> c = (column, typ, cells)) (column_cells whole))
                  (column_cells projected)
                && List.sort
                     compare
                     (List.map (fun (c : Page.column) -> c.name) projected.columns)
                   = List.sort compare chosen)
               || fail
                    (Printf.sprintf
                       "the page of columns %s differs from those columns of the whole"
                       (String.concat ", " chosen)))
           && (List.for_all
                 (fun (c : Page.column) -> Array.length c.cells = 0)
                 past.columns
               || fail "a page past the last row has rows"))
      (Lazy.force sessions))
;;

let fresh = ref 0

let with_session ?target f =
  let name =
    match target with
    | Some name -> name
    | None ->
      incr fresh;
      List.nth targets (!fresh mod List.length targets)
  in
  let session = Session.create ~project:Project.standalone ~directory:"." in
  Fun.protect
    ~finally:(fun () -> Session.close session)
    (fun () ->
       Session.set_target session (List.assoc name Target.targets) ~origin:"property";
       f name session)
;;

let bound session =
  List.map
    (fun (name, _, description) -> name, description)
    (Scope.bindings (Session.env session))
;;

let read_file path = In_channel.with_open_bin path In_channel.input_all

let write_file path text =
  Out_channel.with_open_bin path (fun oc -> output_string oc text)
;;

let declared (table : Generated.table) : Lock.schema =
  { Lock.path = Filename.basename table.file
  ; columns =
      List.map
        (fun (c : Generated.column) ->
           { Lock.name = c.name
           ; type_ = (Generated.scalar_name c.scalar ^ if c.optional then "?" else "")
           })
        table.columns
  }
;;

let stale project path items =
  match Lock.require ~project ~source:path items with
  | _ -> false
  | exception Diagnostic.Error { code = Stale_lock; _ } -> true
;;

let saves_reloads_and_locks (p : Generated.program) =
  let p = relocate p in
  let definition, program =
    match extractions p with
    | (definition, extracted) :: _ -> Some definition, extracted
    | [] -> None, p
  in
  let source =
    Option.fold ~none:"" ~some:(fun d -> d ^ "\n") definition ^ Generated.source program
  in
  let counterexample =
    match definition with
    | Some definition -> Helper (definition, program)
    | None -> Pipeline program
  in
  let t = tally "saved, reloaded and locked analyses" in
  t.programs <- t.programs + 1;
  if not (checks source)
  then (
    t.rejected <- t.rejected + 1;
    true)
  else
    with_session (fun name session ->
      match Session.submit session (Frontend.read source) with
      | exception Diagnostic.Error _ ->
        t.failed <- t.failed + 1;
        true
      | _ ->
        let fail message =
          refute counterexample (Printf.sprintf "%s\n%s: %s" source name message)
        in
        let path = Printf.sprintf "case%d/analysis.rp" !cases in
        Session.save session path;
        let saved = read_file path in
        let before = bound session in
        let entry = Session.lock session in
        let project = Session.project session in
        let items = Session.items session in
        let input =
          Filename.concat (Filename.dirname path) (Filename.basename program.input.file)
        in
        let original = read_file input in
        let reloaded =
          with_session ~target:name (fun _ reloaded ->
            Session.load reloaded path;
            let resaved = path ^ ".again" in
            Session.save reloaded resaved;
            bound reloaded, read_file resaved)
        in
        (fst reloaded = before || fail "the reloaded analysis binds different schemes")
        && (snd reloaded = saved || fail "saving the reloaded analysis changes its text")
        && (Lock.require ~project ~source:path items = entry
            || fail "the lock it just wrote is stale")
        && (List.for_all
              (fun (table : Generated.table) ->
                 table.inline || List.mem (declared table) entry.schemas)
              (Generated.tables program)
            || fail "the lock records schemas other than the declared ones")
        && (program.input.inline
            ||
            (write_file input (original ^ original);
             let changed = stale project path items in
             write_file input original;
             changed || fail "the lock accepts a changed input"))
        && ((not (stale project path items)) || fail "the lock rejects the restored input"))
;;

(* Operations and reductions over a vector that may hold missing items. *)
let vector_values =
  let* scalar = G.oneof_list Generated.[ Int; Float; Bool ] in
  let item = G.map Generated.expression (Generate.literal scalar) in
  let* first = item in
  let* rest =
    G.list_size (G.int_range 0 4) (G.oneof_weighted [ 3, item; 1, G.return "None" ])
  in
  let* items = G.shuffle_list (first :: rest) in
  let* policy = G.oneof_list [ "skip"; "keep" ] in
  let reduce f = Printf.sprintf "%s(v, missing = %s)" f policy in
  let numeric =
    [ "v * 2"
    ; "v / 2"
    ; "-v"
    ; "v * 1.5 + v"
    ; "abs(v)"
    ; "sign(v)"
    ; "round(v / 3, 1)"
    ; "pmax(v, 1)"
    ; "v > 1"
    ; "v > 0 or v < -2"
    ; "v == 1"
    ; "coalesce(v, 0)"
    ; "if (coalesce(v > 0, FALSE)) v else 0"
    ; "match? v[1] { w => w * 2 }"
    ; "match? v { w => w * 2 }"
    ; "match v { None => 0, w => w + 1 }"
    ; "match? v { ..<0 => \"low\", 0.. => \"high\" }"
    ; "match v, rev(v) { None, _ => 0, _, None => 1, a, b => a - b }"
    ; "match? v { w if coalesce(w > 1, FALSE) => w, _ => 0 }"
    ; "match? rev(v) { _ => v }"
    ; "match [None, 1, -1] { ..<0 => 1, 0.. => 2, None => 3 }"
    ; "positive(v)"
    ; "v - " ^ reduce "mean"
    ; "v - " ^ reduce "median"
    ; reduce "standardize"
    ; reduce "percent_rank"
    ]
    @ List.map
        reduce
        [ "sum"; "mean"; "median"; "min"; "max"; "prod"; "var"; "sd"; "mad" ]
  in
  let logical =
    [ "not v"
    ; "v and TRUE"
    ; "v and not v"
    ; "v or FALSE"
    ; "coalesce(v, FALSE)"
    ; "match v { TRUE => 1, FALSE => 2, None => 3 }"
    ; reduce "sum"
    ; reduce "mean"
    ; reduce "any"
    ; reduce "all"
    ]
  in
  let either =
    [ "some(v)"; "rev(v)"; reduce "first"; reduce "last"; reduce "n_distinct" ]
  in
  let* operation =
    G.oneof_list ((if scalar = Generated.Bool then logical else numeric) @ either)
  in
  let items = String.concat ", " items in
  let matches = String.starts_with ~prefix:"match" operation in
  let* through_helper = if matches then G.return false else G.bool in
  G.return
    (if through_helper
     then Printf.sprintf "{\n  change(v) := %s\n  change([%s])\n}" operation items
     else Printf.sprintf "{\n  v := [%s]\n  %s\n}" items operation)
;;

let values =
  let closed =
    let* scalar = G.oneof_list Generated.[ Int; Float; Bool; Text; Date ] in
    let* depth = G.int_range 0 4 in
    G.return (Generate.expression [] scalar depth)
  in
  let* shape = G.int_range 0 4 in
  let* expr = closed in
  match shape with
  | 0 -> G.map Generated.expression expr
  | 1 ->
    G.map
      (fun es -> "[" ^ String.concat ", " (List.map Generated.expression es) ^ "]")
      (G.list_size (G.int_range 1 4) expr)
  | 3 | 4 -> vector_values
  | _ ->
    let* other = closed in
    G.map2
      (fun a b ->
         Printf.sprintf "(%s, %s)" (Generated.expression a) (Generated.expression b))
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
    match disagreement ~ordering:Generated.Unordered source expected with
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

let side_by_side =
  let rec vector depth =
    if depth = 0
    then
      let* items = G.list_size (G.int_range 1 3) (G.int_range 1 9) in
      G.return ("[" ^ String.concat ", " (List.map string_of_int items) ^ "]")
    else
      let* inner = vector (depth - 1) in
      G.oneof_list
        [ inner
        ; "rev(" ^ inner ^ ")"
        ; "abs(" ^ inner ^ ")"
        ; "map(" ^ inner ^ ", fn(item) item + 1)"
        ; "(" ^ inner ^ ")[1..1]"
        ; "(1..length(" ^ inner ^ "))"
        ; Printf.sprintf "(if (TRUE) %s else rev(%s))" inner inner
        ]
  in
  let* left = G.(int_range 0 3 >>= vector) in
  let* right = G.(int_range 0 3 >>= vector) in
  let* named = G.bool in
  let a, b = if named then "a", "b" else left, right in
  let* operation =
    G.oneof_list
      [ Printf.sprintf "%s + %s" a b
      ; Printf.sprintf "add(%s, %s)" a b
      ; Printf.sprintf "pmax(%s, %s)" a b
      ; Printf.sprintf "coalesce(positive(%s - 5), %s)" a b
      ; Printf.sprintf "(%s > 4) and (%s > 4)" a b
      ; Printf.sprintf "round(%s / 3, %s)" a b
      ; Printf.sprintf "if (%s > 4) %s else 0" a b
      ; Printf.sprintf "match %s, %s { x, y => x + y }" a b
      ]
  in
  G.return
    (Printf.sprintf "add(x, y) := x + y\na := %s\nb := %s\nx := %s" left right operation)
;;

let lengths_known source =
  if not (checks source)
  then true
  else (
    let outcome = F.evaluate source in
    outcome.diagnostic <> Some (Diagnostic.name Length_mismatch)
    || refute
         (Source source)
         (source ^ "\nis accepted, and its vectors have different lengths"))
;;

let constants = ref 0

let constant_values body =
  let elaborated source = Elaborate.program (scope ()) (Frontend.read source) in
  let run items = fst (Reference.run ~root:(Sys.getcwd ()) [] items) in
  let source = value_source body in
  match elaborated source with
  | env, items ->
    let known (id : Program.id) =
      Option.map
        (Value.written
           ~other:(fun (v : Constant.nothing) ->
             match v with
             | _ -> .)
           (Printf.sprintf "%h"))
        (Scope.Stamps.find_opt id.stamp env.constants)
    in
    (match List.rev items with
     | Program.Define (id, _) :: _ when known id <> None ->
       incr constants;
       let constant = Option.get (known id) in
       (match List.assoc id.stamp (run items) with
        | v when Reference.exact v = constant -> true
        | v ->
          refute
            (Source source)
            (Printf.sprintf
               "%s\nconstant: %s\nreference: %s"
               source
               constant
               (Reference.exact v))
        | exception Diagnostic.Error d ->
          refute
            (Source source)
            (Printf.sprintf "%s\nconstant: %s\nreference: %s" source constant d.message))
     | _ -> true)
  | exception Diagnostic.Error d ->
    let depends_on_data =
      Printf.sprintf
        "on := length(Table([{a = 1}]) |> arrange(a) |> pull(a)) == 1\n\
         x := if (on) %s else %s"
        body
        body
    in
    (match elaborated depends_on_data with
     | exception Diagnostic.Error _ -> true
     | _, items ->
       incr constants;
       (match run items with
        | exception Diagnostic.Error d' when d.code = d'.code -> true
        | exception Diagnostic.Error d' ->
          refute
            (Source source)
            (Printf.sprintf "%s\nchecker: %s\nreference: %s" source d.message d'.message)
        | _ ->
          refute
            (Source source)
            (Printf.sprintf "%s\nchecker: %s\nreference: a value" source d.message)))
;;

let reference_runs (p : Generated.program) =
  let p = relocate p in
  let source = Generated.source p in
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

let round_trips (p : Generated.program) =
  let source = Generated.source p in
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

let spread n xs =
  let length = List.length xs in
  if length <= n
  then xs
  else List.filteri (fun i _ -> i * n / length <> (i + 1) * n / length) xs
;;

let without_helper =
  Result.map (List.filter (fun (name, _) -> name <> Generated.helper_name))
;;

let extraction_preserves (p : Generated.program) =
  let p = relocate p in
  let source = Generated.source p in
  let t = tally "extracted helpers" in
  match signatures source with
  | Error _ -> true
  | Ok _ as original ->
    let expected = lazy (F.evaluate source) in
    List.for_all
      (fun (definition, extracted) ->
         let extracted_source = definition ^ "\n" ^ Generated.source extracted in
         t.programs <- t.programs + 1;
         let fail message =
           refute
             (Helper (definition, extracted))
             (Printf.sprintf "%s\n%s\ninlined:\n%s" extracted_source message source)
         in
         match signatures extracted_source with
         | Error (reason, message) ->
           fail (Printf.sprintf "is rejected with %s: %s" reason message)
         | Ok _ as schemes ->
           let described =
             Result.fold ~error:(Fun.const "") ~ok:(fun bindings ->
               String.concat
                 "\n"
                 (List.map
                    (fun (name, description) -> name ^ " : " ^ description)
                    bindings))
           in
           (without_helper schemes = original
            || fail
                 (Printf.sprintf
                    "binds different schemes from the program with the helper inlined:\n\
                     %s\n\
                     inlined:\n\
                     %s"
                    (described (without_helper schemes))
                    (described original)))
           &&
           let actual = F.evaluate extracted_source in
           agree (Generated.ordering p) (Lazy.force expected) actual
           || fail
                (Printf.sprintf
                   "evaluates to\n%s\nbut inlined to\n%s"
                   (show actual)
                   (show (Lazy.force expected))))
      (spread 4 (extractions p))
;;

let helpers =
  let* count = G.int_range 2 4 in
  let* bodies =
    G.list_size
      (G.return count)
      (let* s = G.oneof_list Generated.[ Int; Float; Bool; Text ] in
       Generate.expression [ { name = "x"; scalar = s; optional = false } ] s 3)
  in
  G.return
    (List.mapi
       (fun i e -> Printf.sprintf "h%d(x) := %s" i (Generated.expression e))
       bodies)
;;

let checking_order definitions =
  let t = tally "independent definitions in any order" in
  t.programs <- t.programs + 1;
  let forward = signatures (String.concat "\n" definitions)
  and backward = signatures (String.concat "\n" (List.rev definitions)) in
  if Result.is_error forward then t.rejected <- t.rejected + 1;
  (match forward, backward with
   | Ok forward, Ok backward -> List.sort compare forward = List.sort compare backward
   | Error _, Error _ -> true
   | Ok _, Error _ | Error _, Ok _ -> false)
  ||
  let source = String.concat "\n" definitions in
  refute
    (Source source)
    (source ^ "\nschemes depend on the order of independent definitions")
;;

type mutation =
  | Replace of int * char
  | Insert of int * char
  | Delete of int
  | Truncate of int
  | Duplicate of int * int
  | Word of int * int32

let show_mutation = function
  | Replace (i, c) -> Printf.sprintf "replace %d with %C" i c
  | Insert (i, c) -> Printf.sprintf "insert %C at %d" c i
  | Delete i -> Printf.sprintf "delete %d" i
  | Truncate i -> Printf.sprintf "truncate at %d" i
  | Duplicate (i, n) -> Printf.sprintf "duplicate %d bytes at %d" n i
  | Word (i, w) -> Printf.sprintf "write %ld at %d" w i
;;

let mutate text mutation =
  let length = String.length text in
  let at i = if length = 0 then 0 else i mod length in
  let cut i = String.sub text 0 i, String.sub text i (length - i) in
  match mutation with
  | Replace (i, c) when length > 0 ->
    String.mapi (fun j d -> if j = at i then c else d) text
  | Insert (i, c) ->
    let before, after = cut (if length = 0 then 0 else i mod (length + 1)) in
    before ^ String.make 1 c ^ after
  | Delete i when length > 0 ->
    let before, after = cut (at i) in
    before ^ String.sub after 1 (String.length after - 1)
  | Truncate i -> fst (cut (if length = 0 then 0 else i mod length))
  | Duplicate (i, n) when length > 0 ->
    let start = at i in
    let n = min n (length - start) in
    let before, after = cut start in
    before ^ String.sub after 0 n ^ after
  | Word (i, w) when length >= 4 ->
    let start = at i land lnot 3 in
    let start = min start (length - 4) in
    let bytes = Bytes.of_string text in
    Bytes.set_int32_le bytes start w;
    Bytes.to_string bytes
  | Replace _ | Delete _ | Duplicate _ | Word _ -> text
;;

let mutations alphabet =
  let position = G.int_bound 4096 in
  let char = G.oneof [ G.oneof_list alphabet; G.char ] in
  let word =
    G.oneof
      [ G.oneof_list [ 0l; -1l; 1l; Int32.max_int; Int32.min_int; 8l; 0x7ffffff0l ]
      ; G.map Int32.of_int (G.int_range (-65536) 65536)
      ]
  in
  G.list_size
    (G.int_range 1 4)
    (G.oneof
       [ G.map2 (fun i c -> Replace (i, c)) position char
       ; G.map2 (fun i c -> Insert (i, c)) position char
       ; G.map (fun i -> Delete i) position
       ; G.map (fun i -> Truncate i) position
       ; G.map2 (fun i n -> Duplicate (i, n)) position (G.int_range 1 64)
       ; G.map2 (fun i w -> Word (i, w)) position word
       ])
;;

let mutated alphabet =
  QCheck.make
    ~print:(fun ms -> String.concat "; " (List.map show_mutation ms))
    ~shrink:QCheck.Shrink.list
    (mutations alphabet)
;;

let source_alphabet =
  String.to_seq "()[]{},|>:=\"`.-+*/<>!?_ \n0123456789abdtxy\\#" |> List.of_seq
;;

let parses_or_reports source =
  let t = tally "mutated sources" in
  t.programs <- t.programs + 1;
  match Frontend.read source with
  | exception Diagnostic.Error _ ->
    t.rejected <- t.rejected + 1;
    true
  | items ->
    let printed = Format.program items in
    (match Format.program (Frontend.read printed) with
     | reprinted ->
       reprinted = printed
       || refute
            (Source source)
            (Printf.sprintf
               "%s\nprints as\n%s\nwhich reprints as\n%s"
               source
               printed
               reprinted)
     | exception Diagnostic.Error d ->
       refute
         (Source source)
         (Printf.sprintf
            "%s\nprints as\n%s\nwhich does not parse: %s"
            source
            printed
            d.message))
    &&
    (ignore (signatures source);
     true)
;;

let arrow_seed =
  Filename.concat (Filename.dirname Sys.executable_name) "data/result.arrow"
;;

let arrow_bytes = lazy (In_channel.with_open_bin arrow_seed In_channel.input_all)

let reads_or_reports bytes =
  let t = tally "mutated result files" in
  t.programs <- t.programs + 1;
  let path = "mutated.arrow" in
  Out_channel.with_open_bin path (fun oc -> output_string oc bytes);
  match Arrow_result.open_ipc path with
  | exception Failure _ ->
    t.rejected <- t.rejected + 1;
    true
  | result ->
    Fun.protect
      ~finally:(fun () -> Arrow_result.close result)
      (fun () ->
         let rows = Arrow_result.rows result in
         let width = Array.length (Arrow_result.names result) in
         (match
            Arrow_result.cells
              result
              ~columns:(Array.init width Fun.id)
              ~offset:0
              ~limit:rows
          with
          | exception Failure _ -> ()
          | _ -> ());
         for row = 0 to rows - 1 do
           for column = 0 to width - 1 do
             match Arrow_result.value result row column with
             | exception Failure _ -> ()
             | _ -> ()
           done
         done;
         true)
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
let fuzzed = [ "mutated sources"; "mutated result files" ]

let thinly_accepted () =
  Hashtbl.fold
    (fun name t thin ->
       if
         (not (List.mem name fuzzed))
         && t.programs > 0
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
    QCheck.make ~print:Generated.source ~shrink:Generated.shrink Generate.program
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
        ~count:(400 * scale)
        ~name:"constants on the reference"
        (QCheck.make ~print:value_source values)
        (guarded (fun body -> Source (value_source body)) constant_values)
    ; QCheck.Test.make
        ~count:(200 * scale)
        ~name:"vectors of known lengths line up"
        (QCheck.make ~print:Fun.id side_by_side)
        (guarded (fun source -> Source source) lengths_known)
    ; QCheck.Test.make
        ~count:(100 * scale)
        ~name:"format round trips"
        program
        (guarded (fun p -> Pipeline p) round_trips)
    ; QCheck.Test.make
        ~count:(100 * scale)
        ~name:"extracted helpers"
        program
        (guarded (fun p -> Pipeline p) extraction_preserves)
    ; QCheck.Test.make
        ~count:(300 * scale)
        ~name:"mutated sources"
        (QCheck.pair program (mutated source_alphabet))
        (guarded
           (fun (p, ms) -> Source (List.fold_left mutate (Generated.source p) ms))
           (fun (p, ms) ->
              parses_or_reports (List.fold_left mutate (Generated.source p) ms)))
    ; QCheck.Test.make
        ~count:(300 * scale)
        ~name:"mutated result files"
        (mutated [ '\000'; '\255'; '\001' ])
        (guarded
           (fun ms -> Source (String.concat "; " (List.map show_mutation ms)))
           (fun ms ->
              reads_or_reports (List.fold_left mutate (Lazy.force arrow_bytes) ms)))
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
        ~count:(10 * scale)
        ~name:"paged results"
        program
        (guarded (fun p -> Pipeline p) pages_agree)
    ; QCheck.Test.make
        ~count:(2 * scale)
        ~name:"saved, reloaded and locked analyses"
        program
        (guarded (fun p -> Pipeline p) saves_reloads_and_locks)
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
    (fun d ->
       Printf.printf
         "failure recorded in %s; scripts/dev fixture ID %s makes it a pending fixture\n"
         (Filename.concat directory d)
         (Filename.concat directory d))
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
      Generated.verb_names
  with
  | [] -> ()
  | thin ->
    Printf.printf
      "verbs in fewer than %d checked programs: %s\n"
      floor
      (String.concat ", " thin);
    exit 1
;;
