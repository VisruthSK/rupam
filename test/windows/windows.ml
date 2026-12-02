open Rupam
open Rupam_native

let rows = 20_000
let check label ok = if not ok then failwith label
let key i = if i mod 11 = 0 then None else Some (i * 7919 mod 13)

let csv path ?(extra = 0) n =
  Out_channel.with_open_bin path (fun oc ->
    output_string oc "id,k,x\n";
    for i = 0 to n - 1 do
      Printf.fprintf
        oc
        "%d,%s,%d\n"
        (i + extra)
        (Option.fold ~none:"" ~some:string_of_int (key i))
        (i mod 97)
    done)
;;

let submit session source = Session.submit session (Frontend.read source)

let ids result ~offset ~limit =
  match (Session.page ~columns:[ "id" ] result ~offset ~limit).columns with
  | [ { cells; _ } ] ->
    Array.to_list (Array.map (fun c -> int_of_string (Option.get c)) cells)
  | _ -> failwith "expected one column"
;;

let rec pages result ~size offset =
  if offset >= Session.total result
  then []
  else ids result ~offset ~limit:size @ pages result ~size (offset + size)
;;

let missing_last direction a b =
  match key a, key b with
  | None, None -> 0
  | None, Some _ -> 1
  | Some _, None -> -1
  | Some a, Some b -> direction (compare a b)
;;

let all = List.init rows Fun.id

let cases =
  [ "", all
  ; " |> arrange(k)", List.stable_sort (missing_last Fun.id) all
  ; " |> arrange(desc(k))", List.stable_sort (missing_last Int.neg) all
  ; " |> filter(x < 5)", List.filter (fun i -> i mod 97 < 5) all
  ; ( " |> filter(x < 50) |> mutate(y = x * 2) |> arrange(desc(y))"
    , List.stable_sort
        (fun a b -> compare (b mod 97) (a mod 97))
        (List.filter (fun i -> i mod 97 < 50) all) )
  ; " |> select(id, x) |> rename(z = x)", all
  ]
;;

let paging session source =
  List.iter
    (fun (stages, expected) ->
       let text = source ^ stages in
       let result = Session.result session (Session.table session text) in
       check (text ^ ": rows") (Session.total result = List.length expected);
       check (text ^ ": in order") (pages result ~size:701 0 = expected);
       List.iter
         (fun offset ->
            let wanted =
              List.filteri (fun i _ -> i >= offset && i < offset + 30) expected
            in
            check
              (Printf.sprintf "%s: page at %d" text offset)
              (ids result ~offset ~limit:30 = wanted))
         [ 9_000; 3; 19_990; 4_095; 0; 12_345 ];
       let last = List.length expected - 1 in
       check
         (text ^ ": last cell")
         (Session.cell result ~row:last "id"
          |> snd
          = Arrow_result.Int (Int64.of_int (List.nth expected last))))
    cases
;;

let summaries session =
  let result = Session.result session (Session.table session "t |> filter(x < 5)") in
  match Session.column_summary result "x" with
  | Numeric s ->
    check "summary of a windowed column" (s.histogram.high = 4. && s.distinct = 5)
  | Frequencies _ -> failwith "expected a numeric summary"
;;

let overflow session =
  match submit session "let bad = t |> mutate(y = id + 9223372036854775000)" with
  | (_ : Session.event list) -> failwith "an overflow in a lazy column was not reported"
  | exception Diagnostic.Error { code = Arithmetic_overflow; _ } -> ()
;;

let changes session =
  let before = Session.result session (Session.table session "t") in
  ignore (ids before ~offset:0 ~limit:10);
  check "an unchanged file does not reload" (Session.sync session = None);
  csv "ties.csv" ~extra:1_000_000 (rows / 2);
  (match Session.page before ~offset:15_000 ~limit:10 with
   | (_ : Page.t) -> failwith "a page was read across two versions of a file"
   | exception Diagnostic.Error { code = Input_changed; _ } -> ());
  (match Session.sync session with
   | Some { changed = [ path ]; lost = [] } ->
     check "the changed file is named" (Filename.basename path = "ties.csv")
   | Some _ | None -> failwith "the changed file was not reloaded");
  let after = Session.result session (Session.table session "t") in
  check "the new rows" (Session.total after = rows / 2);
  check "the new values" (ids after ~offset:0 ~limit:2 = [ 1_000_000; 1_000_001 ]);
  let derived = Session.result session (Session.table session "small") in
  check "dependents follow" (ids derived ~offset:0 ~limit:1 = [ 1_000_000 ]);
  Out_channel.with_open_bin "ties.csv" (fun oc -> output_string oc "id,k\n1,2\n");
  match Session.sync session with
  | Some { changed = [ _ ]; lost = [ { code = Unknown_column; _ } ] } -> ()
  | Some { lost; _ } ->
    failwith (String.concat "; " (List.map (fun (d : Diagnostic.t) -> d.message) lost))
  | None -> failwith "the second change was not noticed"
;;

let run target =
  csv "ties.csv" rows;
  let project =
    { (Project.load ".") with target = { value = Some target; origin = Session "test" } }
  in
  let session = Session.create ~project ~directory:"." in
  Fun.protect
    ~finally:(fun () -> Session.close session)
    (fun () ->
       ignore (submit session "let t = read_csv(\"ties.csv\")");
       ignore (submit session "write_parquet(t, \"ties.parquet\")");
       ignore (submit session "let p = read_parquet(\"ties.parquet\")");
       paging session "t";
       paging session "p";
       summaries session;
       overflow session;
       ignore (submit session "let small = t |> filter(x < 50)");
       changes session);
  let large = 60_000 in
  csv "ties.csv" large;
  let tight = { project with cache_mb = { value = 1; origin = Session "test" } } in
  let session = Session.create ~project:tight ~directory:"." in
  Fun.protect
    ~finally:(fun () -> Session.close session)
    (fun () ->
       ignore (submit session "let t = read_csv(\"ties.csv\")");
       ignore (submit session "write_parquet(t, \"ties.parquet\")");
       ignore (submit session "let p = read_parquet(\"ties.parquet\")");
       ignore (submit session "let first = p |> select(id, x) |> distinct()");
       ignore
         (submit
            session
            "let second = t |> mutate(y = x * 2, z = id * 3) |> select(id, x, y, z) |> \
             distinct()");
       ignore (submit session "let third = p |> select(id) |> distinct()");
       List.iter
         (fun name ->
            let text = name ^ " |> arrange(id)" in
            let result = Session.result session (Session.table session text) in
            check
              (name ^ " after eviction")
              (pages result ~size:30_000 0 = List.init large Fun.id))
         [ "first"; "second"; "third"; "first" ];
       let columns = Session.result session (Session.table session "p |> select(k, x)") in
       check "columns reloaded" (Session.total columns = large));
  Printf.printf "windows on %s agree\n" (Target.name target)
;;

let () =
  match List.iter run Target.all with
  | () -> ()
  | exception Diagnostic.Error d ->
    prerr_endline (Diagnostic.name d.code ^ ": " ^ d.message);
    exit 1
;;
