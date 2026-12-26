open Rupam
open Rupam_native

let helpers =
  {|apply(f, v) := f(v)
h0(x) := if (x > 0) (x - mean(x)) else 0.0
h1(x) := h0(x) - mean(h0(x))
h2(x) := coalesce(h1(x), 0.0)
h3(x) := apply(h2, x) + 1.0
|}
;;

let composed name =
  name
  ^ {| := read_csv("small.csv") |> summarize(z := sum(h3(coalesce(y, 0.0)), missing = skip), by = g) |> select(z)|}
;;

let evaluate session source name =
  ignore (Session.submit session (Frontend.read source));
  ignore (Session.total (Session.result session (Session.table session name)))
;;

let timed f =
  let started = Unix.gettimeofday () in
  f ();
  Unix.gettimeofday () -. started
;;

let tables = 300

let check_reset session =
  ignore (Session.submit session (Frontend.read "session := 42\nsession"));
  Session.Dev.reset session;
  let events = Session.submit session (Frontend.read "fresh := 7\nfresh") in
  match
    List.filter_map
      (function
        | Session.Value (text, _) -> Some text
        | _ -> None)
      events
  with
  | [ "7" ] ->
    let code = Session.code session None "fresh" in
    if not (String.starts_with ~prefix:"fresh" code)
    then failwith ("Stale binding after reset: " ^ code)
  | _ -> failwith "A reused worker should evaluate after a reset"
;;

let check_worker language =
  let worker = Worker.start (Runtime.resolve Project.standalone language) language in
  Fun.protect
    ~finally:(fun () -> Worker.stop worker)
    (fun () ->
       let fail =
         match language with
         | Python -> "raise ValueError('failed setup')"
         | R -> "stop('failed setup')"
       in
       List.iter
         (fun next ->
            Worker.send worker fail;
            match next worker with
            | () -> failwith "A failed setup must surface before the next request"
            | exception Diagnostic.Error { code = Host_failure; _ } -> ())
         [ Worker.clear; (fun w -> Worker.send w "print(0)") ];
       Worker.clear worker;
       Worker.send worker "x = 42";
       let output, _ = Worker.evaluate worker "print(x)" in
       if not (String.ends_with ~suffix:"42" (String.trim output))
       then failwith ("Worker replies out of sync: " ^ output))
;;

let grows (target : Target.t) =
  check_worker target.language;
  let session = Session.create ~project:Project.standalone ~directory:"." in
  Fun.protect
    ~finally:(fun () -> Session.close session)
    (fun () ->
       Session.set_target session target ~origin:"long session";
       check_reset session;
       evaluate session (helpers ^ composed "first") "first";
       let early = timed (fun () -> evaluate session (composed "early") "early") in
       for i = 1 to tables do
         let name = Printf.sprintf "t%d" i in
         evaluate
           session
           (Printf.sprintf {|%s := read_csv("small.csv") |> mutate(k := %d)|} name i)
           name
       done;
       let late = timed (fun () -> evaluate session (composed "late") "late") in
       Printf.eprintf "%s early %.2fs late %.2fs\n%!" (Target.name target) early late;
       Printf.printf
         "long session on %s: %d tables later, the same program took %s the time\n"
         (Target.name target)
         tables
         (if late <= (3. *. early) +. 1.
          then "at most three times"
          else "over three times");
       late > (3. *. early) +. 1.)
;;

let () =
  let slow = List.filter grows (Rupam_fixture.Part.of_arguments Target.sessions) in
  if slow <> [] then exit 1
;;
