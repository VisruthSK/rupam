open Rupam
open Rupam_native
open Cmdliner

let source path = In_channel.with_open_text path In_channel.input_all

let token_lines ?file text =
  let source = Lexer.create ?file text in
  let rec loop acc =
    match Lexer.next source with
    | Parser.EOF, _, _ -> List.rev acc
    | _, start, finish ->
      let span = Syntax.sexp_of_span (start, finish) in
      loop
        (Printf.sprintf
           "%s  %s"
           (Sexplib0.Sexp.to_string span)
           (Lexer.text source (start, finish))
         :: acc)
  in
  loop []
;;

let tokens path = List.iter print_endline (token_lines ~file:path (source path))
let sexp = Sexplib0.Sexp.to_string_hum
let syntax_lines items = List.map (fun item -> sexp (Syntax.sexp_of_item item)) items

let syntax path =
  List.iter print_endline (syntax_lines (Frontend.read ~file:path (source path)))
;;

let elaborate_source ?file directory source =
  let project = Project.load directory in
  snd
    (Elaborate.program
       (Elaborate.environment
          ~inputs:Native.inputs
          ~directory
          ~strict:project.strict.value
          ())
       (Frontend.read ?file source))
;;

let elaborate path = elaborate_source ~file:path (Filename.dirname path) (source path)
let ir_lines items = List.map (fun item -> sexp (Program.sexp_of_item item)) items

let transform_ir binding path =
  let items = elaborate path in
  let items =
    match binding with
    | None -> items
    | Some name ->
      (match
         List.find_opt
           (function
             | Program.Define (id, _) -> id.name = name
             | _ -> false)
           (List.rev items)
       with
       | Some item -> [ item ]
       | None -> Diagnostic.fail Unknown_name ("No emitted binding named " ^ name))
  in
  List.iter print_endline (ir_lines items)
;;

let typed_lines items =
  List.map
    (function
      | Program.Define (id, e) -> Printf.sprintf "%s : %s" id.name (Ground.display e.typ)
      | Show e -> Printf.sprintf "show : %s" (Ground.display e.typ)
      | Write (e, file) -> Printf.sprintf "write %s : %s" file (Ground.display e.typ)
      | Variant (name, tags) ->
        Printf.sprintf "type %s = %s" name (String.concat " | " (List.map fst tags)))
    items
;;

let typed path = List.iter print_endline (typed_lines (elaborate path))

let generated dialect items =
  let module B = (val Backend.of_target dialect) in
  let text, locations = B.script Here items in
  let locations =
    List.map
      (fun (l : Document.location) ->
         Printf.sprintf
           "%d:%d <- %s"
           l.line
           l.column
           (Sexplib0.Sexp.to_string (Syntax.sexp_of_span l.source)))
      locations
  in
  String.concat "\n" (text :: "# source map" :: locations)
;;

let code dialect checked path =
  let items = elaborate path in
  if checked
  then
    let module B = (val Backend.of_target dialect) in
    print_endline (B.statements (Host.checking (B.names Here)) items)
  else print_endline (generated dialect items)
;;

let mcp () =
  let open Dev_mcp in
  let directory = Sys.getcwd () in
  let get = List.assoc in
  let file = "<mcp>" in
  let submitted = get "source" in
  let items args = elaborate_source ~file directory (submitted args) in
  let lines xs = `String (String.concat "\n" xs) in
  let source_tool name description call =
    { name; description; parameters = [ Text "source" ]; call }
  in
  let docs = Filename.concat directory "docs/spec" in
  let topics =
    Sys.readdir docs
    |> Array.to_list
    |> List.filter_map (fun file ->
      if Filename.check_suffix file ".md"
      then Some (Filename.chop_suffix file ".md")
      else None)
    |> List.sort String.compare
  in
  run
    [ source_tool "check" "Check a Rupam program." (fun args ->
        `List (List.filter_map Protocol.item (items args)))
    ; source_tool "tokens" "Inspect the lexer tokens and spans." (fun args ->
        lines (token_lines ~file (submitted args)))
    ; source_tool "syntax" "Inspect the parsed Rupam syntax tree." (fun args ->
        lines (syntax_lines (Frontend.read ~file (submitted args))))
    ; source_tool "typed" "Inspect inferred types and schemas." (fun args ->
        lines (typed_lines (items args)))
    ; source_tool
        "transform_ir"
        "Inspect the checked intermediate representation."
        (fun args -> lines (ir_lines (items args)))
    ; { name = "code"
      ; description = "Generate native source and source map."
      ; parameters = [ Text "source"; Choice ("target", List.map fst Target.targets) ]
      ; call =
          (fun args ->
            `String
              (generated (List.assoc (get "target" args) Target.targets) (items args)))
      }
    ; source_tool
        "evaluate_reference"
        "Evaluate using the Rupam reference evaluator."
        (fun args ->
           let checked = items args in
           let env, shown = Reference.run ~root:(Sys.getcwd ()) [] checked in
           let value (e : Program.expr) v =
             `Assoc
               [ "type", `String (Ground.display e.typ)
               ; "value", `String (Reference.display e.typ v)
               ]
           in
           let bindings =
             List.filter_map
               (function
                 | Program.Define (id, e) ->
                   Option.map (fun v -> id.name, value e v) (List.assoc_opt id.stamp env)
                 | _ -> None)
               checked
           in
           `Assoc
             [ "bindings", `Assoc bindings
             ; "shown", `List (List.map (fun (e, v) -> value e v) shown)
             ])
    ; { name = "conformance"
      ; description = "Run a recorded reference conformance fixture."
      ; parameters = [ Text "id" ]
      ; call =
          (fun args ->
            let id = get "id" args in
            let module F = Rupam_fixture.Fixture in
            let fixture =
              match
                List.find_opt
                  (fun (f : F.t) -> f.id = id)
                  (F.all (Filename.concat directory "test/conformance"))
              with
              | Some f -> f
              | None -> Diagnostic.fail Unknown_name ("No conformance fixture named " ^ id)
            in
            let status, problems =
              match F.check fixture with
              | Passed -> "passed", []
              | Failed errors -> "failed", errors
              | Unspecified -> "unspecified", []
            in
            `Assoc
              [ "id", `String id
              ; "status", `String status
              ; "problems", `List (List.map (fun s -> `String s) problems)
              ])
      }
    ; { name = "describe"
      ; description = "Read one section of the Rupam specification."
      ; parameters = [ Choice ("topic", topics) ]
      ; call =
          (fun args ->
            `String
              (In_channel.with_open_text
                 (Filename.concat docs (get "topic" args ^ ".md"))
                 In_channel.input_all))
      }
    ]
    stdin
    stdout
;;

let eval source =
  let project = { Project.standalone with root = (Project.load ".").root } in
  let root = Project.base project "." in
  let reference = Rupam_fixture.Fixture.evaluate ~root source in
  let show (o : Rupam_fixture.Fixture.outcome) =
    match o.value, o.diagnostic with
    | Some v, _ -> v
    | None, Some d ->
      "diagnostic " ^ d ^ Option.fold ~none:"" ~some:(fun m -> ": " ^ m) o.message
    | None, None -> "nothing"
  in
  Printf.printf "reference\n%s\n" (show reference);
  List.iter
    (fun target ->
       let actual =
         if Target.runs_sessions target
         then (
           let session = Session.create ~project ~directory:root in
           Fun.protect
             ~finally:(fun () -> Session.close session)
             (fun () ->
                Session.set_target session target ~origin:"eval";
                Rupam_fixture.Fixture.on_session session source))
         else Rupam_fixture.Fixture.on_script ~root target source
       in
       if
         actual.value <> reference.value
         || actual.diagnostic <> reference.diagnostic
         || (actual.diagnostic <> None && actual.message <> reference.message)
       then Printf.printf "%s disagrees\n%s\n" (Target.name target) (show actual))
    Target.all
;;

let activate id =
  Sys.chdir "test";
  let path = Printf.sprintf "conformance/%s.toml" id in
  match
    List.find_opt
      (fun (f : Rupam_fixture.Fixture.t) -> f.id = id)
      (Rupam_fixture.Fixture.all "conformance")
  with
  | None -> failwith ("No fixture " ^ id)
  | Some f ->
    let failures =
      (match Rupam_fixture.Fixture.check f with
       | Failed p -> [ "reference: " ^ String.concat "; " p ]
       | Passed | Unspecified -> [])
      @ List.concat_map
          (fun target ->
             match Rupam_fixture.Fixture.on_target target f with
             | Failed p -> [ Target.name target ^ ": " ^ String.concat "; " p ]
             | Passed | Unspecified -> [])
          Target.all
    in
    if failures <> []
    then (
      List.iter prerr_endline failures;
      exit 1);
    let text = In_channel.with_open_text path In_channel.input_all in
    let active =
      Astring.String.cuts ~sep:{|status = "pending"|} text
      |> String.concat {|status = "active"|}
    in
    Out_channel.with_open_text path (fun oc -> output_string oc active);
    Printf.printf "%s passes everywhere and is active\n" id
;;

let replace_all ~sub ~by text =
  let n = String.length sub in
  let buffer = Buffer.create (String.length text) in
  let rec go i =
    if i > String.length text - n
    then Buffer.add_string buffer (String.sub text i (String.length text - i))
    else if String.sub text i n = sub
    then (
      Buffer.add_string buffer by;
      go (i + n))
    else (
      Buffer.add_char buffer text.[i];
      go (i + 1))
  in
  go 0;
  Buffer.contents buffer
;;

let property_prefix = "property-"

let adopt ~id failure =
  let data = Filename.concat failure "conformance/data" in
  let source =
    In_channel.with_open_text (Filename.concat failure "case.rp") In_channel.input_all
  in
  let names = if Sys.file_exists data then Array.to_list (Sys.readdir data) else [] in
  List.fold_left
    (fun source name ->
       let file =
         if String.starts_with ~prefix:property_prefix name
         then
           String.sub
             name
             (String.length property_prefix)
             (String.length name - String.length property_prefix)
         else name
       in
       let renamed = id ^ "-" ^ file in
       let contents =
         In_channel.with_open_bin (Filename.concat data name) In_channel.input_all
       in
       Out_channel.with_open_bin
         (Filename.concat "test/conformance/data" renamed)
         (fun oc -> output_string oc contents);
       replace_all
         ~sub:("conformance/data/" ^ name)
         ~by:("conformance/data/" ^ renamed)
         source)
    source
    names
;;

let fixture id path =
  let source =
    if Sys.is_directory path
    then adopt ~id path
    else In_channel.with_open_text path In_channel.input_all
  in
  Sys.chdir "test";
  let outcome = Rupam_fixture.Fixture.capture ~directory:"conformance" ~id source in
  let show name = Option.iter (Printf.printf "%s  %s\n" name) in
  Printf.printf "test/conformance/%s.toml\n" id;
  show "type" outcome.typ;
  show "value" outcome.value;
  show "diagnostic" outcome.diagnostic
;;

let guarded f path =
  match f path with
  | () -> Cmd.Exit.ok
  | exception exn ->
    prerr_endline (Diagnostic.render (Diagnostic.of_exn exn));
    Cmd.Exit.some_error
;;

let file = Arg.(required & pos 0 (some file) None & info [] ~docv:"FILE")

let show path keys =
  let order =
    match keys with
    | [] -> ""
    | keys ->
      " ORDER BY "
      ^ String.concat ", " (List.map (fun k -> Printf.sprintf "%S NULLS LAST" k) keys)
  in
  let names, rows =
    Data_file.query ("SELECT * FROM read_parquet(" ^ Data_file.literal path ^ ")" ^ order)
  in
  let typed (c : Input.column) =
    c.name
    ^ ": "
    ^
    match c.typ with
    | Supported t ->
      let t = Types.single t in
      Types.display (if c.missing = Never then t else Types.optional t)
    | Beyond_int_range -> "BIGINT"
    | Beyond_whole_seconds -> "TIME"
    | Empty -> "no values"
    | Unsupported raw -> raw
  in
  print_endline (String.concat ", " (List.map typed (Data_file.columns path)));
  ignore names;
  Array.iter
    (fun row ->
       print_endline
         (String.concat
            " | "
            (Array.to_list (Array.map (Option.value ~default:"None") row))))
    rows
;;

let frame () =
  In_channel.input_lines stdin
  |> List.iter (fun line ->
    Printf.printf "Content-Length: %d\r\n\r\n%s" (String.length line) line)
;;

let unframe () =
  let rec go () =
    match In_channel.input_line stdin with
    | None -> ()
    | Some header when String.trim header = "" -> go ()
    | Some header ->
      let size =
        int_of_string (String.trim (List.nth (String.split_on_char ':' header) 1))
      in
      ignore (In_channel.input_line stdin);
      let body = really_input_string stdin size in
      print_endline
        (Yojson.Safe.to_string (Yojson.Safe.sort (Yojson.Safe.from_string body)));
      go ()
  in
  go ()
;;

let stage name doc f = Cmd.v (Cmd.info name ~doc) Term.(const (guarded f) $ file)

let binding =
  Arg.(
    value
    & opt (some string) None
    & info
        [ "binding" ]
        ~docv:"NAME"
        ~doc:"Dump the latest emitted definition of this binding.")
;;

let print_json json = print_endline (Yojson.Safe.pretty_to_string json)

let programs directory =
  let write name contents =
    Out_channel.with_open_bin (Filename.concat directory name) (fun oc ->
      output_string oc contents)
  in
  List.iter
    (fun (name, shape) ->
       write (name ^ ".csv") (Scaled.csv shape);
       write (name ^ ".rp") (Scaled.source ~file:(name ^ ".csv") shape))
    [ "scaled", Scaled.base
    ; "wide", { Scaled.base with width = 1024 }
    ; "long", { Scaled.base with bindings = 256; depth = 256 }
    ]
;;

let target_option =
  Arg.(
    value
    & opt (enum Target.targets) Target.r_tidypolars
    & info [ "t"; "target" ] ~docv:"TARGET")
;;

let dialect =
  Arg.(
    value
    & opt (enum Target.targets) Target.r_dplyr
    & info [ "t"; "target" ] ~docv:"TARGET")
;;

let () =
  let argv = Array.map (fun arg -> if arg = "-h" then "--help" else arg) Sys.argv in
  exit
    (Cmd.eval'
       ~argv
       (Cmd.group
          (Cmd.info "rupam-dev" ~doc:"Internal tools for developing Rupam.")
          [ Cmd.v
              (Cmd.info
                 "show"
                 ~doc:"Print a Parquet file's schema and rows, sorted by KEYs.")
              Term.(
                const (fun path keys -> guarded (fun () -> show path keys) ())
                $ file
                $ Arg.(value & pos_right 0 string [] & info [] ~docv:"KEY"))
          ; Cmd.v
              (Cmd.info "frame" ~doc:"Frame JSON lines from stdin as LSP messages.")
              Term.(const (guarded frame) $ const ())
          ; Cmd.v
              (Cmd.info
                 "unframe"
                 ~doc:"Print LSP messages from stdin as sorted JSON lines.")
              Term.(const (guarded unframe) $ const ())
          ; stage "tokens" "Tokens with spans." tokens
          ; stage "syntax" "Syntax tree with spans." syntax
          ; stage "typed" "Inferred types or table schemas." typed
          ; Cmd.v
              (Cmd.info "transform-ir" ~doc:"The checked TransformIR with source spans.")
              Term.(const (fun name -> guarded (transform_ir name)) $ binding $ file)
          ; Cmd.v
              (Cmd.info "code" ~doc:"Generated code and source map.")
              Term.(
                const (fun d c -> guarded (code d c))
                $ dialect
                $ Arg.(
                    value
                    & flag
                    & info
                        [ "checked" ]
                        ~doc:"Print the session's lowering, with its checks, instead.")
                $ file)
          ; Cmd.v
              (Cmd.info "mcp" ~doc:"Serve read-only compiler tools over stdio.")
              Term.(const (guarded mcp) $ const ())
          ; Cmd.v
              (Cmd.info
                 "eval"
                 ~doc:
                   "Run SOURCE on the reference evaluator and every target; print \
                    disagreements.")
              Term.(
                const (fun s -> guarded eval s)
                $ Arg.(required & pos 0 (some string) None & info [] ~docv:"SOURCE"))
          ; Cmd.v
              (Cmd.info
                 "programs"
                 ~doc:"Write the generated benchmark programs and their inputs to DIR.")
              Term.(
                const (fun d -> guarded programs d)
                $ Arg.(required & pos 0 (some dir) None & info [] ~docv:"DIR"))
          ; Cmd.v
              (Cmd.info
                 "measure"
                 ~doc:
                   "Time and count allocations of each compiler and result stage, as \
                    JSON.")
              Term.(
                const (fun quota arrow ->
                  guarded (fun () -> print_json (Measure.run ~quota ~arrow)) ())
                $ Arg.(
                    value
                    & opt float 1.0
                    & info [ "quota" ] ~docv:"SECONDS" ~doc:"Time spent on each stage.")
                $ Arg.(
                    value
                    & opt (some file) None
                    & info
                        [ "arrow" ]
                        ~docv:"FILE"
                        ~doc:
                          "An Arrow IPC file, beside a Parquet file of the same name, \
                           for the result stages."))
          ; Cmd.v
              (Cmd.info
                 "stage"
                 ~doc:"Run one compiler or result stage repeatedly, for foil.")
              Term.(
                const (fun stage arrow ->
                  guarded (fun () -> Measure.repeat stage ~arrow) ())
                $ Arg.(
                    required
                    & pos 0 (some (enum Measure.stages)) None
                    & info [] ~docv:"STAGE")
                $ Arg.(
                    value
                    & opt (some file) None
                    & info
                        [ "arrow" ]
                        ~docv:"FILE"
                        ~doc:
                          "An Arrow IPC file, beside a Parquet file of the same name, \
                           for the results stage."))
          ; Cmd.v
              (Cmd.info
                 "work"
                 ~doc:"Count the work each step of a session does, as JSON.")
              Term.(
                const (fun target data scaled ->
                  guarded (fun () -> print_json (Scenario.work ~target ~data ~scaled)) ())
                $ target_option
                $ Arg.(required & pos 0 (some file) None & info [] ~docv:"TAXI.rp")
                $ Arg.(required & pos 1 (some file) None & info [] ~docv:"SCALED.rp"))
          ; Cmd.v
              (Cmd.info "scenario" ~doc:"Run one benchmark scenario on FILE.")
              Term.(
                const (fun scenario target path ->
                  guarded (fun () -> Scenario.run scenario ~target path) ())
                $ Arg.(
                    required
                    & pos 0 (some (enum Scenario.all)) None
                    & info [] ~docv:"SCENARIO")
                $ target_option
                $ Arg.(required & pos 1 (some file) None & info [] ~docv:"FILE"))
          ; Cmd.v
              (Cmd.info
                 "activate"
                 ~doc:"Mark fixture ID active once it passes on every target.")
              Term.(
                const (fun id -> guarded activate id)
                $ Arg.(required & pos 0 (some string) None & info [] ~docv:"ID"))
          ; Cmd.v
              (Cmd.info
                 "fixture"
                 ~doc:
                   "Record a source file, or a failure directory written by the property \
                    suite, as a pending conformance fixture with its observed outcome.")
              Term.(
                const (fun id -> guarded (fixture id))
                $ Arg.(required & pos 0 (some string) None & info [] ~docv:"ID")
                $ Arg.(required & pos 1 (some file) None & info [] ~docv:"FILE"))
          ]))
;;
