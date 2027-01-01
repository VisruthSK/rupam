open Rupam
open Rupam_native
open Rupam_console
open Cmdliner

let with_source path action =
  match
    Repl.diagnostic (fun () ->
      action (In_channel.with_open_text path In_channel.input_all))
  with
  | Ok () -> Cmd.Exit.ok
  | Error () -> Cmd.Exit.some_error
;;

let with_program path action =
  with_source path (fun source -> action (Frontend.read ~file:path source))
;;

let unmarked directory =
  let root = Location.lexical directory in
  prerr_endline
    (Printf.sprintf
       "note: no rupam.toml and no project marker such as .here or .git above %s, so \
        paths resolve against it. A generated script resolves them against the folder it \
        runs from; add a .here file to %s to fix the root."
       root
       root)
;;

let settings directory target strict =
  let project = Project.load directory in
  Option.iter unmarked (Project.unmarked project directory);
  { project with
    target =
      (match target with
       | None -> project.target
       | Some _ -> { value = target; origin = Session "--target" })
  ; strict =
      (if strict
       then project.strict
       else { value = false; origin = Session "--no-strict" })
  }
;;

let guarded action =
  match action () with
  | code -> code
  | exception exn ->
    Repl.report_diagnostic (Diagnostic.of_exn exn);
    Cmd.Exit.some_error
;;

let targeted directory target strict action =
  guarded (fun () ->
    let project = settings directory target strict in
    ignore (Project.require_target project);
    action project)
;;

let scope (project : Project.t) path =
  Elaborate.environment
    ~inputs:{ Native.inputs with levels = Lock.levels ~project ~source:path }
    ~directory:(Project.base project (Filename.dirname path))
    ~strict:project.strict.value
    ()
;;

let warn items =
  List.iter
    (fun location -> prerr_endline ("warning: " ^ Program.on_this_computer location))
    (List.sort_uniq String.compare (Program.full_locations items))
;;

let elaborate project path ds =
  let items = snd (Elaborate.program (scope project path) ds) in
  warn items;
  items
;;

let generate ~printing (project : Project.t) root items =
  let module B = (val Backend.of_target (Project.require_target project)) in
  B.script ~printing root items
;;

let resolved project path : Location.root =
  Resolved (Project.base project (Filename.dirname path))
;;

let run target strict path =
  targeted (Filename.dirname path) target strict
  @@ fun project ->
  with_program path (fun ds ->
    let items = elaborate project path ds in
    ignore (Lock.require ~project ~source:path items);
    let language = (Project.require_target project).language in
    Runtime.run
      (Runtime.resolve project language)
      language
      (fst
         (generate
            ~printing:(Rupam { digits = project.display_digits.value })
            project
            (resolved project path)
            items)))
;;

let lock target strict path =
  targeted (Filename.dirname path) target strict
  @@ fun project ->
  with_program path (fun ds ->
    let target = Project.require_target project in
    let runs = Target.runs_sessions target in
    let session =
      (* A dialect that only compiles finds a pivot's columns through the one that runs. *)
      Session.create
        ~directory:(Filename.dirname path)
        ~project:
          (if runs
           then project
           else
             { project with
               target =
                 { project.target with value = Some (Target.default target.language) }
             })
    in
    let items =
      Fun.protect
        ~finally:(fun () -> Session.close session)
        (fun () ->
           let items =
             snd (Elaborate.program (Session.discovering session (scope project path)) ds)
           in
           warn items;
           if runs then Session.verify session items;
           items)
    in
    if not runs
    then
      Runtime.run
        (Runtime.resolve project target.language)
        target.language
        (fst
           (generate
              ~printing:Native
              project
              (resolved project path)
              (List.filter
                 (function
                   | Program.Define _ -> true
                   | Show _ | Write _ | Variant _ -> false)
                 items)));
    let entry = Lock.establish ~project ~source:path items in
    Lock.print_schemas entry;
    Printf.printf
      "Locked %s for %s: %s\n"
      entry.source
      (Target.name entry.target)
      (Display.count (List.length entry.inputs) "input"))
;;

type emit =
  | Script
  | Transform_ir

let transform_ir strict path =
  guarded (fun () ->
    let project = settings (Filename.dirname path) None strict in
    with_program path (fun ds ->
      List.iter
        (fun item ->
           print_endline (Sexplib0.Sexp.to_string_hum (Program.sexp_of_item item)))
        (elaborate project path ds)))
;;

let compile target strict path output = function
  | Transform_ir -> transform_ir strict path
  | Script ->
    targeted (Filename.dirname path) target strict
    @@ fun project ->
    with_program path (fun ds ->
      let items = elaborate project path ds in
      let entry = Lock.require ~project ~source:path items in
      let code, locations =
        generate ~printing:Native project (Project.exported project) items
      in
      match output with
      | None -> print_string code
      | Some output ->
        Artifact.write
          ~entry
          ~program_sha256:(Data_file.digest path)
          ~locations
          ~output
          ~code
          items)
;;

let check strict path =
  guarded (fun () ->
    let project = settings (Filename.dirname path) None strict in
    with_program path (fun ds -> ignore (elaborate project path ds)))
;;

let fmt path =
  with_source path (fun source ->
    let items, comments = Frontend.read_surface ~file:path source in
    set_binary_mode_out stdout true;
    print_string (Format.file ~source ~comments items))
;;

let program = Arg.(required & pos 0 (some file) None & info [] ~docv:"FILE.rp")

let target =
  Arg.(
    value
    & opt (some (enum Target.targets)) None
    & info
        [ "t"; "target" ]
        ~docv:"TARGET"
        ~doc:
          "Target language and dialect: $(b,r-tidypolars), $(b,r-dplyr) or \
           $(b,python-polars). Overrides [target] in rupam.toml.")
;;

let strict =
  Term.(
    const not
    $ Arg.(
        value
        & flag
        & info
            [ "no-strict" ]
            ~doc:"Allow target-specific code, overriding [check] strict in rupam.toml."))
;;

let command name doc term = Cmd.v (Cmd.info name ~doc) term

let choose (project : Project.t) =
  match project.target.value with
  | Some _ -> project
  | None when not (Lazy.force Line.interactive) ->
    ignore (Project.require_target project);
    project
  | None ->
    let label (target : Target.t) =
      match target.dialect with
      | Tidypolars -> "R (tidypolars)"
      | Dplyr -> "R (dplyr)"
      | Polars -> "Python (Polars)"
    in
    let chosen =
      match
        Console.pick ~title:"Select an execution target" (List.map label Target.sessions)
      with
      | Some i -> List.nth Target.sessions i
      | None -> Diagnostic.fail Missing_target "No target chosen"
    in
    { project with target = { value = Some chosen; origin = Session "selection" } }
;;

let ready (project : Project.t) =
  let target = Session.session_target (Project.require_target project) in
  if not (Runtime.available (Runtime.resolve project target.language) target.language)
  then
    Diagnostic.fail
      Host_failure
      (Printf.sprintf
         "%s is not available here. Install it or choose another target with --target"
         (Target.language_name target.language))
;;

let repl target strict path =
  let directory = Option.fold ~none:(Sys.getcwd ()) ~some:Filename.dirname path in
  guarded (fun () ->
    let project = choose (settings directory target strict) in
    ready project;
    if Lazy.force Line.interactive
    then Console.start ~project ?path ()
    else Repl.start ~project ?path ();
    Cmd.Exit.ok)
;;

let session target strict path =
  let directory = Option.fold ~none:(Sys.getcwd ()) ~some:Filename.dirname path in
  guarded (fun () ->
    let project = settings directory target strict in
    let session = Session.create_exact ~project ~directory in
    Option.iter (Session.load session) path;
    Server.run session stdin stdout;
    Cmd.Exit.ok)
;;

let commands =
  [ command
      "session"
      "Serve the analysis session as JSON-RPC 2.0, one message per line."
      Term.(
        const session
        $ target
        $ strict
        $ Arg.(value & pos 0 (some file) None & info [] ~docv:"FILE.rp"))
  ; command
      "run"
      "Compile a program for the target dialect and run the generated script."
      Term.(const run $ target $ strict $ program)
  ; command
      "repl"
      "Start the REPL, optionally loading a program."
      Term.(
        const repl
        $ target
        $ strict
        $ Arg.(value & pos 0 (some file) None & info [] ~docv:"FILE.rp"))
  ; command
      "lock"
      "Validate a program's inputs and record them, with any inferred schemas, in        \
       rupam.lock."
      Term.(const lock $ target $ strict $ program)
  ; command
      "check"
      "Parse and type-check a program without running it."
      Term.(const check $ strict $ program)
  ; command "fmt" "Print a program in canonical form." Term.(const fmt $ program)
  ; command
      "compile"
      "Compile a program to a standalone script for the target dialect."
      Term.(
        const compile
        $ target
        $ strict
        $ program
        $ Arg.(
            value
            & opt (some string) None
            & info
                [ "o"; "output" ]
                ~docv:"OUT"
                ~doc:"Write the script with a manifest and source map.")
        $ Arg.(
            value
            & opt (enum [ "script", Script; "transform-ir", Transform_ir ]) Script
            & info
                [ "emit" ]
                ~docv:"FORM"
                ~doc:"$(b,script) (default) or $(b,transform-ir), the checked IR."))
  ; command
      "schema"
      "Describe the tables in a data-dict contract."
      Term.(
        const (fun path ->
          Contract.describe (Data_dict.import path);
          Cmd.Exit.ok)
        $ Arg.(required & pos 0 (some file) None & info [] ~docv:"data-dict.yaml"))
  ; command
      "explain"
      "Explain a diagnostic code."
      Term.(
        const (fun code ->
          print_endline (Diagnostic.name code ^ "\n\n" ^ Diagnostic.explanation code);
          Cmd.Exit.ok)
        $ Arg.(
            required
            & pos
                0
                (some (enum (List.map (fun c -> Diagnostic.name c, c) Diagnostic.all)))
                None
            & info [] ~docv:"CODE"))
  ; command
      "lsp"
      "Serve the language server over stdio."
      Term.(
        const (fun () ->
          Lsp.run ();
          Cmd.Exit.ok)
        $ const ())
  ]
;;

let () =
  let default = Term.(const repl $ target $ strict $ const None) in
  let info =
    Cmd.info
      "rupam"
      ~version:Version.version
      ~doc:"A typed language for interactive data analysis."
  in
  let argv = Array.map (fun arg -> if arg = "-h" then "--help" else arg) Sys.argv in
  exit (Cmd.eval' ~argv (Cmd.group ~default info commands))
;;
