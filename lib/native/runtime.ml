type t =
  { command : string array
  ; prelude : string
  }

let has root file = Sys.file_exists (Filename.concat root file)

let resolve (project : Project.t) (language : Target.language) =
  match language, project.root with
  | Python, Some root when has root "uv.lock" || has root "pyproject.toml" ->
    { command = [| "uv"; "run"; "--project"; root; "python" |]; prelude = "" }
  | Python, _ -> { command = [| "python" |]; prelude = "" }
  | R, Some root when has root "renv.lock" ->
    { command = [| "Rscript" |]
    ; prelude = Printf.sprintf "renv::load(%s)\n" (Yojson.Basic.to_string (`String root))
    }
  | R, _ -> { command = [| "Rscript"; "--vanilla" |]; prelude = "" }
;;

let available runtime (language : Target.language) =
  let probe =
    match language with
    | R -> [| "-e"; "invisible(0)" |]
    | Python -> [| "-c"; "0" |]
  in
  let argv = Array.append runtime.command probe in
  let null = Unix.openfile (if Sys.win32 then "NUL" else "/dev/null") [ O_RDWR ] 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close null)
    (fun () ->
       match Unix.create_process argv.(0) argv null null null with
       | pid -> snd (Unix.waitpid [] pid) = Unix.WEXITED 0
       | exception Unix.Unix_error _ -> false)
;;

let suffix : Target.language -> string = function
  | Python -> ".py"
  | R -> ".R"
;;

let date_range_exit = 78

let with_script runtime language script f =
  let file, channel = Filename.open_temp_file "rupam-" (suffix language) in
  Fun.protect
    ~finally:(fun () -> Sys.remove file)
    (fun () ->
       Fun.protect
         ~finally:(fun () -> close_out_noerr channel)
         (fun () ->
            output_string channel runtime.prelude;
            (match language with
             | Python ->
               Printf.fprintf channel "rp_date_range_exit = %d\n" date_range_exit
             | R -> ());
            output_string channel script);
       let argv = Array.append runtime.command [| file |] in
       match f argv with
       | Unix.WEXITED 0 -> ()
       | Unix.WEXITED code when language = Python && code = date_range_exit ->
         Diagnostic.fail
           Dialect_capability
           "Python scalar dates require a year from 1 to 9999"
       | _ -> Diagnostic.fail Host_failure (argv.(0) ^ " exited with an error"))
;;

let run runtime language script =
  with_script runtime language script (fun argv ->
    let pid = Unix.create_process argv.(0) argv Unix.stdin Unix.stdout Unix.stderr in
    snd (Unix.waitpid [] pid))
;;

let output runtime language script =
  let printed = ref "" in
  with_script runtime language script (fun argv ->
    let read, write = Unix.pipe ~cloexec:true () in
    let pid = Unix.create_process argv.(0) argv Unix.stdin write Unix.stderr in
    Unix.close write;
    let channel = Unix.in_channel_of_descr read in
    printed := In_channel.input_all channel;
    close_in channel;
    snd (Unix.waitpid [] pid));
  !printed
;;
