let compiled target file =
  match Toml.Parser.from_filename file with
  | `Error (message, _) -> failwith (file ^ ": " ^ message)
  | `Ok document ->
    let get lens = Toml.Lenses.get document lens in
    let text section name =
      get Toml.Lenses.(key section |-- table |-- key name |-- string)
    in
    let listed =
      match get Toml.Lenses.(key "status" |-- string) with
      | Some "active" -> true
      | Some "dialect" ->
        get Toml.Lenses.(key "dialects" |-- array |-- strings)
        |> Option.fold ~none:false ~some:(List.mem target)
      | _ -> false
    in
    listed
    && Option.is_some (text "run" "source")
    && Option.is_some (text "expect" "value")
    && Option.is_none (text "expect" "diagnostic")
;;

let inputs = "  ../.here\n  (glob_files ../conformance/data/*.csv)"
let each suffix ids = String.concat " " (List.map (fun id -> id ^ suffix) ids)

let () =
  let target = Sys.argv.(1)
  and directory = Sys.argv.(2) in
  let ids =
    Sys.readdir directory
    |> Array.to_list
    |> List.filter (fun file -> Filename.check_suffix file ".toml")
    |> List.sort String.compare
    |> List.filter (fun file -> compiled target (Filename.concat directory file))
    |> List.map Filename.remove_extension
  in
  Printf.printf
    "(rule\n\
    \ (targets %s)\n\
    \ (deps\n\
     %s\n\
    \  (glob_files ../conformance/*.toml))\n\
    \ (action\n\
    \  (chdir ..\n\
    \   (run %%{exe:../conformance.exe} --emit scripts --target %s %s))))\n"
    (each ".R" ids)
    inputs
    target
    (String.concat " " ids);
  List.iter
    (fun id ->
       Printf.printf
         "\n\
          (rule\n\
         \ (targets %s.out %s.parquet)\n\
         \ (deps\n\
          %s\n\
         \  environment.txt\n\
         \  (sandbox always))\n\
         \ (action\n\
         \  (progn\n\
         \   (write-file %s.parquet \"\")\n\
         \   (with-stdout-to %s.out\n\
         \    (chdir ..\n\
         \     (run %%{bin:Rscript} --vanilla %%{dep:%s.R}))))))\n"
         id
         id
         inputs
         id
         id
         id)
    ids;
  Printf.printf "\n(alias\n (name generated)\n (deps %s))\n" (each ".out" ids);
  Printf.printf
    "\n\
     (rule\n\
    \ (alias integration)\n\
    \ (deps\n\
     %s\n\
    \  (glob_files ../conformance/*.toml)\n\
    \  %s\n\
    \  %s)\n\
    \ (action\n\
    \  (chdir ..\n\
    \   (run %%{exe:../conformance.exe} --recorded scripts --target %s))))\n"
    inputs
    (each ".out" ids)
    (each ".parquet" ids)
    target
;;
