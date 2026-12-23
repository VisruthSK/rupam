let absent path =
  if Sys.file_exists path
  then None
  else (
    match Sys.readdir (Filename.dirname path) with
    | names -> Some (Array.to_list names)
    | exception Sys_error _ -> Some [])
;;

let inputs : Scope.inputs =
  { columns = Data_file.columns
  ; digest = Data_file.digest
  ; contract = Data_dict.import
  ; absent
  ; levels = Scope.undiscovered
  }
;;
