module Json = Yojson.Basic
module J = Json.Util

let list key json =
  match J.member key json with
  | `Null -> []
  | value -> J.to_list value
;;

let data_dict args =
  let command = "data-dict" in
  match Unix.open_process_args_in command (Array.of_list (command :: args)) with
  | exception Unix.Unix_error (ENOENT, _, _) ->
    Diagnostic.fail
      Contract_failure
      "Reading a data-dict contract needs the data-dict command on PATH"
  | channel ->
    let text =
      try Ok (In_channel.input_all channel) with
      | exn -> Error exn
    in
    let status = Unix.close_process_in channel in
    (match text with
     | Ok text -> text, status
     | Error exn -> raise exn)
;;

let import path =
  match data_dict [ "export-spec"; path ] with
  | text, Unix.WEXITED 0 -> Contract.decode path (Json.from_string text)
  | _ -> Diagnostic.fail Contract_failure "data-dict export-spec failed"
;;

let validate path =
  List.iter
    (fun level ->
       let report, _ = data_dict [ level; "--json"; path ] in
       let json =
         try Json.from_string report with
         | Yojson.Json_error _ ->
           Diagnostic.fail Contract_failure ("data-dict " ^ level ^ " failed on " ^ path)
       in
       let problems =
         List.map
           (fun problem ->
              let text key = J.member key problem |> J.to_string_option in
              let where =
                match
                  ( text "table"
                  , List.filter_map J.to_string_option (list "columns" problem) )
                with
                | Some table, [] -> table ^ ": "
                | Some table, columns ->
                  String.concat ", " (List.map (fun c -> table ^ "." ^ c) columns) ^ ": "
                | None, _ -> ""
              in
              let rule =
                Option.value (text "expected") ~default:""
                |> String.trim
                |> fun r ->
                if String.ends_with ~suffix:"." r
                then String.sub r 0 (String.length r - 1)
                else r
              in
              let finding = Option.value (text "message") ~default:"" in
              where
              ^ String.concat "; " (List.filter (fun s -> s <> "") [ rule; finding ]))
           (list "problems" json)
       in
       let failed =
         list "steps" json
         |> List.filter (fun s -> J.member "outcome" s <> `String "pass")
         |> List.filter_map (fun s -> J.member "name" s |> J.to_string_option)
       in
       if J.member "status" json <> `String "ok" || failed <> []
       then
         Diagnostic.fail
           Contract_failure
           (Printf.sprintf
              "%s does not match its data: %s"
              (Filename.basename path)
              (String.concat "; " (problems @ failed))))
    [ "validate-meta"; "validate-data" ]
;;
