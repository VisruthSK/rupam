open Rupam

let rec without_final_newlines s =
  if String.ends_with ~suffix:"\n" s
  then without_final_newlines (String.sub s 0 (String.length s - 1))
  else s
;;

let canonical path =
  let source = In_channel.with_open_text path In_channel.input_all in
  let items, comments = Frontend.read_surface ~file:path source in
  without_final_newlines (Format.file ~source ~comments items)
;;

let format ~check path =
  match canonical path with
  | exception exn ->
    prerr_endline (Diagnostic.render (Diagnostic.of_exn exn));
    false
  | formatted ->
    let current = In_channel.with_open_bin path In_channel.input_all in
    if formatted = without_final_newlines current
    then true
    else if check
    then (
      prerr_endline ("rupam fmt: " ^ path ^ " is not formatted");
      false)
    else (
      Out_channel.with_open_bin path (fun oc ->
        Out_channel.output_string oc (formatted ^ "\n"));
      true)
;;

let () =
  let check, paths =
    match List.tl (Array.to_list Sys.argv) with
    | "--check" :: paths -> true, paths
    | paths -> false, paths
  in
  if not (List.for_all Fun.id (List.map (format ~check) paths)) then exit 1
;;
