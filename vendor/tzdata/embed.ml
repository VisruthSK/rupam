let contents path = In_channel.with_open_bin path In_channel.input_all

let () =
  let zones =
    String.split_on_char '\n' (contents "data/zones") |> List.filter (( <> ) "")
  in
  let constants = Hashtbl.create 512 in
  let constant zone =
    let bytes = contents ("data/zoneinfo/" ^ zone) in
    match Hashtbl.find_opt constants bytes with
    | Some constant -> constant
    | None ->
      let constant = Printf.sprintf "file_%d" (Hashtbl.length constants) in
      Hashtbl.add constants bytes constant;
      Printf.printf "let %s = %S\n" constant bytes;
      constant
  in
  let files = List.map (fun zone -> zone, constant zone) zones in
  print_endline "let read = function";
  List.iter (fun (zone, file) -> Printf.printf "  | %S -> Some %s\n" zone file) files;
  print_endline "  | _ -> None";
  Printf.printf
    "let names = [ %s ]\n"
    (String.concat "; " (List.map (Printf.sprintf "%S") zones))
;;
