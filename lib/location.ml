let slashed = String.map (fun c -> if c = '\\' then '/' else c)

let segments path =
  let absolute =
    if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path else path
  in
  List.fold_left
    (fun kept segment ->
       match segment, kept with
       | ("" | "."), _ -> kept
       | "..", _ :: rest -> rest
       | segment, _ -> segment :: kept)
    []
    (String.split_on_char '/' (slashed absolute))
  |> List.rev
;;

let relative ~root path =
  let rec within root path =
    match root, path with
    | [], rest -> Some rest
    | r :: root, p :: path when r = p -> within root path
    | _ -> None
  in
  match within (segments root) (segments path) with
  | Some rest -> String.concat "/" rest
  | None -> slashed path
;;

let absolute ~root path =
  let full = if Filename.is_relative path then Filename.concat root path else path in
  let joined = String.concat "/" (segments full) in
  if String.length joined >= 2 && joined.[1] = ':' then joined else "/" ^ joined
;;
