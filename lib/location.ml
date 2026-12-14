type root =
  | Resolved of string
  | Project
  | Here

let here_markers =
  [ ".here"
  ; ".vscode/settings.json"
  ; "_quarto.yml"
  ; "renv.lock"
  ; "pyproject.toml"
  ; "remake.yml"
  ; ".projectile"
  ; ".git"
  ; ".svn"
  ]
;;

let here_suffix = ".Rproj"
let slashed = String.map (fun c -> if c = '\\' then '/' else c)

let rooted path =
  let path = slashed path in
  (String.length path >= 1 && path.[0] = '/')
  || (String.length path >= 2 && path.[1] = ':')
;;

let from_cwd directory =
  match directory with
  | "." | "" -> Sys.getcwd ()
  | d when Filename.is_relative d -> Filename.concat (Sys.getcwd ()) d
  | d -> d
;;

let normal path =
  List.fold_left
    (fun kept segment ->
       match segment, kept with
       | ("" | "."), _ -> kept
       | "..", previous :: rest when previous <> ".." -> rest
       | segment, _ -> segment :: kept)
    []
    (String.split_on_char '/' (slashed path))
  |> List.rev
;;

let lexical path =
  let joined = String.concat "/" (normal path) in
  if String.length path >= 1 && (path.[0] = '/' || path.[0] = '\\')
  then "/" ^ joined
  else joined
;;

let segments path = normal (from_cwd path)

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
