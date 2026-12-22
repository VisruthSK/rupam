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

let split_root path =
  match String.split_on_char '/' (slashed path) with
  | "" :: "" :: server :: share :: rest when server <> "" && share <> "" ->
    "//" ^ server ^ "/" ^ share ^ "/", rest
  | "" :: rest when String.length path > 0 && (path.[0] = '/' || path.[0] = '\\') ->
    "/", rest
  | drive :: (_ :: _ as rest) as segments when String.length drive = 2 && drive.[1] = ':'
    ->
    (match drive.[0] with
     | 'A' .. 'Z' | 'a' .. 'z' -> drive ^ "/", rest
     | _ -> "", segments)
  | segments -> "", segments
;;

let rooted path = fst (split_root path) <> ""

let from_cwd directory =
  match directory with
  | "." | "" -> Sys.getcwd ()
  | d when not (rooted d) -> Filename.concat (Sys.getcwd ()) d
  | d -> d
;;

let normal path =
  let root, segments = split_root path in
  let kept =
    List.fold_left
      (fun kept segment ->
         match segment, kept with
         | ("" | "."), _ -> kept
         | "..", previous :: rest when previous <> ".." -> rest
         | "..", [] when root <> "" -> []
         | segment, _ -> segment :: kept)
      []
      segments
  in
  root, List.rev kept
;;

let lexical path =
  let root, parts = normal path in
  root ^ String.concat "/" parts
;;

let relative ~root path =
  let rec from_common root path =
    match root, path with
    | r :: root, p :: path when r = p -> from_common root path
    | _ -> List.fold_left (fun rest _ -> ".." :: rest) path root
  in
  let base, prefix = normal (from_cwd root) in
  let volume, parts = normal (from_cwd path) in
  if String.equal (String.lowercase_ascii base) (String.lowercase_ascii volume)
  then String.concat "/" (from_common prefix parts)
  else volume ^ String.concat "/" parts
;;

let absolute ~root path =
  let full = if rooted path then path else Filename.concat (from_cwd root) path in
  lexical full
;;
