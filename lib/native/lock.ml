open Ppx_yojson_conv_lib.Yojson_conv.Primitives

let compiler = "rupam " ^ Version.version
let file_name = "rupam.lock"

type input =
  { path : string
  ; sha256 : string
  }
[@@deriving yojson]

type column =
  { name : string
  ; type_ : string [@key "type"]
  }
[@@deriving yojson]

type schema =
  { path : string
  ; columns : column list
  }
[@@deriving yojson]

type entry =
  { source : string
  ; target : Target.t
  ; compiler : string
  ; strict : bool
  ; inputs : input list
  ; schemas : schema list
  }
[@@deriving yojson]

type file =
  { version : int
  ; entries : entry list
  }
[@@deriving yojson]

let version = 1

let directory (project : Project.t) source =
  Option.value project.root ~default:(Filename.dirname source)
;;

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
    (String.split_on_char
       '/'
       (String.map (fun c -> if c = '\\' then '/' else c) absolute))
  |> List.rev
;;

let relative root path =
  let rec within root path =
    match root, path with
    | [], rest -> Some rest
    | r :: root, p :: path when r = p -> within root path
    | _ -> None
  in
  match within (segments root) (segments path) with
  | Some rest -> String.concat "/" rest
  | None -> path
;;

let load root =
  let path = Filename.concat root file_name in
  if not (Sys.file_exists path)
  then Some []
  else (
    match file_of_yojson (Yojson.Safe.from_file path) with
    | { version = v; entries } when v = version -> Some entries
    | _ -> None
    | exception (Yojson.Json_error _ | Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error _)
      -> None)
;;

let save root entries =
  Out_channel.with_open_text (Filename.concat root file_name) (fun channel ->
    output_string
      channel
      (Yojson.Safe.pretty_to_string (yojson_of_file { version; entries }) ^ "\n"))
;;

let print_schemas entry =
  List.iter
    (fun schema ->
       print_endline schema.path;
       List.iter (fun c -> Printf.printf "  %s  %s\n" c.name c.type_) schema.columns)
    entry.schemas
;;

let tables items =
  let found = ref [] in
  List.iter
    (function
      | TransformIR.Define (_, e) | Show e | Write (e, _) ->
        ignore
          (TransformIR.exists
             (fun e ->
                (match e.node with
                 | Table t -> found := t :: !found
                 | _ -> ());
                false)
             e)
      | Variant _ -> ())
    items;
  List.rev !found
;;

let analysis ~(project : Project.t) ~source items =
  let root = directory project source in
  let tables = tables items in
  let unique f = List.concat_map f tables |> List.sort_uniq compare in
  let schemas =
    unique TransformIR.files
    |> List.map (fun (file : TransformIR.file) ->
      { path = relative root file.path
      ; columns =
          List.map (fun (name, t) -> { name; type_ = Types.display t }) file.columns
      })
  in
  let entry =
    { source = relative root source
    ; target = Project.require_target project
    ; compiler
    ; strict = project.strict.value
    ; inputs =
        List.map
          (fun path : input ->
             { path = relative root path; sha256 = Data_file.digest path })
          (unique TransformIR.sources)
    ; schemas
    }
  in
  root, entry, unique TransformIR.contracts
;;

let write root entry =
  let others =
    List.filter
      (fun e -> not (e.source = entry.source && e.target = entry.target))
      (Option.value (load root) ~default:[])
  in
  save root (others @ [ entry ])
;;

let establish ~project ~source items =
  let root, entry, contracts = analysis ~project ~source items in
  List.iter Data_dict.validate contracts;
  write root entry;
  entry
;;

let differences locked current =
  let field name a b = if a = b then [] else [ name ] in
  field "the compiler" locked.compiler current.compiler
  @ field "strict mode" locked.strict current.strict
  @ List.filter_map
      (fun (i : input) ->
         match List.find_opt (fun (l : input) -> l.path = i.path) locked.inputs with
         | Some l when l.sha256 = i.sha256 -> None
         | Some _ -> Some i.path
         | None -> Some (i.path ^ " (new)"))
      current.inputs
;;

let require ~project ~source items =
  let root, current, contracts = analysis ~project ~source items in
  let entries =
    match load root with
    | Some entries -> entries
    | None ->
      Diagnostic.fail
        Stale_lock
        (Printf.sprintf
           "%s was written by another rupam version. Run rupam lock %s to replace it."
           (Filename.concat root file_name)
           source)
  in
  match
    List.find_opt
      (fun e -> e.source = current.source && e.target = current.target)
      entries
  with
  | Some locked ->
    (match differences locked current with
     | [] -> locked
     | changed ->
       Diagnostic.fail
         Stale_lock
         (Printf.sprintf
            "%s changed since rupam lock. Run rupam lock %s, then compile again."
            (String.concat ", " changed)
            current.source))
  | None when current.schemas = [] ->
    List.iter Data_dict.validate contracts;
    write root current;
    current
  | None ->
    Diagnostic.fail
      Stale_lock
      (Printf.sprintf
         "%s reads files whose schemas rupam inferred. Review them with :schema, then \
          run rupam lock %s to commit them."
         current.source
         current.source)
;;
