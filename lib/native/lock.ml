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

type pivot =
  { binding : string option [@yojson.option]
  ; names_from : string
  ; levels : string list
  }
[@@deriving yojson]

type entry =
  { source : string
  ; target : Target.t
  ; compiler : string
  ; strict : bool
  ; inputs : input list
  ; schemas : schema list
  ; pivots : pivot list [@default []] [@yojson_drop_if fun pivots -> pivots = []]
  }
[@@deriving yojson]

type file =
  { version : int
  ; entries : entry list
  }
[@@deriving yojson]

let version = 1

let directory (project : Project.t) source =
  Project.base project (Filename.dirname source)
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
    entry.schemas;
  List.iter
    (fun p ->
       Printf.printf
         "%s: columns from %s\n  %s\n"
         (Option.value p.binding ~default:"unnamed pivot")
         p.names_from
         (String.concat ", " p.levels))
    entry.pivots
;;

let pivots items =
  let found = ref [] in
  let note binding (step : Program.step) =
    match step with
    | Pivot_wider { names_from; levels; discovered = true; _ } ->
      (match
         List.find_opt (fun p -> p.binding = binding && p.names_from = names_from) !found
       with
       | None -> found := { binding; names_from; levels } :: !found
       | Some p when p.levels = levels -> ()
       | Some _ ->
         Diagnostic.fail
           Pivot_shape
           (Printf.sprintf
              "Two pivots%s take their columns from %s, so the lock cannot tell them \
               apart. Give each its own name"
              (Option.fold ~none:"" ~some:(fun n -> " in " ^ n) binding)
              names_from))
    | _ -> ()
  in
  let search binding e =
    ignore
      (Program.exists
         (fun e ->
            (match e.node with
             | Embedded (Transform (Table t)) ->
               List.iter
                 (fun (s : Program.stage) -> note binding s.step)
                 (Program.stages t)
             | _ -> ());
            false)
         e)
  in
  List.iter
    (function
      | Program.Define (id, e) -> search (Some id.name) e
      | Show e | Write (e, _) -> search None e
      | Variant _ -> ())
    items;
  List.rev !found
;;

let tables items =
  let found = ref [] in
  List.iter
    (function
      | Program.Define (_, e) | Show e | Write (e, _) ->
        ignore
          (Program.exists
             (fun e ->
                (match e.node with
                 | Embedded (Transform (Table t)) -> found := t :: !found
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
    unique Program.files
    |> List.map (fun (file : Ground.t Program.file) ->
      { path = Rupam.Location.relative ~root file.path
      ; columns =
          List.map (fun (name, t) -> { name; type_ = Ground.display t }) file.columns
      })
  in
  let entry =
    { source = Rupam.Location.relative ~root source
    ; target = Project.require_target project
    ; compiler
    ; strict = project.strict.value
    ; inputs =
        List.map
          (fun path : input ->
             { path = Rupam.Location.relative ~root path; sha256 = Data_file.digest path })
          (unique Program.sources)
    ; schemas
    ; pivots = pivots items
    }
  in
  root, entry, unique Program.contracts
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

let levels ~(project : Project.t) ~source (env : Rupam.Scope.env) table column =
  let root = directory project source in
  let source = Rupam.Location.relative ~root source in
  let entries =
    List.filter
      (fun e ->
         e.source = source
         && Option.fold
              ~none:true
              ~some:(fun target -> e.target = target)
              project.target.value)
      (Option.value (load root) ~default:[])
  in
  match
    List.find_opt
      (fun p -> p.binding = env.binding && p.names_from = column)
      (List.concat_map (fun e -> e.pivots) entries)
  with
  | Some p -> p.levels
  | None -> Rupam.Scope.undiscovered env table column
;;
