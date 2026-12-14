type origin =
  | Default
  | Global of string
  | Project_file of string
  | Session of string

type 'a setting =
  { value : 'a
  ; origin : origin
  }

type t =
  { root : string option
  ; target : Target.t option setting
  ; preview_digits : int setting
  ; display_digits : int setting
  ; strict : bool setting
  }

let file = "rupam.toml"
let default value = { value; origin = Default }

let standalone =
  { root = None
  ; target = default None
  ; preview_digits = default 2
  ; display_digits = default Display.default_digits
  ; strict = default true
  }
;;

let global_file () =
  let env name =
    match Sys.getenv_opt name with
    | Some "" -> None
    | value -> value
  in
  let base =
    if Sys.win32
    then env "APPDATA"
    else (
      match env "XDG_CONFIG_HOME" with
      | Some path when not (Filename.is_relative path) -> Some path
      | _ -> Option.map (fun home -> Filename.concat home ".config") (env "HOME"))
  in
  Option.map (fun dir -> Filename.concat (Filename.concat dir "rupam") file) base
;;

let options t =
  let row name display setting =
    let origin =
      match setting.origin with
      | Default -> "default"
      | Global path -> "global " ^ path
      | Project_file path -> "project " ^ path
      | Session source -> "session " ^ source
    in
    name, display setting.value, origin
  in
  let part f = Option.fold ~none:"unset" ~some:f in
  [ row
      "target.language"
      (part (fun (t : Target.t) -> Target.language_name t.language))
      t.target
  ; row
      "target.dialect"
      (part (fun (t : Target.t) -> Target.dialect_name t.dialect))
      t.target
  ; row "check.strict" Display.bool t.strict
  ; row "preview.digits" string_of_int t.preview_digits
  ; row "display.digits" string_of_int t.display_digits
  ]
;;

let rec find_up found directory =
  if found directory
  then Some directory
  else (
    let parent = Filename.dirname directory in
    if parent = directory then None else find_up found parent)
;;

let locate directory =
  let global = global_file () in
  find_up
    (fun directory ->
       let candidate = Filename.concat directory file in
       Sys.file_exists candidate && global <> Some candidate)
    directory
;;

let read path origin previous =
  let settings =
    match Toml.Parser.from_filename path with
    | `Ok table -> table
    | `Error (message, { line; column; _ }) ->
      Diagnostic.fail
        Invalid_config
        (Printf.sprintf "%s:%d:%d: %s" path line column message)
  in
  let field section name parse inherited =
    let invalid expected =
      Diagnostic.fail
        Invalid_config
        (path ^ ": " ^ section ^ "." ^ name ^ " expects " ^ expected)
    in
    match Toml.Lenses.(get settings (key section)) with
    | None -> inherited
    | Some (Toml.Types.TTable fields) ->
      (match Toml.Lenses.(get fields (key name)) with
       | None -> inherited
       | Some raw -> { value = parse raw invalid; origin })
    | Some _ -> Diagnostic.fail Invalid_config (path ^ ": " ^ section ^ " must be a table")
  in
  let text section name names =
    field
      section
      name
      (fun raw invalid ->
         match raw with
         | Toml.Types.TString n when List.mem_assoc n names -> Some (List.assoc n names)
         | _ -> invalid (String.concat " or " (List.map fst names)))
      (default None)
  in
  let language = text "target" "language" Target.languages in
  let dialect = text "target" "dialect" Target.dialects in
  let target =
    let invalid message = Diagnostic.fail Invalid_config (path ^ ": " ^ message) in
    match language.value, dialect.value with
    | None, None -> previous.target
    | Some l, None -> { value = Some (Target.default l); origin }
    | None, Some d -> { value = Target.make (Target.language_of d) d; origin }
    | Some l, Some d ->
      (match Target.make l d with
       | Some t -> { value = Some t; origin }
       | None ->
         invalid
           (Printf.sprintf
              "%s is not a dialect of %s"
              (Target.dialect_name d)
              (Target.language_name l)))
  in
  { previous with
    target
  ; strict =
      field
        "check"
        "strict"
        (fun raw invalid ->
           match raw with
           | Toml.Types.TBool b -> b
           | _ -> invalid "true or false")
        previous.strict
  ; preview_digits =
      field
        "preview"
        "digits"
        (fun raw invalid ->
           match raw with
           | Toml.Types.TInt n when n >= 0 && n <= 17 -> n
           | _ -> invalid "an integer from 0 to 17")
        previous.preview_digits
  ; display_digits =
      field
        "display"
        "digits"
        (fun raw invalid ->
           match origin, raw with
           | Global _, Toml.Types.TInt n when n >= 1 && n <= 17 -> n
           | Global _, _ -> invalid "an integer from 1 to 17"
           | _ ->
             Diagnostic.fail
               Invalid_config
               (path
                ^ ": display.digits is a personal setting; set it in the user rupam.toml"
               ))
        previous.display_digits
  }
;;

let load directory =
  let directory = Location.from_cwd directory in
  let base =
    match global_file () with
    | Some path when Sys.file_exists path -> read path (Global path) standalone
    | _ -> standalone
  in
  match locate directory with
  | None -> base
  | Some root ->
    let path = Filename.concat root file in
    read path (Project_file path) { base with root = Some root }
;;

let marked directory =
  List.exists
    (fun marker -> Sys.file_exists (Filename.concat directory marker))
    Location.here_markers
  ||
  try
    Array.exists
      (fun f -> Filename.check_suffix f Location.here_suffix)
      (Sys.readdir directory)
  with
  | Sys_error _ -> false
;;

let base project directory =
  match project.root with
  | Some root -> root
  | None ->
    let directory = Location.from_cwd directory in
    Option.value (find_up marked directory) ~default:directory
;;

let unmarked project directory =
  let directory = Location.from_cwd directory in
  if project.root = None && find_up marked directory = None then Some directory else None
;;

let exported project : Location.root =
  match project.root with
  | Some _ -> Project
  | None -> Here
;;

let require_target project =
  match project.target.value with
  | Some d -> d
  | None ->
    Diagnostic.fail
      Missing_target
      "No target. Pass --target r-tidypolars, r-dplyr or python-polars, or set [target] \
       language and dialect in rupam.toml"
;;
