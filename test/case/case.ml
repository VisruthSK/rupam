open Rupam

type status =
  | Active
  | Pending
  | Dialect of Target.t list

type section =
  { chapter : string
  ; heading : string option
  }

type description =
  { title : string
  ; section : section
  ; program : string
  ; expected : string
  }

type t =
  { id : string
  ; status : status
  ; reason : string option
  ; description : description option
  }

let invalid file problem = failwith (file ^ ": " ^ problem)

let section file text =
  let chapter, heading =
    match String.index_opt text '#' with
    | Some i ->
      String.sub text 0 i, Some (String.sub text (i + 1) (String.length text - i - 1))
    | None -> text, None
  in
  if not (Filename.check_suffix chapter ".md" && Filename.basename chapter = chapter)
  then invalid file ("section " ^ text ^ " does not name a specification chapter");
  if heading = Some "" then invalid file ("section " ^ text ^ " has an empty heading");
  { chapter; heading }
;;

let named file =
  let id = Filename.remove_extension (Filename.basename file) in
  let word text =
    text <> ""
    && String.for_all
         (function
           | 'a' .. 'z' | '0' .. '9' -> true
           | _ -> false)
         text
  in
  let words = String.split_on_char '-' id in
  if not (List.for_all word words && List.length words >= 2 && List.length words <= 5)
  then invalid file "a case is named with two to five lowercase words joined by hyphens";
  id
;;

let of_document ~file document =
  let get path = Toml.Lenses.get document path in
  let given name =
    match get Toml.Lenses.(key name |-- string) with
    | Some text when String.trim text <> "" -> Some text
    | Some _ | None -> None
  in
  let required name =
    match given name with
    | Some text -> text
    | None -> invalid file ("a case needs a nonempty " ^ name)
  in
  let id = named file in
  let status : status =
    match required "status" with
    | "active" -> Active
    | "pending" -> Pending
    | "dialect" ->
      (match
         ( get Toml.Lenses.(key "dialects" |-- array |-- strings)
         , get Toml.Lenses.(key "reason" |-- string) )
       with
       | Some names, Some _ ->
         Dialect
           (List.map
              (fun name ->
                 match List.assoc_opt name Target.targets with
                 | Some target -> target
                 | None -> invalid file ("unknown dialect " ^ name))
              names)
       | _ -> invalid file "a dialect case lists dialects and a reason")
    | _ -> invalid file "status must be active, pending or dialect"
  in
  let description =
    match status, List.map given [ "title"; "section"; "program"; "expected" ] with
    | _, [ Some title; Some s; Some program; Some expected ] ->
      Some { title; section = section file s; program; expected }
    | Pending, [ None; None; None; None ] -> None
    | Pending, _ ->
      invalid
        file
        "a pending case has all of title, section, program and expected, or none"
    | (Active | Dialect _), _ ->
      invalid file "an active case needs a title, section, program and expected outcome"
  in
  { id; status; reason = given "reason"; description }
;;

let load file =
  match Toml.Parser.from_filename file with
  | `Ok document -> of_document ~file document
  | `Error (message, _) -> invalid file message
;;

let all directory =
  Sys.readdir directory
  |> Array.to_list
  |> List.filter (fun f -> Filename.check_suffix f ".toml")
  |> List.sort String.compare
  |> List.map (fun f -> load (Filename.concat directory f))
;;

let cell text =
  String.split_on_char '\n' text
  |> String.concat " "
  |> String.split_on_char '|'
  |> String.concat "\\|"
;;
