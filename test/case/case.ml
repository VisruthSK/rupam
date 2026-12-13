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
  let id = required "id" in
  if
    not
      (String.length id > 1
       && id.[0] = 'C'
       && String.for_all
            (function
              | '0' .. '9' -> true
              | _ -> false)
            (String.sub id 1 (String.length id - 1)))
  then invalid file ("id " ^ id ^ " is not C followed by digits");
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
  { id; status; description }
;;

let load file =
  match Toml.Parser.from_filename file with
  | `Ok document -> of_document ~file document
  | `Error (message, _) -> invalid file message
;;

let number case = int_of_string (String.sub case.id 1 (String.length case.id - 1))

let all directory =
  Sys.readdir directory
  |> Array.to_list
  |> List.filter (fun f -> Filename.check_suffix f ".toml")
  |> List.map (fun f ->
    let case = load (Filename.concat directory f) in
    if case.id ^ ".toml" <> f then invalid f ("the file holds case " ^ case.id);
    case)
  |> List.sort (fun a b -> compare (number a) (number b))
;;
