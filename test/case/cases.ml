open Rupam_case

let lines file = In_channel.with_open_bin file In_channel.input_lines

let slug heading =
  String.lowercase_ascii heading
  |> String.to_seq
  |> Seq.filter_map (function
    | ('a' .. 'z' | '0' .. '9' | '-' | '_') as c -> Some c
    | ' ' -> Some '-'
    | _ -> None)
  |> String.of_seq
;;

let headings file =
  List.filter_map
    (fun line ->
       let marks = Astring.String.take ~sat:(Char.equal '#') line in
       let level = String.length marks in
       if level >= 2 && String.length line > level && line.[level] = ' '
       then (
         let text = String.trim (Astring.String.with_index_range ~first:level line) in
         Some (slug text, text))
       else None)
    (lines file)
;;

let chapters spec =
  List.filter_map
    (fun line ->
       match Astring.String.cut ~sep:"](" line with
       | Some (before, after) when String.starts_with ~prefix:"| [" before ->
         Option.map
           (fun (file, _) -> file, Astring.String.with_index_range ~first:3 before)
           (Astring.String.cut ~sep:")" after)
       | _ -> None)
    (lines (Filename.concat spec "README.md"))
;;

let cell text =
  String.split_on_char '\n' text
  |> String.concat " "
  |> String.split_on_char '|'
  |> String.concat "\\|"
;;

let status : Case.status -> string = function
  | Active -> "active"
  | Pending -> "pending"
  | Dialect targets -> "only " ^ String.concat ", " (List.map Rupam.Target.name targets)
;;

let table cases =
  "| ID | Case | Program | Expected | Status |\n| --- | --- | --- | --- | --- |\n"
  ^ String.concat
      ""
      (List.map
         (fun (c : Case.t) ->
            Printf.sprintf
              "| %s | %s | %s | %s | %s |\n"
              c.id
              (cell c.title)
              (cell c.program)
              (cell c.expected)
              (status c.status))
         cases)
;;

let chapter_page spec ~chapter ~name cases =
  let headings = headings (Filename.concat spec chapter) in
  List.iter
    (fun (c : Case.t) ->
       Option.iter
         (fun heading ->
            if not (List.mem_assoc heading headings)
            then failwith (c.id ^ ": " ^ chapter ^ " has no heading #" ^ heading))
         c.section.heading)
    cases;
  let part heading title =
    match List.filter (fun (c : Case.t) -> c.section.heading = heading) cases with
    | [] -> ""
    | here -> "\n" ^ title ^ "\n\n" ^ table here
  in
  let sections =
    List.fold_left
      (fun seen (slug, text) ->
         if List.mem_assoc slug seen then seen else seen @ [ slug, text ])
      []
      headings
  in
  Printf.sprintf "\n## %s\n" name
  ^ part None (Printf.sprintf "[%s](%s)" name chapter)
  ^ String.concat
      ""
      (List.map
         (fun (slug, text) ->
            part (Some slug) (Printf.sprintf "### [%s](%s#%s)" text chapter slug))
         sections)
;;

let page ~fixtures ~spec =
  let cases = Case.all fixtures in
  let chapters = chapters spec in
  List.iter
    (fun (c : Case.t) ->
       if not (List.mem_assoc c.section.chapter chapters)
       then failwith (c.id ^ ": " ^ c.section.chapter ^ " is not a chapter in README.md"))
    cases;
  "# Conformance cases\n\n\
   Each case is a fixture in `test/conformance`, and this page is generated from\n\
   them; `scripts/dev promote` updates it. [Conformance](conformance.md) says how\n\
   results are compared. A pending case is specified but not yet implemented.\n"
  ^ String.concat
      ""
      (List.filter_map
         (fun (chapter, name) ->
            match List.filter (fun (c : Case.t) -> c.section.chapter = chapter) cases with
            | [] -> None
            | here -> Some (chapter_page spec ~chapter ~name here))
         chapters)
;;

let () =
  match Sys.argv with
  | [| _; fixtures; spec |] ->
    (match page ~fixtures ~spec with
     | text ->
       set_binary_mode_out stdout true;
       print_string text
     | exception Failure problem ->
       prerr_endline ("cases: " ^ problem);
       exit 1)
  | _ ->
    prerr_endline "usage: cases FIXTURES SPEC";
    exit 2
;;
