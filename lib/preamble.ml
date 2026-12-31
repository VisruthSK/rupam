let definition =
  Re.compile
    (Re.Perl.re
       {|^(?:def\s+([A-Za-z_][A-Za-z0-9_]*)|class\s+([A-Za-z_][A-Za-z0-9_]*)|([A-Za-z_][A-Za-z0-9_.]*)\s*(?:<-|=)\s|import\s+(?:\w+\s+as\s+)?(\w+))|})
;;

let word = Re.compile (Re.Perl.re {|[A-Za-z_.][A-Za-z0-9_.]*|})

let top_level line =
  line <> "" && line.[0] <> ' ' && line.[0] <> '\t' && line.[0] <> '}' && line.[0] <> ')'
;;

let blocks adapters =
  List.fold_left
    (fun blocks line ->
       match blocks with
       | (name, body) :: rest when not (top_level line) -> (name, line :: body) :: rest
       | _ ->
         let name =
           Option.bind (Re.exec_opt definition line) (fun g ->
             List.find_map (fun i -> Re.Group.get_opt g i) [ 1; 2; 3; 4 ])
         in
         (name, [ line ]) :: blocks)
    []
    (String.split_on_char '\n' adapters)
  |> List.rev_map (fun (name, body) -> name, String.concat "\n" (List.rev body))
;;

let words text =
  List.concat_map
    (fun g ->
       let word = Re.Group.get g 0 in
       match String.index_opt word '.' with
       | Some i when i > 0 -> [ word; String.sub word 0 i ]
       | _ -> [ word ])
    (Re.all word text)
;;

type block =
  { text : string
  ; name : string option
  ; needs : string list
  }

type t =
  { blocks : block list
  ; defined : (string, block) Hashtbl.t
  }

let helpers adapters =
  let blocks =
    List.map (fun (name, text) -> { text; name; needs = words text }) (blocks adapters)
  in
  let defined = Hashtbl.create 64 in
  List.iter
    (fun block -> Option.iter (fun name -> Hashtbl.replace defined name block) block.name)
    blocks;
  { blocks; defined }
;;

let used { blocks; defined } names =
  let needed = Hashtbl.create 64 in
  let rec close = function
    | [] -> ()
    | name :: rest ->
      (match Hashtbl.find_opt defined name with
       | Some block when not (Hashtbl.mem needed name) ->
         Hashtbl.replace needed name ();
         close (List.rev_append block.needs rest)
       | Some _ | None -> close rest)
  in
  close names;
  blocks
  |> List.filter (fun block ->
    match block.name with
    | Some name -> Hashtbl.mem needed name && Hashtbl.find defined name == block
    | None -> String.trim block.text <> "")
  |> List.map (fun block -> block.text)
  |> String.concat "\n"
;;
