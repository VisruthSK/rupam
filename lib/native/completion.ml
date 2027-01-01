type kind =
  | Function
  | File
  | Directory
  | Option
  | Declaration
  | Plain

type suggestion =
  { text : string
  ; detail : string
  ; kind : kind
  }

let suggestion ?(kind = Plain) text detail = { text; detail; kind }

let insert s =
  match s.kind with
  | Function -> s.text ^ "("
  | File -> s.text ^ "\""
  | Directory -> s.text ^ "/"
  | Option -> s.text ^ " = "
  | Declaration -> s.text ^ " := "
  | Plain -> s.text
;;

let verbs =
  List.map
    (fun (d : Verb.declaration) -> d.name, d.usage, d)
    (List.map Verb.declaration Verb.all @ List.map Verb.output Verb.outputs)
;;

let verb name =
  List.find_map (fun (v, signature, _) -> if v = name then Some signature else None) verbs
;;

let choices = function
  | "missing" | "group_missing" -> [ "skip"; "keep"; "error" ]
  | "empty" -> [ "drop"; "keep" ]
  | "relationship" -> [ "one_to_one"; "many_to_one"; "one_to_many"; "many_to_many" ]
  | _ -> []
;;

let keywords = [ "match"; "type"; "fn"; "if"; "else"; "import"; "contract" ]

let identifier c =
  c = '_'
  || c = '$'
  || c = '^'
  || Char.lowercase_ascii c <> Char.uppercase_ascii c
  || (c >= '0' && c <= '9')
;;

let word_start line =
  let rec go i = if i > 0 && identifier line.[i - 1] then go (i - 1) else i in
  go (String.length line)
;;

let backward line from stop =
  let rec go i depth =
    if i < 0
    then None
    else (
      match line.[i] with
      | ')' | ']' | '}' -> go (i - 1) (depth + 1)
      | ('(' | '[' | '{') when depth > 0 -> go (i - 1) (depth - 1)
      | c when depth = 0 && stop line i c -> Some i
      | _ -> go (i - 1) depth)
  in
  go from 0
;;

let opening line from = backward line from (fun _ _ c -> c = '(' || c = '[' || c = '{')

let expression_start line from =
  match
    backward line from (fun line i c ->
      match c with
      | '(' | '[' | '{' | ',' -> true
      | '=' ->
        let before = if i > 0 then line.[i - 1] else ' ' in
        let after = if i + 1 < String.length line then line.[i + 1] else ' ' in
        after <> '=' && not (String.contains "=!<>" before)
      | _ -> false)
  with
  | Some i -> i + 1
  | None -> 0
;;

let trim_right s =
  let rec go n =
    if n > 0 && (s.[n - 1] = ' ' || s.[n - 1] = '\n') then go (n - 1) else n
  in
  String.sub s 0 (go (String.length s))
;;

let ends_with_pipe s = String.ends_with ~suffix:"|>" (trim_right s)

let piped session line pipe =
  let start = expression_start line (pipe - 1) in
  match Session.table session (String.trim (String.sub line start (pipe - start))) with
  | t -> Some t
  | exception _ -> None
;;

let columns (t : Program.table) =
  List.map (fun (n, typ) -> suggestion n (Ground.display typ)) t.schema
;;

let bindings session =
  List.map
    (fun (n, (b : Scope.binding), detail) ->
       let detail =
         match b with
         | Table_value _ -> "table"
         | _ -> detail
       in
       n, b, suggestion n detail)
    (Scope.bindings (Session.env session))
;;

let functions session =
  List.map
    (fun (text, detail) -> suggestion ~kind:Function text detail)
    (Elaborate.builtins ())
  @ List.filter_map
      (fun (_, (b : Scope.binding), s) ->
         match b with
         | Helper _ | Table_function _ -> Some { s with kind = Function }
         | _ -> None)
      (bindings session)
;;

let values session =
  List.filter_map
    (fun (_, (b : Scope.binding), s) ->
       match b with
       | Helper _ | Table_function _ -> None
       | _ -> Some s)
    (bindings session)
;;

let tables session =
  List.filter_map
    (fun (_, (b : Scope.binding), s) ->
       match b with
       | Table_value _ | Contract _ -> Some s
       | _ -> None)
    (bindings session)
;;

let accepted before =
  let path_prefix = String.length before - 1 in
  let before =
    if path_prefix >= 0 && before.[path_prefix] = 'p' && word_start before = path_prefix
    then String.sub before 0 path_prefix
    else before
  in
  let before = String.trim before in
  let before =
    if String.ends_with ~suffix:"(" before
    then String.sub before 0 (String.length before - 1)
    else before
  in
  match
    String.sub before (word_start before) (String.length before - word_start before)
  with
  | "read_csv" | "write_csv" -> Some ([ ".csv" ], "CSV file")
  | "read_tsv" | "write_tsv" -> Some ([ ".tsv" ], "TSV file")
  | "read_parquet" | "write_parquet" -> Some ([ ".parquet" ], "Parquet file")
  | "contract" -> Some ([ ".yaml"; ".yml" ], "data dictionary")
  | _ -> None
;;

let files session ?kind prefix =
  let directory = Filename.concat (Session.directory session) (Filename.dirname prefix) in
  let keep e =
    match kind with
    | None -> true
    | Some (extensions, _) ->
      Sys.is_directory (Filename.concat directory e)
      || List.exists (fun x -> Filename.check_suffix e x) extensions
  in
  match Sys.readdir directory with
  | entries ->
    Array.to_list entries
    |> List.filter keep
    |> List.sort compare
    |> List.map (fun e ->
      let path =
        if Filename.dirname prefix = "." && not (String.starts_with ~prefix:"./" prefix)
        then e
        else Filename.concat (Filename.dirname prefix) e
      in
      { text = path
      ; kind =
          (if Sys.is_directory (Filename.concat directory e) then Directory else File)
      ; detail =
          (if Sys.is_directory (Filename.concat directory e)
           then "directory"
           else Option.fold ~none:"file" ~some:snd kind)
      })
  | exception Sys_error _ -> []
;;

let option_name argument =
  let operator = if String.ends_with ~suffix:":=" argument then 2 else 1 in
  if String.ends_with ~suffix:"=" argument
  then String.trim (String.sub argument 0 (String.length argument - operator))
  else ""
;;

let quoted line = (List.length (String.split_on_char '"' line) - 1) mod 2 = 1

let names session line =
  let start = word_start line in
  let word = String.sub line start (String.length line - start) in
  let candidates, start, word =
    if quoted line
    then (
      let quote = String.rindex line '"' + 1 in
      let prefix = String.sub line quote (String.length line - quote) in
      files session ?kind:(accepted (String.sub line 0 (quote - 1))) prefix, quote, prefix)
    else if start > 0 && line.[start - 1] = '.'
    then (
      let base = String.sub line 0 (start - 1) in
      let owner =
        String.sub base (word_start base) (String.length base - word_start base)
      in
      match Scope.lookup (Session.env session) owner with
      | Some (Contract contract) ->
        ( List.map (fun (t : Contract.table) -> suggestion t.name "table") contract.tables
        , start
        , word )
      | _ -> [], start, word)
    else if ends_with_pipe (String.sub line 0 start)
    then
      ( List.map (fun (v, d, _) -> suggestion ~kind:Function v d) verbs
        @ List.filter (fun s -> String.contains s.detail '>') (functions session)
      , start
      , word )
    else (
      let inside =
        match opening line (start - 1) with
        | Some paren ->
          let callee = String.sub line 0 paren in
          let callee_start = word_start callee in
          let verb = String.sub callee callee_start (paren - callee_start) in
          let before = String.sub line 0 callee_start in
          (match List.find_opt (fun (v, _, _) -> v = verb) verbs with
           | Some (_, _, d) when ends_with_pipe before ->
             let pipe = String.length (trim_right before) - 2 in
             Some (d, piped session line pipe, paren)
           | _ -> None)
        | None -> None
      in
      let argument =
        match inside with
        | Some (_, _, paren) ->
          let from =
            match backward line (start - 1) (fun _ _ c -> c = ',') with
            | Some comma when comma > paren -> comma + 1
            | _ -> paren + 1
          in
          String.trim (String.sub line from (start - from))
        | None -> ""
      in
      match inside with
      | Some (d, _, _) when List.mem (option_name argument) (Verb.labels d) ->
        let option = option_name argument in
        List.map (fun c -> suggestion c option) (choices option), start, word
      | Some (d, table, _) ->
        ( Option.fold ~none:[] ~some:columns table
          @ List.map
              (fun o ->
                 suggestion
                   ~kind:
                     (match Verb.canonical d (Configures (Plain o)) with
                      | Defines _ -> Declaration
                      | Configures _ -> Option)
                   o
                   "option")
              (Verb.labels d)
          @ functions session
          @ values session
        , start
        , word )
      | None ->
        ( values session
          @ functions session
          @ List.map (fun k -> suggestion k "keyword") keywords
        , start
        , word ))
  in
  let seen = Hashtbl.create 16 in
  ( start
  , List.filter
      (fun c ->
         let fresh = not (Hashtbl.mem seen c.text) in
         Hashtbl.replace seen c.text ();
         fresh && String.starts_with ~prefix:word c.text && c.text <> word)
      candidates )
;;

let complete session line =
  match Symbols.complete line with
  | Some (start, symbols) when not (quoted line) ->
    start, List.map (fun (name, symbol) -> suggestion symbol name) symbols
  | Some _ | None -> names session line
;;
