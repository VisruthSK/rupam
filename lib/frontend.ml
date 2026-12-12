open Parser

let hole x =
  match x.Syntax.form with
  | Syntax.Name (Bare, "_") -> true
  | _ -> false
;;

let pieces parse (x : Syntax.expr) text =
  let length = String.length text in
  let buffer = Buffer.create length in
  let flush acc =
    if Buffer.length buffer = 0
    then acc
    else (
      let piece = Syntax.Text_piece (Buffer.contents buffer) in
      Buffer.clear buffer;
      piece :: acc)
  in
  let slot start finish =
    let source = String.sub text start (finish - start) in
    let trimmed = String.trim source in
    let echo, source =
      if
        String.ends_with ~suffix:"=" trimmed
        && not (String.ends_with ~suffix:"==" trimmed)
      then (
        let body = String.sub trimmed 0 (String.length trimmed - 1) in
        Some (body ^ "="), body)
      else None, source
    in
    let format, source =
      match String.rindex_opt source ':' with
      | Some i
        when String.for_all
               (fun c -> String.contains "<>^=+- 0123456789,.dfeg%" c)
               (String.sub source (i + 1) (String.length source - i - 1)) ->
        ( Some (String.sub source (i + 1) (String.length source - i - 1))
        , String.sub source 0 i )
      | _ -> None, source
    in
    let position = fst x.span in
    let value = parse { position with pos_cnum = position.pos_cnum + start + 1 } source in
    Syntax.Slot { value; format; echo }
  in
  let rec scan i acc =
    if i >= length
    then List.rev (flush acc)
    else (
      match text.[i] with
      | '{' when i + 1 < length && text.[i + 1] = '{' ->
        Buffer.add_char buffer '{';
        scan (i + 2) acc
      | '}' when i + 1 < length && text.[i + 1] = '}' ->
        Buffer.add_char buffer '}';
        scan (i + 2) acc
      | '{' ->
        let rec close j depth =
          if j >= length
          then Diagnostic.fail Bad_interpolation "Unclosed { in string"
          else (
            match text.[j] with
            | '{' -> close (j + 1) (depth + 1)
            | '}' when depth = 0 -> j
            | '}' -> close (j + 1) (depth - 1)
            | _ -> close (j + 1) depth)
        in
        let finish = close (i + 1) 0 in
        let acc = flush acc in
        scan (finish + 1) (slot (i + 1) finish :: acc)
      | '}' ->
        Diagnostic.fail
          Bad_interpolation
          "Unmatched } in string; write }} for a literal brace"
      | c ->
        Buffer.add_char buffer c;
        scan (i + 1) acc)
  in
  scan 0 []
;;

let rec desugar parse (x : Syntax.expr) =
  match x.form with
  | Pipe (piped, ({ form = Call (f, args); _ } as call))
    when List.exists (fun (_, a) -> hole a) args ->
    let filled = ref false in
    let args =
      List.map
        (fun (n, a) ->
           if hole a && not !filled
           then (
             filled := true;
             n, piped)
           else n, a)
        args
    in
    desugar parse { call with form = Call (f, args) }
  | _ -> desugared parse x

and desugared parse x =
  let desugar = desugar parse in
  let x = Syntax.map desugar x in
  match x.form with
  | Literal (Text text) when String.contains text '{' || String.contains text '}' ->
    (match pieces parse x text with
     | [ Text_piece plain ] -> { x with form = Literal (Text plain) }
     | [] -> { x with form = Literal (Text "") }
     | pieces -> { x with form = Interpolate pieces })
  | Pipe (piped, { form = Tap (tap, args); _ }) ->
    { x with form = Tap (tap, (None, piped) :: args) }
  | Call (f, args) when List.exists (fun (_, a) -> hole a) args ->
    let count = ref 0 in
    let args =
      List.map
        (fun (n, a) ->
           if hole a
           then (
             incr count;
             n, { a with form = Name (Bare, "_" ^ string_of_int !count) })
           else n, a)
        args
    in
    let params = List.init !count (fun i -> "_" ^ string_of_int (i + 1)) in
    { x with form = Lambda (params, { x with form = Call (f, args) }) }
  | _ -> x
;;

let rec items ?(comment = ignore) ?(surface = false) lexbuf =
  let expression position source =
    let buffer = Lexing.from_string source in
    Lexing.set_position buffer position;
    match items buffer with
    | [ { Syntax.declaration = Evaluate value; _ } ] -> value
    | _ -> Diagnostic.fail Bad_interpolation "A string slot holds one expression"
  in
  let desugar = desugar expression in
  let declaration = function
    | Syntax.Let (n, None, x) ->
      (match desugar x with
       | { form = Lambda (ps, body); _ } ->
         Syntax.Let
           (n, Some (List.map (fun name -> { Syntax.name; annotation = None }) ps), body)
       | x -> Syntax.Let (n, None, x))
    | Syntax.Let (n, ps, x) -> Syntax.Let (n, ps, desugar x)
    | Evaluate x -> Evaluate (desugar x)
    | d -> d
  in
  let complete = function
    | NAME _
    | QUOTED _
    | INT _
    | FLOAT _
    | STRING _
    | DATE _
    | TRUE
    | FALSE
    | NONE
    | RB
    | RC
    | RP
    | QUESTION -> true
    | _ -> false
  in
  let frontier = ref lexbuf.lex_curr_p in
  let rec read () =
    lexbuf.lex_curr_p <- !frontier;
    let t = Lexer.token lexbuf in
    frontier := lexbuf.lex_curr_p;
    match t with
    | COMMENT text ->
      comment { Syntax.line = lexbuf.lex_start_p.pos_lnum; text };
      read ()
    | t -> t, lexbuf.lex_start_p, lexbuf.lex_curr_p
  in
  let pending = ref []
  and previous = ref END
  and brackets = ref [] in
  let pop () =
    match !pending with
    | [] -> read ()
    | token :: rest ->
      pending := rest;
      token
  in
  let rec significant () =
    match pop () with
    | END, _, _ -> significant ()
    | token -> token
  in
  let binding_ahead () =
    let seen = ref [] in
    let rec scan depth =
      let ((t, _, _) as token) = pop () in
      seen := token :: !seen;
      match t with
      | WALRUS when depth = 0 -> true
      | EOF -> false
      | (END | SEMI | RP | RB | RC) when depth = 0 -> false
      | LP | LB | LC -> scan (depth + 1)
      | RP | RB | RC -> scan (depth - 1)
      | _ -> scan depth
    in
    let found = scan 0 in
    pending := List.rev_append !seen !pending;
    found
  in
  let rec next _ =
    let t, start, finish = pop () in
    let deliver ?(finish = finish) t =
      lexbuf.lex_start_p <- start;
      lexbuf.lex_curr_p <- finish;
      previous := t;
      t
    in
    let inside_brackets =
      match !brackets with
      | `Block :: _ | [] -> false
      | (`Group | `Arguments) :: _ -> true
    in
    match t with
    | SEMI when inside_brackets ->
      Diagnostic.fail
        ~span:(start, finish)
        Syntax_error
        "`;` ends an item and cannot appear inside brackets"
    | SEMI -> deliver SEMI
    | END when inside_brackets || not (complete !previous) -> next lexbuf
    | END ->
      let ((following, _, _) as token) = significant () in
      pending := token :: !pending;
      (match following with
       | PIPE | BAR | ELSE | RP | RB | RC -> next lexbuf
       | _ -> deliver END)
    | EOF when complete !previous -> deliver END
    | LC ->
      let ((following, _, _) as token) = significant () in
      pending := token :: !pending;
      let block =
        match following with
        | SET -> true
        | NAME _ | QUOTED _ -> binding_ahead ()
        | _ -> false
      in
      brackets := (if block then `Block else `Group) :: !brackets;
      deliver LC
    | (NAME _ | QUOTED _)
      when (not inside_brackets)
           && (!previous = END || !previous = SEMI || !previous = LC)
           && binding_ahead () ->
      pending := (t, start, finish) :: !pending;
      deliver ~finish:start BIND
    | NAME n
      when List.mem n Syntax.type_arguments
           && List.nth_opt !brackets 0 = Some `Arguments
           && (!previous = LP || !previous = COMMA) ->
      let ((following, _, _) as token) = significant () in
      pending := token :: !pending;
      deliver (if following = EQ then TYPE_ARG n else t)
    | LP ->
      brackets := `Arguments :: !brackets;
      deliver t
    | LB ->
      brackets := `Group :: !brackets;
      deliver t
    | RP | RB | RC ->
      (brackets
       := match !brackets with
          | _ :: rest -> rest
          | [] -> []);
      deliver t
    | t -> deliver t
  in
  let parsed = Parser.program next lexbuf in
  if surface
  then parsed
  else
    List.map
      (fun (i : Syntax.item) -> { i with declaration = declaration i.declaration })
      parsed
;;

let parse_with ?comment ?surface buf =
  let span () = buf.Lexing.lex_start_p, buf.lex_curr_p in
  match items ?comment ?surface buf with
  | declarations -> declarations
  | exception Parser.Error ->
    let start = buf.lex_start_p.pos_cnum - buf.lex_abs_pos in
    let lexeme =
      Bytes.sub_string
        buf.lex_buffer
        start
        (buf.lex_curr_p.pos_cnum - buf.lex_abs_pos - start)
    in
    if lexeme = ""
    then Diagnostic.fail ~span:(span ()) Incomplete_input "Unfinished expression"
    else Diagnostic.fail ~span:(span ()) Syntax_error ("Unexpected " ^ lexeme)
  | exception Diagnostic.Error ({ span = None; _ } as d) ->
    raise (Diagnostic.Error { d with span = Some (span ()) })
;;

let parse buf = parse_with buf

let read ?(file = "") source =
  let buf = Lexing.from_string source in
  Lexing.set_filename buf file;
  parse buf
;;

let read_surface ?(file = "") source =
  let buf = Lexing.from_string source in
  Lexing.set_filename buf file;
  let comments = ref [] in
  let items =
    parse_with ~comment:(fun c -> comments := c :: !comments) ~surface:true buf
  in
  items, List.rev !comments
;;

let valid_prefix source =
  let buf = Lexing.from_string source in
  let rec boundaries depth acc =
    match Lexer.token buf with
    | EOF -> acc
    | LP | LB | LC -> boundaries (depth + 1) acc
    | RP | RB | RC -> boundaries (max 0 (depth - 1)) acc
    | (PIPE | END | SEMI) when depth = 0 ->
      boundaries depth (Lexing.lexeme_start buf :: acc)
    | _ -> boundaries depth acc
    | exception Diagnostic.Error _ -> acc
  in
  List.find_map
    (fun stop ->
       let text = String.trim (String.sub source 0 stop) in
       try
         match parse (Lexing.from_string text) with
         | [] -> None
         | ds -> Some (text, ds)
       with
       | Diagnostic.Error _ -> None)
    (boundaries 0 [])
;;

let table_draft source =
  match read source with
  | [ { Syntax.declaration = Evaluate expr; _ } ] -> None, expr
  | [ { Syntax.declaration = Let (name, None, expr); _ } ] -> Some name, expr
  | _ -> Diagnostic.fail Not_a_table "Expected a table expression or a binding"
;;

let incomplete source =
  match read source with
  | _ -> false
  | exception Diagnostic.Error { code = Incomplete_input; _ } -> true
  | exception Diagnostic.Error _ -> false
;;
