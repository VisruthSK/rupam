open Parser

let hole x =
  match x.Syntax.form with
  | Syntax.Name (Bare, "_") -> true
  | _ -> false
;;

let placeholders =
  List.map (function
    | Syntax.Placeholder { at; name } ->
      let value : Syntax.expr = { form = Name (Bare, name); span = at } in
      Syntax.Slot { value; format = None; echo = None; written = name }
    | (Text_piece _ | Slot _) as piece -> piece)
;;

let name_template = function
  | ( (Some (Syntax.Configures (Plain "names")) as label)
    , ({ Syntax.form = Interpolate pieces; _ } as template) ) ->
    label, { template with form = Syntax.Interpolate (placeholders pieces) }
  | argument -> argument
;;

let without_placeholders =
  List.iter (function
    | Syntax.Placeholder { at; name } ->
      Diagnostic.fail
        ~span:at
        Bad_interpolation
        ("Unexpected " ^ name ^ " in a string slot")
    | Text_piece _ | Slot _ -> ())
;;

let rec desugar (x : Syntax.expr) =
  match x.form with
  | Call (({ form = Name (Bare, "across"); _ } as across), args) ->
    desugared { x with form = Call (across, List.map name_template args) }
  | Pipe (piped, ({ form = Call (f, args); _ } as call))
    when List.exists (fun (_, a) -> hole a) args ->
    let rec fill = function
      | (n, a) :: rest when hole a -> (n, piped) :: rest
      | arg :: rest -> arg :: fill rest
      | [] -> []
    in
    desugar { call with form = Call (f, fill args) }
  | _ -> desugared x

and desugared x =
  let x = Syntax.map desugar x in
  match x.form with
  | Interpolate pieces | Path pieces ->
    without_placeholders pieces;
    x
  | Pipe (piped, { form = Tap (tap, args); _ }) ->
    { x with form = Tap (tap, (None, piped) :: args) }
  | Call (f, args) when List.exists (fun (_, a) -> hole a) args ->
    let count, args =
      List.fold_left_map
        (fun count (n, a) ->
           if hole a
           then
             count + 1, (n, { a with form = Name (Bare, "_" ^ string_of_int (count + 1)) })
           else count, (n, a))
        0
        args
    in
    let params = List.init count (fun i -> "_" ^ string_of_int (i + 1)) in
    { x with form = Lambda (params, { x with form = Call (f, args) }) }
  | _ -> x
;;

let declaration = function
  | Syntax.Let (n, None, x) ->
    (match desugar x with
     | { form = Lambda (ps, body); _ } ->
       Syntax.Let
         ( n
         , Some
             (List.map (fun name -> { Syntax.name; annotation = None; pack = false }) ps)
         , body )
     | x -> Syntax.Let (n, None, x))
  | Syntax.Let (n, ps, x) -> Syntax.Let (n, ps, desugar x)
  | Evaluate x -> Evaluate (desugar x)
  | d -> d
;;

let complete = function
  | NAME _
  | QUOTED _
  | INT _
  | FLOAT _
  | STRING _
  | TEMPLATE_END
  | PATH _
  | DATE _
  | TIME _
  | REGEX _
  | TRUE
  | FALSE
  | NONE
  | RB
  | RC
  | RP
  | QUESTION -> true
  | _ -> false
;;

let unexpected ~slot text =
  if slot
  then
    ( Diagnostic.Bad_interpolation
    , "Unexpected " ^ text ^ ". A string slot holds one expression" )
  else Diagnostic.Syntax_error, "Unexpected " ^ text
;;

let parsed comment source =
  let rec read () =
    match Lexer.next source with
    | COMMENT text, start, _ ->
      comment { Syntax.line = start.pos_lnum; text };
      read ()
    | token -> token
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
      | (END | SEMI | RP | RB | RC | SLOT_END _) when depth = 0 -> false
      | LP | LB | LC | SLOT -> scan (depth + 1)
      | RP | RB | RC | SLOT_END _ -> scan (depth - 1)
      | _ -> scan depth
    in
    let found = scan 0 in
    pending := List.rev_append !seen !pending;
    found
  in
  let assertion_ahead first =
    let ((following, _, _) as second) = pop () in
    pending := second :: !pending;
    first = NAME "assert" && following = LP
  in
  let rec next (lexbuf : Lexing.lexbuf) =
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
      | (`Group | `Arguments | `Slot) :: _ -> true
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
      let assertion = assertion_ahead following in
      pending := token :: !pending;
      let block =
        match following with
        | SET -> true
        | NAME _ when assertion -> true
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
    | SLOT ->
      brackets := `Slot :: !brackets;
      deliver t
    | RP | RB | RC | SLOT_END _ ->
      (brackets
       := match !brackets with
          | _ :: rest -> rest
          | [] -> []);
      deliver t
    | t -> deliver t
  in
  let positions = Lexing.from_string "" in
  try Parser.program next positions with
  | Parser.Error ->
    let span = positions.lex_start_p, positions.lex_curr_p in
    let slot =
      match !previous with
      | SLOT_END _ -> true
      | _ -> List.mem `Slot !brackets
    in
    (match Lexer.text source span with
     | "" -> Diagnostic.fail ~span Incomplete_input "Unfinished expression"
     | text ->
       let code, message = unexpected ~slot text in
       Diagnostic.fail ~span code message)
  | Diagnostic.Error ({ span = None; _ } as d) ->
    raise (Diagnostic.Error { d with span = Some (Lexer.span source) })
;;

let read ?file source =
  List.map
    (fun (i : Syntax.item) -> { i with declaration = declaration i.declaration })
    (parsed ignore (Lexer.create ?file source))
;;

let read_surface ?file source =
  let comments = ref [] in
  let items = parsed (fun c -> comments := c :: !comments) (Lexer.create ?file source) in
  items, List.rev !comments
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
