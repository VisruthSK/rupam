{
open Parser
let keyword : Identifier.keyword -> token = Identifier.(function
  | Let -> Diagnostic.fail Syntax_error "`let` cannot start a definition. Write `name := value` without it"
  | Import -> IMPORT | Match -> MATCH | Type -> TYPE | In -> IN | Fn -> FN | If -> IF | Else -> ELSE
  | Set -> SET | End -> LAST | As -> AS | Contract -> CONTRACT
  | And -> AND | Or -> OR | Not -> NOT
  | True_literal -> TRUE | False_literal -> FALSE | None_literal -> NONE)
let word s = Option.fold ~none:(NAME s) ~some:keyword (Identifier.keyword s)
let digits s = String.concat "" (String.split_on_char '_' s)
let edge : char option -> Syntax.edge = function
  | Some '<' -> { closed = false; marked = false }
  | Some _ -> { closed = true; marked = true }
  | None -> { closed = true; marked = false }

type positioned = token * Lexing.position * Lexing.position

type context =
  { tokens : positioned Queue.t
  ; enclosing : Syntax.span option
  }

type names = (string, string * bool) Hashtbl.t

type t =
  { lexbuf : Lexing.lexbuf
  ; context : context
  ; names : names option
  }

type kind = Text | Path

type literal =
  { kind : kind
  ; opening : Lexing.position
  ; body : Lexing.position
  ; context : context
  ; parts : positioned Queue.t
  ; chars : Buffer.t
  ; mutable since : Lexing.position
  ; mutable backslash : bool
  }

let literal kind context (lexbuf : Lexing.lexbuf) =
  { kind
  ; opening = lexbuf.lex_start_p
  ; body = lexbuf.lex_curr_p
  ; context
  ; parts = Queue.create ()
  ; chars = Buffer.create 16
  ; since = lexbuf.lex_curr_p
  ; backslash = false
  }

let slice (lexbuf : Lexing.lexbuf) (first : Lexing.position) (last : Lexing.position) =
  Bytes.sub_string lexbuf.lex_buffer first.pos_cnum (last.pos_cnum - first.pos_cnum)

let advanced (p : Lexing.position) offset = { p with pos_cnum = p.pos_cnum + offset }

let reject (start : Lexing.position) offset u message =
  let first = advanced start offset in
  let last = advanced first (Uchar.utf_8_byte_length u) in
  Diagnostic.fail ~span:(first, last) Syntax_error (Unicode.described u ^ message)

let visible ~fix start text =
  match Unicode.first Unicode.hidden text with
  | None -> text
  | Some (offset, u) ->
    reject start offset u (" does not show. " ^ fix u)

let escape_it u = Printf.sprintf "Write \\u{%x}" (Uchar.to_int u)
let delete_it _ = "Delete it"

let power written =
  let base = Buffer.create 8 and exponent = Buffer.create 4 in
  Unicode.fold
    (fun () _ u ->
       if Unicode.superscript_digit u then Buffer.add_char exponent (Unicode.superscript u)
       else Buffer.add_utf_8_uchar base u)
    ()
    written;
  Buffer.contents base ^ "^" ^ Buffer.contents exponent

let name start written =
  if Unicode.ascii written then written
  else (
    let suggestion =
      match Unicode.plain_name written with
      | Some plain when plain <> written -> ". Write " ^ plain
      | Some _ | None -> ""
    in
    match Unicode.flaw written with
    | None -> Unicode.normal written
    | Some (offset, u, flaw) ->
      (match flaw, Unicode.plain u with
       | _, Some " " -> reject start offset u " is not an ordinary space. Write a space"
       | _, Some plain -> reject start offset u (" is not part of the language. Write " ^ plain)
       | Hidden, None -> reject start offset u " does not show. Delete it"
       | Superscript, None when offset > 0 ->
         reject start offset u (" is not allowed in a name. For a power, write " ^ power written)
       | (Superscript | Compatibility | Not_in_names), None ->
         reject start offset u (" is not allowed in a name" ^ suggestion)))

let differing a b =
  let characters text = List.rev (Unicode.fold (fun seen _ u -> u :: seen) [] text) in
  let rec first = function
    | x :: xs, y :: ys -> if Uchar.equal x y then first (xs, ys) else Some (x, y)
    | _ -> None
  in
  first (characters a, characters b)

let look_alike span name other =
  let characters =
    match differing name other with
    | Some (x, y) -> ": " ^ Unicode.described x ^ " and " ^ Unicode.described y
    | None -> ""
  in
  Diagnostic.fail
    ~span
    Ambiguous_name
    (Printf.sprintf
       "%s and %s look the same but are different names%s. Use one spelling"
       (Identifier.backtick name)
       (Identifier.backtick other)
       characters)

let distinguish names span ~quoted name =
  let skeleton = Unicode.skeleton name in
  let known = Hashtbl.find_all names skeleton in
  Option.iter
    (fun (other, _) -> look_alike span name other)
    (List.find_opt
       (fun (other, other_quoted) ->
          other <> name
          && not (quoted && other_quoted)
          && not (Unicode.ascii name && Unicode.ascii other))
       known);
  if not (List.mem (name, quoted) known) then Hashtbl.add names skeleton (name, quoted)

let flush s finish =
  if Buffer.length s.chars > 0 then (
    Queue.add (PIECE (Buffer.contents s.chars), s.since, finish) s.parts;
    Buffer.clear s.chars)

let add s text = Buffer.add_string s.chars text

let escaped = function
  | 'n' -> "\n"
  | 't' -> "\t"
  | 'r' -> "\r"
  | c -> String.make 1 c

let code_point hex =
  match int_of_string_opt ("0x" ^ hex) with
  | Some c when hex <> "" && String.length hex <= 6 && Uchar.is_valid c ->
    let b = Buffer.create 4 in
    Buffer.add_utf_8_uchar b (Uchar.of_int c);
    Buffer.contents b
  | _ -> Diagnostic.fail Syntax_error ("\\u{" ^ hex ^ "} is not a Unicode scalar value")

let spanning rule lexbuf =
  let start = lexbuf.Lexing.lex_start_p in
  let token = rule lexbuf in
  lexbuf.lex_start_p <- start;
  token

let opened token (start : Lexing.position) finish =
  match token with
  | DOT | TEMPLATE -> { start with pos_cnum = start.pos_cnum + 1 }
  | PATH_TEMPLATE -> { start with pos_cnum = start.pos_cnum + 2 }
  | _ -> finish

let with_slashes path =
  let fixed = Buffer.create (String.length path) in
  let rec copy = function
    | '\\' :: (('"' | '{' | '}') as c) :: rest ->
      Buffer.add_char fixed '\\';
      Buffer.add_char fixed c;
      copy rest
    | '\\' :: '\\' :: rest | '\\' :: rest ->
      Buffer.add_char fixed '/';
      copy rest
    | c :: rest ->
      Buffer.add_char fixed c;
      copy rest
    | [] -> Buffer.contents fixed
  in
  copy (List.of_seq (String.to_seq path))

let unclosed span = Diagnostic.fail ~span Bad_interpolation "Unclosed { in a string"

let finish s (lexbuf : Lexing.lexbuf) =
  let closing = lexbuf.lex_start_p in
  lexbuf.lex_start_p <- s.opening;
  if s.backslash then
    Diagnostic.fail
      Syntax_error
      ("A path separates directories with /, not \\. Write p\""
       ^ with_slashes (slice lexbuf s.body closing)
       ^ "\"");
  if Queue.is_empty s.parts then (
    match s.kind with
    | Text -> STRING (Buffer.contents s.chars)
    | Path -> PATH (Buffer.contents s.chars))
  else (
    flush s closing;
    Queue.transfer s.parts s.context.tokens;
    Queue.add (TEMPLATE_END, closing, lexbuf.lex_curr_p) s.context.tokens;
    match s.kind with
    | Text -> TEMPLATE
    | Path -> PATH_TEMPLATE)
}
let digit = ['0'-'9']
let number = digit ('_'? digit)*
let exponent = ['e' 'E'] ['+' '-']? number
let rest = ['\x80'-'\xbf']
let wide =
  '\xc2' (rest # '\xac')
  | '\xc3' (rest # '\x97')
  | ['\xc4'-'\xdf'] rest
  | "\xe2\x86" (rest # '\x92')
  | "\xe2\x88" (rest # ['\x88' '\x89' '\xa7' '\xa8'])
  | "\xe2\x89" (rest # ['\x88' '\xa0' '\xa4' '\xa5'])
  | '\xe2' (rest # ['\x86' '\x88' '\x89']) rest
  | (['\xe0'-'\xef'] # '\xe2') rest rest
  | ['\xf0'-'\xf4'] rest rest rest
let start = ['a'-'z' 'A'-'Z' '_'] | wide
let id = start (start | digit)*
rule token context = parse
 | [' ' '\t']+ { token context lexbuf }
 | '#' ([^'\n' '\r']* as text) { COMMENT (visible ~fix:delete_it (advanced lexbuf.lex_start_p 1) text) }
 | "\r\n" | '\n' | '\r' { Lexing.new_line lexbuf; END }
 | id as s { word (name lexbuf.lex_start_p s) }
 | '`' { spanning (quoted (Buffer.create 16)) lexbuf }
 | '.' ([' ' '\t']* as gap) (id as s)
   { let first = advanced lexbuf.lex_start_p (1 + String.length gap) in
     Queue.add (NAME (name first s), first, lexbuf.lex_curr_p) context.tokens;
     DOT }
 | number as n { INT (digits n) }
 | number ('.' number exponent? | exponent) as n { FLOAT (digits n) }
 | '"' { string (literal Text context lexbuf) lexbuf }
 | 'p' '"' { string (literal Path context lexbuf) lexbuf }
 | 'd' '"' ([^'"' '\n']* as s) '"' { DATE s }
 | 't' '"' ([^'"' '\n']* as s) '"' { TIME s }
 | 'r' '"' ([^'"' '\n']* as s) '"' { REGEX (visible ~fix:delete_it (advanced lexbuf.lex_start_p 2) s) }
 | '|' { BAR } | '?' { QUESTION } | '@' { AT }
 | '[' { LB } | ']' { RB } | '{' { LC } | '}' { RC }
 | '(' { LP } | ')' { RP } | ',' { COMMA } | '.' { DOT } | ';' { SEMI }
 | (['=' '<'] as low) ".." (['=' '<'] as high) { RANGE (edge (Some low), edge (Some high)) }
 | (['=' '<'] as low) ".." { RANGE (edge (Some low), edge None) }
 | ".." (['=' '<'] as high) { RANGE (edge None, edge (Some high)) }
 | "..." { ELLIPSIS } | ".." { DOTDOT } | "->" | "→" { TYPEARROW }
 | '!' (id as tap) { TAP (name (advanced lexbuf.lex_start_p 1) tap) }
 | "∈" { IN } | "¬" { NOT } | "∧" { AND } | "∨" { OR }
 | "∉" { Queue.add (IN, lexbuf.lex_start_p, lexbuf.lex_curr_p) context.tokens; NOT }
 | "~=" | "≈" { APPROX } | "==" { EQUAL } | "!=" | "≠" { NE } | ">=" | "≥" { GE } | "<=" | "≤" { LE } | '=' { EQ }
 | '>' { GT } | '<' { LT } | "=>" { ARROW } | "|>" { PIPE }
 | "??" { FALLBACK } | "match?" { MATCH_PRESENT }
 | '+' { PLUS } | '-' { MINUS } | '*' | "×" { TIMES } | '/' { DIV } | '%' { MOD }
 | ":=" { WALRUS } | "::" { COLONS } | ':' { COLON } | '$' { DOLLAR } | '^' { CARET } | '~' { TILDE }
 | eof { EOF } | _ as c { Diagnostic.fail Syntax_error (Printf.sprintf "Unexpected character %C" c) }
and string s = parse
 | '"' { finish s lexbuf }
 | '\\' (['"' '{' '}'] as c) { add s (String.make 1 c); string s lexbuf }
 | '\\' (['\\' '\'' 'n' 't' 'r'] as c)
   { (match s.kind with
      | Text -> add s (escaped c)
      | Path -> s.backslash <- true);
     string s lexbuf }
 | "\\u{" (['0'-'9' 'a'-'f' 'A'-'F']* as hex) '}'
   { (match s.kind with
      | Text -> add s (code_point hex)
      | Path -> s.backslash <- true);
     string s lexbuf }
 | '\\'
   { (match s.kind with
      | Text ->
        Diagnostic.fail
          Syntax_error
          "This string has an unknown escape. A string takes \\\\, \\\", \\', \\n, \\t, \\r, \\{, \\} and \\u{hex}"
      | Path -> s.backslash <- true);
     string s lexbuf }
 | '{'
   { let opening = lexbuf.lex_start_p and first = lexbuf.lex_curr_p in
     flush s opening;
     let add token start finish = Queue.add (token, start, finish) s.parts in
     add SLOT opening first;
     let context = { tokens = Queue.create (); enclosing = Some (opening, first) } in
     let release = Option.iter (fun (start, finish) -> add EQ start finish) in
     let close written =
       add (SLOT_END written) lexbuf.lex_start_p lexbuf.lex_curr_p in
     let rec read braces enclosed equals =
       let token = token context lexbuf in
       let start = lexbuf.lex_start_p and finish = lexbuf.lex_curr_p in
       match token with
       | RC when braces = 0 ->
         let written = slice lexbuf first start in
         Option.iter (fun (start, finish) -> add (ECHO (String.trim written)) start finish) equals;
         close written
       | COLONS when enclosed = 0 ->
         release equals;
         let written = slice lexbuf first start in
         let spec = hole_format (opening, first) lexbuf in
         add (FORMAT spec) start lexbuf.lex_start_p;
         close written
       | EQ ->
         release equals;
         read braces enclosed (Some (start, finish))
       | END | EOF -> unclosed (opening, first)
       | COMMENT _ ->
         Diagnostic.fail Bad_interpolation "A string slot cannot hold a comment"
       | token ->
         release equals;
         add token start (opened token start finish);
         Queue.transfer context.tokens s.parts;
         let deeper, wider =
           match token with
           | LC -> 1, 1
           | RC -> -1, -1
           | LP | LB -> 0, 1
           | RP | RB -> 0, -1
           | _ -> 0, 0
         in
         read (braces + deeper) (enclosed + wider) None
     in
     read 0 0 None;
     s.since <- lexbuf.lex_curr_p;
     string s lexbuf }
 | '}' { Diagnostic.fail Bad_interpolation "Unmatched } in a string; write \\} for a literal brace" }
 | '\n' | '\r' | eof
   { match s.context.enclosing with
     | Some span -> unclosed span
     | None -> Diagnostic.fail Syntax_error "This string is not closed before the end of the line" }
 | [^ '"' '\\' '{' '}' '\n' '\r']+ as text
   { let fix = match s.kind with Text -> escape_it | Path -> delete_it in
     add s (visible ~fix lexbuf.lex_start_p text);
     string s lexbuf }
and hole_format opening = parse
 | [^ '"' '\n' '\r' '{' '}']* as spec
   { let spec = visible ~fix:delete_it lexbuf.lex_start_p spec in
     hole_end opening lexbuf;
     spec }
and hole_end opening = parse
 | '}' { () }
 | "" { Diagnostic.fail ~span:opening Bad_interpolation "Unclosed format in a string slot" }
and quoted buffer = parse
 | "``" { Buffer.add_char buffer '`'; quoted buffer lexbuf }
 | '`' { QUOTED (Buffer.contents buffer) }
 | [^'`' '\n' '\r']+ as s
   { Buffer.add_string buffer (visible ~fix:delete_it lexbuf.lex_start_p s);
     quoted buffer lexbuf }
 | eof | '\n' | '\r' { Diagnostic.fail Syntax_error "Unterminated quoted identifier" }
{
let first_invalid source =
  let rec scan i =
    let decoded = String.get_utf_8_uchar source i in
    if Uchar.utf_decode_is_valid decoded then scan (i + Uchar.utf_decode_length decoded) else i
  in
  scan 0

let locate file source offset =
  let rec scan (p : Lexing.position) i =
    if i = offset then { p with pos_cnum = offset }
    else if source.[i] = '\n' then
      scan { p with pos_lnum = p.pos_lnum + 1; pos_bol = i + 1 } (i + 1)
    else scan p (i + 1)
  in
  scan { pos_fname = file; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 } 0

let byte_order_mark = "\xef\xbb\xbf"

let create ?(file = "") source =
  if not (String.is_valid_utf_8 source) then (
    let offset = first_invalid source in
    let start = locate file source offset in
    Diagnostic.fail
      ~span:(start, { start with pos_cnum = offset + 1 })
      Syntax_error
      (Printf.sprintf "The byte 0x%02X is not valid UTF-8. Save the source as UTF-8" (Char.code source.[offset])));
  let lexbuf = Lexing.from_string source in
  Lexing.set_filename lexbuf file;
  if String.starts_with ~prefix:byte_order_mark source then (
    let skipped = String.length byte_order_mark in
    lexbuf.lex_curr_pos <- skipped;
    lexbuf.lex_start_pos <- skipped;
    lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_cnum = skipped; pos_bol = skipped });
  { lexbuf
  ; context = { tokens = Queue.create (); enclosing = None }
  ; names = (if Unicode.ascii source then None else Some (Hashtbl.create 64))
  }

let next { lexbuf; context; names } =
  let ((token, start, finish) as positioned) =
    match Queue.take_opt context.tokens with
    | Some positioned -> positioned
    | None ->
      let token = token context lexbuf in
      let start = lexbuf.lex_start_p in
      token, start, opened token start lexbuf.lex_curr_p
  in
  Option.iter
    (fun names ->
       match token with
       | NAME name -> distinguish names (start, finish) ~quoted:false name
       | QUOTED name -> distinguish names (start, finish) ~quoted:true name
       | _ -> ())
    names;
  positioned

let span { lexbuf; _ } = lexbuf.lex_start_p, lexbuf.lex_curr_p
let text { lexbuf; _ } (first, last) = slice lexbuf first last

let operators source =
  let lexer = create source in
  let rec read previous found =
    let token, start, finish = next lexer in
    match token, previous, found with
    | EOF, _, _ -> List.rev found
    | IN, NOT, (_, opening, _) :: earlier -> read token (([ NOT; IN ], opening, finish) :: earlier)
    | (IN | NOT | AND | OR | TIMES | LE | GE | NE | APPROX | TYPEARROW), _, _ ->
      read token (([ token ], start, finish) :: found)
    | _ -> read token found
  in
  read EOF []

let keep_operators ~written text =
  if Unicode.ascii written then text
  else (
    let original = operators written and printed = operators text in
    let kinds = List.map (fun (kind, _, _) -> kind) in
    if kinds original <> kinds printed then text
    else (
      let kept = Buffer.create (String.length text) in
      let copy first last = Buffer.add_string kept (String.sub text first (last - first)) in
      let respelled copied (_, (first : Lexing.position), (last : Lexing.position)) (_, (start : Lexing.position), (finish : Lexing.position)) =
        let spelling = String.sub written first.pos_cnum (last.pos_cnum - first.pos_cnum) in
        if Unicode.ascii spelling then copied
        else (
          copy copied start.pos_cnum;
          Buffer.add_string kept spelling;
          if spelling = "¬" && finish.pos_cnum < String.length text && text.[finish.pos_cnum] = ' '
          then finish.pos_cnum + 1
          else finish.pos_cnum)
      in
      let copied = List.fold_left2 respelled 0 original printed in
      copy copied (String.length text);
      Buffer.contents kept))
}
