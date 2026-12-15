{
open Parser
let keyword : Identifier.keyword -> token = Identifier.(function
  | Let -> Diagnostic.fail Syntax_error "Rupam has no `let`. Bind with name := value"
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

type kind = Text | Path

type literal =
  { kind : kind
  ; chars : Buffer.t
  ; written : Buffer.t
  ; mutable pieces : Syntax.piece list
  ; mutable backslash : bool
  }

let literal kind =
  { kind; chars = Buffer.create 16; written = Buffer.create 16; pieces = []; backslash = false }

let flush s =
  if Buffer.length s.chars > 0 then (
    s.pieces <- Syntax.Text_piece (Buffer.contents s.chars) :: s.pieces;
    Buffer.clear s.chars)

let add s text written =
  Buffer.add_string s.chars text;
  if s.kind = Path then Buffer.add_string s.written written

let separator s rest =
  s.backslash <- true;
  add s "/" ("/" ^ rest)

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

let finish s =
  flush s;
  match s.kind, List.rev s.pieces with
  | Path, _ when s.backslash ->
    Diagnostic.fail
      Syntax_error
      ("A path separates directories with /, not \\. Write p\"" ^ Buffer.contents s.written ^ "\"")
  | Path, pieces -> PATH pieces
  | Text, [] -> STRING ""
  | Text, [ Text_piece text ] -> STRING text
  | Text, pieces -> TEMPLATE pieces
}
let digit = ['0'-'9']
let number = digit ('_'? digit)*
let exponent = ['e' 'E'] ['+' '-']? number
let start = ['a'-'z' 'A'-'Z' '_' '\128'-'\255']
let id = start (start | digit)*
rule token = parse
 | [' ' '\t']+ { token lexbuf }
 | '#' ([^'\n' '\r']* as text) { COMMENT text }
 | "\r\n" | '\n' | '\r' { Lexing.new_line lexbuf; END }
 | id as s { if Identifier.valid s then word s else Diagnostic.fail Syntax_error "Invalid Unicode identifier" }
 | '`' { spanning (quoted (Buffer.create 16)) lexbuf }
 | number as n { INT (digits n) }
 | number ('.' number exponent? | exponent) as n { FLOAT (digits n) }
 | '"' { spanning (string (literal Text)) lexbuf }
 | 'p' '"' { spanning (string (literal Path)) lexbuf }
 | 'd' '"' ([^'"' '\n']* as s) '"' { DATE s }
 | 't' '"' ([^'"' '\n']* as s) '"' { TIME s }
 | 'r' '"' ([^'"' '\n']* as s) '"' { REGEX s }
 | '|' { BAR } | '?' { QUESTION } | '@' { AT }
 | '[' { LB } | ']' { RB } | '{' { LC } | '}' { RC }
 | '(' { LP } | ')' { RP } | ',' { COMMA } | '.' { DOT } | ';' { SEMI }
 | (['=' '<'] as low) ".." (['=' '<'] as high) { RANGE (edge (Some low), edge (Some high)) }
 | (['=' '<'] as low) ".." { RANGE (edge (Some low), edge None) }
 | ".." (['=' '<'] as high) { RANGE (edge None, edge (Some high)) }
 | ".." { DOTDOT } | "->" { TYPEARROW }
 | '!' (id as name) { TAP name }
 | "~=" | "\xe2\x89\x88" { APPROX } | "==" { EQUAL } | "!=" { NE } | ">=" { GE } | "<=" { LE } | '=' { EQ }
 | '>' { GT } | '<' { LT } | "=>" { ARROW } | "|>" { PIPE }
 | "??" { FALLBACK } | "match?" { MATCH_PRESENT }
 | '+' { PLUS } | '-' { MINUS } | '*' { TIMES } | '/' { DIV } | '%' { MOD }
 | ":=" { WALRUS } | ':' { COLON } | '$' { DOLLAR } | '^' { CARET } | '~' { TILDE }
 | eof { EOF } | _ as c { Diagnostic.fail Syntax_error (Printf.sprintf "Unexpected character %C" c) }
and string s = parse
 | '"' { finish s }
 | '\\' (['"' '{' '}'] as c) { add s (String.make 1 c) (Printf.sprintf "\\%c" c); string s lexbuf }
 | '\\' (['\\' '\'' 'n' 't' 'r'] as c)
   { (match s.kind with
      | Text -> add s (escaped c) ""
      | Path -> separator s (if c = '\\' then "" else String.make 1 c));
     string s lexbuf }
 | "\\u{" (['0'-'9' 'a'-'f' 'A'-'F']* as hex) '}'
   { (match s.kind with
      | Text -> add s (code_point hex) ""
      | Path -> separator s ("u{" ^ hex ^ "}"));
     string s lexbuf }
 | '\\'
   { (match s.kind with
      | Text ->
        Diagnostic.fail
          Syntax_error
          "This string has an unknown escape. A string takes \\\\, \\\", \\', \\n, \\t, \\r, \\{, \\} and \\u{hex}"
      | Path -> separator s "");
     string s lexbuf }
 | '{'
   { let start = Lexing.lexeme_start_p lexbuf in
     let source, format = hole 0 (Buffer.create 16) lexbuf in
     flush s;
     s.pieces <- Hole { at = (start, Lexing.lexeme_end_p lexbuf); source; spec = format } :: s.pieces;
     if s.kind = Path then
       Buffer.add_string s.written
         ("{" ^ source ^ Option.fold ~none:"" ~some:(fun (_, f) -> "::" ^ f) format ^ "}");
     string s lexbuf }
 | '}' { Diagnostic.fail Bad_interpolation "Unmatched } in a string; write \\} for a literal brace" }
 | '\n' | '\r' | eof { Diagnostic.fail Syntax_error "This string is not closed before the end of the line" }
 | [^ '"' '\\' '{' '}' '\n' '\r']+ as text { add s text text; string s lexbuf }
and hole depth buffer = parse
 | "::" { if depth = 0 then
            Buffer.contents buffer, Some (hole_format (Lexing.lexeme_end_p lexbuf) lexbuf)
          else (Buffer.add_string buffer "::"; hole depth buffer lexbuf) }
 | '`' { Buffer.add_char buffer '`'; hole_identifier depth buffer lexbuf }
 | '{' { Buffer.add_char buffer '{'; hole (depth + 1) buffer lexbuf }
 | '}'
   { if depth = 0 then Buffer.contents buffer, None
     else (Buffer.add_char buffer '}'; hole (depth - 1) buffer lexbuf) }
 | '"' | '\n' | '\r' | eof { Diagnostic.fail Bad_interpolation "Unclosed { in a string" }
 | _ as c { Buffer.add_char buffer c; hole depth buffer lexbuf }
and hole_identifier depth buffer = parse
 | "``" { Buffer.add_string buffer "``"; hole_identifier depth buffer lexbuf }
 | '`' { Buffer.add_char buffer '`'; hole depth buffer lexbuf }
 | '"' | '\n' | '\r' | eof { Diagnostic.fail Bad_interpolation "Unclosed quoted identifier in a string slot" }
 | _ as c { Buffer.add_char buffer c; hole_identifier depth buffer lexbuf }
and hole_format start = parse
 | ([^ '"' '\n' '\r' '{' '}']* as spec) '}'
   { let stop = { start with Lexing.pos_cnum = start.pos_cnum + String.length spec } in
     (start, stop), spec }
 | "" { Diagnostic.fail Bad_interpolation "Unclosed format in a string slot" }
and quoted buffer = parse
 | "``" { Buffer.add_char buffer '`'; quoted buffer lexbuf }
 | '`' { QUOTED (Buffer.contents buffer) }
 | [^'`' '\n' '\r']+ as s { Buffer.add_string buffer s; quoted buffer lexbuf }
 | eof | '\n' | '\r' { Diagnostic.fail Syntax_error "Unterminated quoted identifier" }
