{
open Parser
let keyword = function
  | "let" -> Diagnostic.fail Syntax_error "Rupam has no `let`. Bind with name := value"
  | "import" -> IMPORT | "match" -> MATCH | "type" -> TYPE | "in" -> IN | "fn" -> FN | "if" -> IF | "else" -> ELSE
  | "set" -> SET | "end" -> LAST | "as" -> AS | "contract" -> CONTRACT
  | "and" -> AND | "or" -> OR | "not" -> NOT
  | "TRUE" -> TRUE | "FALSE" -> FALSE | "None" -> NONE | s -> NAME s
let digits s = String.concat "" (String.split_on_char '_' s)
let edge : char option -> Syntax.edge = function
  | Some '<' -> { closed = false; marked = false }
  | Some _ -> { closed = true; marked = true }
  | None -> { closed = true; marked = false }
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
 | id as s { if Identifier.valid s then keyword s else Diagnostic.fail Syntax_error "Invalid Unicode identifier" }
 | '`' { quoted (Buffer.create 16) lexbuf }
 | number as n { INT (digits n) }
 | number ('.' number exponent? | exponent) as n { FLOAT (digits n) }
 | '"' (([^'"' '\\' '\n'] | '\\' [^'\n'])* as s) '"' { STRING (Scanf.unescaped s) }
 | 'd' '"' ([^'"' '\n']* as s) '"' { DATE s }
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
and quoted buffer = parse
 | "``" { Buffer.add_char buffer '`'; quoted buffer lexbuf }
 | '`' { QUOTED (Buffer.contents buffer) }
 | [^'`' '\n' '\r']+ as s { Buffer.add_string buffer s; quoted buffer lexbuf }
 | eof | '\n' | '\r' { Diagnostic.fail Syntax_error "Unterminated quoted identifier" }
