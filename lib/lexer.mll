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
 | '`' { quoted (Buffer.create 16) lexbuf }
 | number as n { INT (digits n) }
 | number ('.' number exponent? | exponent) as n { FLOAT (digits n) }
 | '"' (([^'"' '\\' '\n'] | '\\' [^'\n'])* as s) '"'
   { match Scanf.unescaped s with
     | text -> STRING text
     | exception Scanf.Scan_failure _ ->
       Diagnostic.fail Syntax_error "This string has an unknown escape; write \\\\ for a backslash" }
 | 'd' '"' ([^'"' '\n']* as s) '"' { DATE s }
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
and quoted buffer = parse
 | "``" { Buffer.add_char buffer '`'; quoted buffer lexbuf }
 | '`' { QUOTED (Buffer.contents buffer) }
 | [^'`' '\n' '\r']+ as s { Buffer.add_string buffer s; quoted buffer lexbuf }
 | eof | '\n' | '\r' { Diagnostic.fail Syntax_error "Unterminated quoted identifier" }
