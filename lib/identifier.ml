type keyword =
  | And
  | Or
  | Not
  | True_literal
  | False_literal
  | None_literal
  | In
  | Let
  | Contract
  | As
  | Fn
  | If
  | Else
  | Type
  | Match
  | Import
  | Set
  | End
[@@deriving enumerate]

let spelling = function
  | And -> "and"
  | Or -> "or"
  | Not -> "not"
  | True_literal -> "TRUE"
  | False_literal -> "FALSE"
  | None_literal -> "None"
  | In -> "in"
  | Let -> "let"
  | Contract -> "contract"
  | As -> "as"
  | Fn -> "fn"
  | If -> "if"
  | Else -> "else"
  | Type -> "type"
  | Match -> "match"
  | Import -> "import"
  | Set -> "set"
  | End -> "end"
;;

let keywords =
  Hashtbl.of_seq (Seq.map (fun k -> spelling k, k) (List.to_seq all_of_keyword))
;;

let keyword name = Hashtbl.find_opt keywords name

let plain_ascii name =
  name <> ""
  && (not (name.[0] >= '0' && name.[0] <= '9'))
  && String.for_all
       (function
         | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
         | _ -> false)
       name
;;

let valid name =
  plain_ascii name || ((not (Unicode.ascii name)) && Unicode.valid_name name)
;;

let capitalized name =
  if Char.code name.[0] < 0x80
  then Char.uppercase_ascii name.[0] = name.[0]
  else Unicode.capital name
;;

let backtick name = "`" ^ String.concat "``" (String.split_on_char '`' name) ^ "`"
let after_dot name = if valid name then name else backtick name

let quote name =
  if valid name && not (Hashtbl.mem keywords name) then name else backtick name
;;
