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

let valid s =
  let rec scan i =
    if i = String.length s
    then i > 0
    else (
      let decoded = String.get_utf_8_uchar s i in
      let u = Uchar.utf_decode_uchar decoded in
      Uchar.utf_decode_is_valid decoded
      && (Uchar.to_int u = 95
          || (if i = 0 then Uucp.Id.is_xid_start else Uucp.Id.is_xid_continue) u)
      && scan (i + Uchar.utf_decode_length decoded))
  in
  scan 0
;;

let backtick name = "`" ^ String.concat "``" (String.split_on_char '`' name) ^ "`"
let after_dot name = if valid name then name else backtick name

let quote name =
  if valid name && not (Hashtbl.mem keywords name) then name else backtick name
;;
