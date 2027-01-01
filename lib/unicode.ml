type flaw =
  | Hidden
  | Superscript
  | Compatibility
  | Not_in_names

let ascii = String.for_all (fun c -> Char.code c < 0x80)

let fold f initial text =
  let rec go state i =
    if i >= String.length text
    then state
    else (
      let decoded = String.get_utf_8_uchar text i in
      go (f state i (Uchar.utf_decode_uchar decoded)) (i + Uchar.utf_decode_length decoded))
  in
  go initial 0
;;

let hidden u =
  match Uchar.to_int u with
  | 0x09 -> false
  | 0x00AD | 0x061C | 0x200B | 0x200E | 0x200F | 0x2060 | 0xFEFF | 0xE0001 -> true
  | code ->
    code < 0x20
    || (code >= 0x7F && code <= 0x9F)
    || (code >= 0x2028 && code <= 0x202E)
    || (code >= 0x2066 && code <= 0x2069)
    || (code >= 0xE0020 && code <= 0xE007F)
;;

let first matches text =
  fold
    (fun found i u ->
       match found with
       | None when matches u -> Some (i, u)
       | _ -> found)
    None
    text
;;

let described u =
  let code = Printf.sprintf "U+%04X" (Uchar.to_int u) in
  match Uucp.Name.name u with
  | "" -> code
  | name -> code ^ " " ^ name
;;

let plain u =
  match Uchar.to_int u with
  | 0x2018 | 0x2019 | 0x201C | 0x201D | 0xFF02 | 0xFF07 -> Some "\""
  | 0x2212 | 0x2013 -> Some "-"
  | 0x00F7 -> Some "/"
  | 0x00A0 | 0x202F | 0x3000 -> Some " "
  | code when code >= 0x2000 && code <= 0x200A -> Some " "
  | code when code >= 0xFF01 && code <= 0xFF5E ->
    (match Char.chr (code - 0xFEE0) with
     | '0' .. '9' | 'A' .. 'Z' | 'a' .. 'z' -> None
     | c -> Some (String.make 1 c))
  | _ -> None
;;

let text u =
  let b = Buffer.create 4 in
  Buffer.add_utf_8_uchar b u;
  Buffer.contents b
;;

let rewritten f written =
  let b = Buffer.create (String.length written) in
  fold (fun () _ u -> Buffer.add_string b (f u)) () written;
  Buffer.contents b
;;

let within ranges u =
  let code = Uchar.to_int u in
  List.exists (fun (first, last) -> first <= code && code <= last) ranges
;;

let digit u = Char.chr ((Uchar.to_int u land 0xF) + Char.code '0')
let subscript_digit = within [ 0x2080, 0x2089 ]
let subscript_letter = within [ 0x1D62, 0x1D6A; 0x2090, 0x209C; 0x2C7C, 0x2C7C ]

let superscript_digit =
  within [ 0x00B2, 0x00B3; 0x00B9, 0x00B9; 0x2070, 0x2070; 0x2074, 0x2079 ]
;;

let superscript u =
  match Uchar.to_int u with
  | 0x00B9 -> '1'
  | _ -> digit u
;;

let nfc = Uunf_string.normalize_utf_8 `NFC
let nfkc = Uunf_string.normalize_utf_8 `NFKC
let invisible u = hidden u || Uucp.Gen.is_default_ignorable u

let merged u =
  match Uchar.to_int u with
  | 0x00B5 -> Uchar.of_int 0x03BC
  | 0x025B -> Uchar.of_int 0x03B5
  | _ -> u
;;

let normal name =
  if ascii name then name else nfc (rewritten (fun u -> text (merged u)) name)
;;

let without_hidden name =
  if ascii name && first hidden name = None
  then name
  else rewritten (fun u -> if invisible u then "" else text u) name
;;

let starts u = Uchar.to_int u = Char.code '_' || Uucp.Id.is_xid_start u
let continues u = starts u || Uucp.Id.is_xid_continue u || subscript_digit u

let flaw_at i u =
  let u = merged u in
  if invisible u
  then Some Hidden
  else if superscript_digit u
  then Some Superscript
  else if subscript_digit u || subscript_letter u
  then if i = 0 then Some Not_in_names else None
  else if not (if i = 0 then starts u else continues u)
  then Some Not_in_names
  else if String.equal (nfkc (text u)) (nfc (text u))
  then None
  else Some Compatibility
;;

let flaw name =
  fold
    (fun found i u ->
       match found with
       | Some _ -> found
       | None -> Option.map (fun flaw -> i, u, flaw) (flaw_at i u))
    None
    name
;;

let valid_name name =
  name <> ""
  && String.is_valid_utf_8 name
  && flaw name = None
  && String.equal (normal name) name
;;

let plain_name name =
  let plain = normal (nfkc (without_hidden name)) in
  if valid_name plain then Some plain else None
;;

let capital name =
  match
    Uucp.Gc.general_category (Uchar.utf_decode_uchar (String.get_utf_8_uchar name 0))
  with
  | `Lu | `Lt -> true
  | _ -> false
;;

let skeleton name =
  let decomposed = Uunf_string.normalize_utf_8 `NFD in
  let mapped u =
    match Confusables.prototype (Uchar.to_int u) with
    | Some prototype -> prototype
    | None -> text u
  in
  decomposed (rewritten mapped (decomposed (without_hidden name)))
;;

let readable name =
  let b = Buffer.create (String.length name) in
  let subscripted =
    fold
      (fun subscripted _ u ->
         let subscript = subscript_digit u in
         if subscript && not subscripted then Buffer.add_char b '_';
         if subscript
         then Buffer.add_char b (digit u)
         else if Uchar.to_int u >= 0x80 && Uucp.Id.is_xid_continue u && not (invisible u)
         then Buffer.add_utf_8_uchar b u
         else (
           match Uchar.to_int u with
           | code when code < 0x80 && (Uucp.Id.is_xid_continue u || code = Char.code '_')
             -> Buffer.add_char b (Char.chr code)
           | _ -> Buffer.add_char b '_');
         subscript)
      false
      name
  in
  ignore (subscripted : bool);
  Buffer.contents b
;;
