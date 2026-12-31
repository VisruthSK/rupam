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
  | 0x00A0 | 0x202F | 0x3000 -> Some " "
  | code when code >= 0x2000 && code <= 0x200A -> Some " "
  | code when code >= 0xFF01 && code <= 0xFF5E ->
    (match Char.chr (code - 0xFEE0) with
     | '0' .. '9' | 'A' .. 'Z' | 'a' .. 'z' -> None
     | c -> Some (String.make 1 c))
  | _ -> None
;;
