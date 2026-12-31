type answer = string

let float_answer text =
  if Option.is_some (int_of_string_opt text) then None else float_of_string_opt text
;;

let agree ~bound column expected actual =
  String.equal expected actual
  ||
  match float_answer expected, float_answer actual with
  | Some a, Some b ->
    a = b || Float.abs (a -. b) <= bound (List.filter_map Columns.number column)
  | _ -> false
;;
