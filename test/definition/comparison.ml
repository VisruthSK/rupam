type answer = string

let constant = function
  | [] -> true
  | x :: rest -> List.for_all (Float.equal x) rest
;;

let float_answer text =
  if Option.is_some (int_of_string_opt text) then None else float_of_string_opt text
;;

let agree ~bound column expected actual =
  String.equal expected actual
  ||
  match float_answer expected, float_answer actual with
  | Some a, Some b ->
    let xs = List.filter_map (fun cell -> Option.bind cell float_of_string_opt) column in
    a = b || ((not (constant xs)) && Float.abs (a -. b) <= bound xs)
  | _ -> false
;;
