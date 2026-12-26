type answer = float option

let present column = List.filter_map (Option.map float_of_string) column

let constant = function
  | [] -> true
  | x :: rest -> List.for_all (Float.equal x) rest
;;

let agree ~bound column expected actual =
  match expected, actual with
  | None, None -> true
  | Some a, Some b ->
    let xs = present column in
    Float.equal a b || a = b || ((not (constant xs)) && Float.abs (a -. b) <= bound xs)
  | None, Some _ | Some _, None -> false
;;
