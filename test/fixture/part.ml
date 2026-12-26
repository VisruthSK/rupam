let select ~part ~parts items = List.filteri (fun i _ -> i mod parts = part - 1) items

let of_arguments items =
  match Sys.argv with
  | [| _ |] -> items
  | [| _; "--part"; part; parts |] ->
    (match int_of_string_opt part, int_of_string_opt parts with
     | Some part, Some parts when 1 <= part && part <= parts ->
       (match select ~part ~parts items with
        | [] -> invalid_arg (Printf.sprintf "Part %d of %d has nothing to run" part parts)
        | selected -> selected)
     | _ -> invalid_arg "--part takes a part and the number of parts")
  | _ -> invalid_arg "The only argument is --part PART PARTS"
;;
