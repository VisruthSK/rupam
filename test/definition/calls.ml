type call =
  { name : string
  ; written : left:string -> right:string -> string
  }

let same_name =
  { name = "semi_join on one name"
  ; written =
      (fun ~left ~right ->
        Printf.sprintf
          "%s |> semi_join(%s |> select(k), by = k, missing = skip)"
          left
          right)
  }
;;

let two_names =
  { name = "semi_join on two names"
  ; written =
      (fun ~left ~right ->
        Printf.sprintf
          "%s |> semi_join(%s |> select(key := k), by = (k == key), missing = skip)"
          left
          right)
  }
;;

let all = [ same_name; two_names ]

let wrong =
  [ { name = "semi_join that keeps the other rows"
    ; written =
        (fun ~left ~right ->
          Printf.sprintf
            "%s |> anti_join(%s |> select(k), by = k, missing = skip)"
            left
            right)
    }
  ; { name = "semi_join that repeats a row for each match"
    ; written =
        (fun ~left ~right ->
          Printf.sprintf
            "%s |> inner_join(%s |> select(k), by = k, missing = skip, relationship = \
             many_to_many)"
            left
            right)
    }
  ]
;;

let values = [ None; Some 1; Some 2 ]

let rec up_to length =
  if length = 0
  then [ [] ]
  else
    []
    :: List.concat_map
         (fun rest -> List.map (fun value -> value :: rest) values)
         (up_to (length - 1))
;;

let cases =
  List.concat_map
    (fun left -> List.map (fun right -> left, right) (up_to 3))
    [ []; [ Some 1; None; Some 2; Some 1 ] ]
;;

let csv =
  let rows case side keys =
    List.mapi
      (fun row key ->
         Printf.sprintf
           "%d,%d,%s,%s"
           case
           row
           side
           (Option.fold key ~none:"" ~some:string_of_int))
      keys
  in
  String.concat
    "\n"
    ("case,row,side,k"
     :: List.concat
          (List.mapi
             (fun case (left, right) -> rows case "left" left @ rows case "right" right)
             cases))
  ^ "\n"
;;

let programs ~file call =
  let result case =
    let side name =
      Printf.sprintf "source |> filter(case == %d and side == \"%s\")" case name
    in
    call.written ~left:(side "left") ~right:("(" ^ side "right" ^ ")")
  in
  let program cases =
    Printf.sprintf
      "source := read_csv(%S, schema = {case: Int, row: Int, side: String, k: Int?})\n\
       t := bind_rows(%s) |> select(case, row) |> arrange(case, row)"
      file
      (String.concat ", " (List.map result cases))
  in
  let rec batched cases =
    match List.filteri (fun i _ -> i < 10) cases with
    | [] -> []
    | batch -> program batch :: batched (List.filteri (fun i _ -> i >= 10) cases)
  in
  batched (List.mapi (fun case _ -> case) cases)
;;
