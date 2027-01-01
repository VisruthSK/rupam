let spellings =
  [ Unicode.normal; (fun name -> Unicode.normal (Unicode.without_hidden name)) ]
;;

let resolve columns written =
  let rec matching = function
    | [] -> Ok written
    | spelling :: rest ->
      let sought = spelling written in
      (match
         List.filter (fun column -> String.equal (spelling column) sought) columns
       with
       | [] -> matching rest
       | [ column ] -> Ok column
       | several -> Error several)
  in
  if
    List.mem written columns
    || (Unicode.ascii written && List.for_all Unicode.ascii columns)
  then Ok written
  else matching spellings
;;
