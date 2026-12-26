type cell = string option
type t = cell list list

type kind =
  | Float
  | Int
  | Bool
  | String
  | Date
  | Time

let kinds = [ Float; Int; Bool; String; Date; Time ]

let kind_name = function
  | Float -> "Float"
  | Int -> "Int"
  | Bool -> "Bool"
  | String -> "String"
  | Date -> "Date"
  | Time -> "Time"
;;

let values kind =
  None
  :: List.map
       Option.some
       (match kind with
        | Float -> [ "-1"; "0"; "1"; "2.5"; "0.1" ]
        | Int -> [ "-1"; "0"; "1"; "3" ]
        | Bool -> [ "true"; "false" ]
        | String -> [ "b"; "a"; "A"; "é" ]
        | Date -> [ "1970-01-01"; "1969-12-31"; "2024-02-29" ]
        | Time -> [ "00:00:00"; "23:59:59"; "12:30:00" ])
;;

let number = function
  | Some "true" -> Some 1.
  | Some "false" -> Some 0.
  | cell -> Option.bind cell float_of_string_opt
;;

let extended values columns =
  List.concat_map (fun column -> List.map (fun v -> column @ [ v ]) values) columns
;;

let up_to length values =
  let rec grow length columns =
    if length = 0
    then []
    else (
      let columns = extended values columns in
      columns @ grow (length - 1) columns)
  in
  grow length [ [] ]
;;

let count = List.length
let rows columns = List.fold_left (fun total c -> total + List.length c) 0 columns

let csv columns =
  let text = Buffer.create 65536 in
  Buffer.add_string text "case,row,x,reversed\n";
  let row = ref 0 in
  List.iteri
    (fun case column ->
       List.iter2
         (fun cell opposite ->
            incr row;
            Printf.bprintf
              text
              "%d,%d,%s,%s\n"
              (case + 1)
              !row
              (Option.value cell ~default:"")
              (Option.value opposite ~default:""))
         column
         (List.rev column))
    columns;
  Buffer.contents text
;;
