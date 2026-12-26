type cell = string option
type t = cell list list

let floats = [ None; Some "-1"; Some "0"; Some "1"; Some "2.5"; Some "0.1" ]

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
  Buffer.add_string text "case,x\n";
  List.iteri
    (fun case column ->
       List.iter
         (fun cell ->
            Printf.bprintf text "%d,%s\n" (case + 1) (Option.value cell ~default:""))
         column)
    columns;
  Buffer.contents text
;;
