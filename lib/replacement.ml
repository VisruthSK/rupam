module C = Program

type piece =
  | Fixed of string
  | Group of string

type t =
  { pattern : Regex.t
  ; fields : (C.id * string) list
  ; body : C.expr
  ; pieces : piece list option
  }

let rec pieces_of fields (e : C.expr) =
  match e.node with
  | Constant (Text s) -> Some [ Fixed s ]
  | Variable id ->
    List.find_map
      (fun ((field : C.id), name) ->
         if field.stamp = id.stamp then Some [ Group name ] else None)
      fields
  | Coalesce (({ node = Variable _; _ } as group), { node = Constant (Text ""); _ }) ->
    pieces_of fields group
  | Text parts ->
    List.fold_right
      (fun part rest ->
         let piece =
           match (part : _ C.part) with
           | Fixed s -> Some [ Fixed s ]
           | Shown (x, None) -> pieces_of fields x
           | Shown (_, Some _) -> None
         in
         match piece, rest with
         | Some piece, Some rest -> Some (piece @ rest)
         | _ -> None)
      parts
      (Some [])
  | _ -> None
;;

let v pattern ids body =
  let names =
    Regex.whole_match :: List.map (fun (g : Regex.group) -> g.name) (Regex.groups pattern)
  in
  let fields =
    if ids = []
    then []
    else List.combine ids names |> List.filter (fun (id, _) -> C.mentions [ id ] body)
  in
  { pattern; fields; body; pieces = pieces_of fields body }
;;

let pieces r = r.pieces
let body r = r.body
let fields r = r.fields
let whole r = List.exists (fun (_, name) -> name = Regex.whole_match) r.fields

let captured r =
  (if whole r then [ Regex.whole_match ] else [])
  @ List.map (fun (g : Regex.group) -> g.name) (Regex.groups r.pattern)
;;

let capture r dialect = Regex.capture dialect ~whole:(whole r) r.pattern

let around r dialect ~before ~after =
  Printf.sprintf {|\A%s(?:%s)%s\z|} before (capture r dialect) after
;;

let pattern r = r.pattern
let computed r = { r with pieces = None }
