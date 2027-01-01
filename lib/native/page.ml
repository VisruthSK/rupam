type column =
  { name : string
  ; typ : Ground.t
  ; cells : string option array
  }

type ordering =
  | Unordered
  | Ordered of (string * Program.direction) list

type t =
  { columns : column list
  ; offset : int
  ; total : int
  ; ordering : ordering
  ; width : int
  }

type part =
  | Plain
  | Heading
  | Types
  | Missing
  | Index
  | Note

let element (c : column) = Ground.scalar c.typ

let nested (typ : Ground.t) =
  match typ.base with
  | Nested _ | Record _ -> true
  | _ -> false
;;

let rec literal (typ : Ground.t) (value : Arrow_result.value) =
  match value with
  | Missing -> "None"
  | Unsupported -> "?"
  | Bool b -> Display.bool b
  | Int days when Ground.scalar typ = Date ->
    Display.date_literal (Calendar.to_iso (Int64.to_int days))
  | Int seconds when Ground.scalar typ = Time ->
    Display.time_literal (Time_of_day.to_iso (Int64.to_int seconds))
  | Int i -> Int64.to_string i
  | Float f when Ground.scalar typ = Int -> Printf.sprintf "%.0f" f
  | Float f -> Display.float f
  | Text s when Ground.levels typ <> None -> s
  | Text s -> Display.quote s
  | Date d -> Display.date_literal (Calendar.to_iso d)
  | Time t -> Display.time_literal (Time_of_day.to_iso t)
  | List items ->
    let item =
      match typ.base with
      | Nested vector -> Ground.position vector
      | _ -> invalid_arg "A vector in a column of another type"
    in
    "[" ^ String.concat ", " (List.map (literal item) (Array.to_list items)) ^ "]"
  | Record parts ->
    let fields =
      match typ.base with
      | Record { fields; _ } -> fields
      | _ -> invalid_arg "A record in a column of another type"
    in
    if
      Ground.is_optional typ
      && Array.for_all (fun (_, part) -> part = Arrow_result.Missing) parts
    then "None"
    else (
      let field (name, typ) =
        let part = List.assoc name (Array.to_list parts) in
        Identifier.quote name ^ " = " ^ literal (Ground.cell typ) part
      in
      "{" ^ String.concat ", " (List.map field fields) ^ "}")
;;

let format_cell ~digits typ =
  match Ground.scalar typ with
  | Float -> Option.map (fun s -> Display.rounded ~digits (float_of_string s))
  | _ -> Fun.id
;;

let ordering_text = function
  | Unordered -> "unordered"
  | Ordered [] -> "ordered"
  | Ordered keys ->
    let key (name, direction) =
      Identifier.quote name ^ " " ^ Program.direction_name direction
    in
    "ordered by (" ^ String.concat ", " (List.map key keys) ^ ")"
;;

let summary page =
  Printf.sprintf
    "%s × %s, %s"
    (Display.count page.total "row")
    (Display.count page.width "column")
    (ordering_text page.ordering)
;;

let cell t = function
  | None -> None
  | Some text ->
    Some
      (match Ground.scalar t with
       | Bool -> Display.bool (String.lowercase_ascii text = "true")
       | Date -> Option.fold ~none:text ~some:Calendar.to_iso (int_of_string_opt text)
       | Time -> Option.fold ~none:text ~some:Time_of_day.to_iso (int_of_string_opt text)
       | _ -> Display.cell text)
;;

let of_arrow ?columns arrow ~ordering ~offset ~limit fields =
  let names = Arrow_result.names arrow in
  let index name =
    let rec find i = if names.(i) = name then i else find (i + 1) in
    find 0
  in
  let selected = Option.value columns ~default:(Array.to_list names) in
  let cells =
    Arrow_result.cells
      arrow
      ~columns:(Array.of_list (List.map index selected))
      ~offset
      ~limit
  in
  Work.add Cells_fetched (Array.fold_left (fun n c -> n + Array.length c) 0 cells);
  { columns =
      List.mapi
        (fun i name ->
           let typ = List.assoc name fields in
           let cells =
             if nested typ
             then
               Array.mapi
                 (fun row _ ->
                    match
                      literal typ (Arrow_result.value arrow (offset + row) (index name))
                    with
                    | "None" -> None
                    | text -> Some text)
                 cells.(i)
             else Array.map (cell typ) cells.(i)
           in
           { name; typ; cells })
        selected
  ; offset
  ; total = Arrow_result.rows arrow
  ; ordering
  ; width = Array.length names
  }
;;

let width = Display.width

let pad right size text =
  let gap = String.make (max 0 (size - width text)) ' ' in
  if right then gap ^ text else text ^ gap
;;

let lines ?(limit = 100) ~digits page =
  let shown =
    match page.columns with
    | [] -> 0
    | c :: _ -> Array.length c.cells
  in
  let numeric (c : column) = Ground.numeric (element c) in
  let index = string_of_int (page.offset + shown) |> String.length in
  let rec fit first used = function
    | [] -> [], []
    | c :: rest as remaining ->
      let minimum = max (width c.name) (width (Ground.display c.typ) + 2) in
      if (not first) && used + minimum + 2 > limit
      then [], remaining
      else (
        let c =
          match element c with
          | Float -> { c with cells = Array.map (format_cell ~digits c.typ) c.cells }
          | _ -> c
        in
        let size =
          Array.fold_left
            (fun size cell -> max size (width (Option.value cell ~default:"None")))
            minimum
            c.cells
        in
        if (not first) && used + size + 2 > limit
        then [], remaining
        else (
          let visible, hidden = fit false (used + size + 2) rest in
          (c, size) :: visible, hidden))
  in
  let visible, hidden = fit true index page.columns in
  Work.add Cells_formatted (shown * List.length visible);
  let row cells = (Note, String.make index ' ') :: cells in
  let separated parts = List.concat_map (fun p -> [ Plain, "  "; p ]) parts in
  let header =
    row
      (separated
         (List.map (fun (c, size) -> Heading, pad (numeric c) size c.name) visible))
  in
  let types =
    row
      (separated
         (List.map
            (fun (c, size) ->
               Types, pad (numeric c) size ("<" ^ Ground.display c.typ ^ ">"))
            visible))
  in
  let body =
    List.init shown (fun r ->
      (Index, pad true index (string_of_int (page.offset + r + 1)))
      :: separated
           (List.map
              (fun (c, size) ->
                 match c.cells.(r) with
                 | None -> Missing, pad (numeric c) size "None"
                 | Some s -> Plain, pad (numeric c) size s)
              visible))
  in
  let remaining = page.total - page.offset - shown in
  let more =
    (if remaining > 0
     then [ [ Note, Printf.sprintf "… %s more" (Display.count remaining "row") ] ]
     else [])
    @
    match hidden with
    | [] -> []
    | hidden ->
      [ [ ( Note
          , "… and "
            ^ String.concat
                ", "
                (List.map (fun c -> c.name ^ " <" ^ Ground.display c.typ ^ ">") hidden) )
        ]
      ]
  in
  ([ Note, summary page ] :: header :: types :: body) @ more
;;

let plain ~digits page =
  List.map (fun parts -> String.concat "" (List.map snd parts)) (lines ~digits page)
;;
