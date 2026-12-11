open Rupam

type shape =
  { width : int
  ; bindings : int
  ; depth : int
  }

type kind =
  | Count
  | Measure
  | Label
  | Flag

let base = { width = 16; bindings = 16; depth = 16 }
let name s = Printf.sprintf "w%d-b%d-d%d" s.width s.bindings s.depth

let kind i =
  match i mod 4 with
  | 0 -> Count
  | 1 -> Measure
  | 2 -> Label
  | _ -> Flag
;;

let column i =
  (match kind i with
   | Count -> "n"
   | Measure -> "x"
   | Label -> "s"
   | Flag -> "b")
  ^ string_of_int i
;;

let indices s = List.init (max 4 s.width) Fun.id
let of_kind s k = List.filter (fun i -> kind i = k) (indices s)

let columns s : Input.column list =
  List.map
    (fun i ->
       let typ, nullable =
         match kind i with
         | Count -> Types.Int, false
         | Measure -> Types.Float, true
         | Label -> Types.String, false
         | Flag -> Types.Bool, false
       in
       { Input.name = column i; typ = Supported typ; nullable })
    (indices s)
;;

let csv s =
  let row r =
    List.map
      (fun i ->
         match kind i with
         | Count -> string_of_int ((i * 7) + r)
         | Measure -> if r = 0 then Printf.sprintf "%d.5" i else ""
         | Label -> Printf.sprintf "a%d" ((i + r) mod 3)
         | Flag -> if (i + r) mod 2 = 0 then "true" else "false")
      (indices s)
    |> String.concat ","
  in
  String.concat "\n" [ String.concat "," (List.map column (indices s)); row 0; row 1 ]
  ^ "\n"
;;

let counts s = List.map column (of_kind s Count)

let chain s =
  let counts = Array.of_list (counts s) in
  List.init s.bindings (fun k ->
    let k = k + 1 in
    let previous = if k = 1 then "t" else Printf.sprintf "b%d" (k - 1) in
    let source = counts.(k mod Array.length counts) in
    Printf.sprintf
      "let b%d = %s |> mutate(m%d = scale(%s) + %d) |> filter(m%d - n0 < %d)"
      k
      previous
      k
      source
      k
      k
      (k + 1000))
;;

let deep s =
  let stage k =
    let previous = if k = 1 then "n0" else Printf.sprintf "d%d" ((k - 1) / 2) in
    if k mod 2 = 1
    then Printf.sprintf "mutate(d%d = %s + 1)" ((k + 1) / 2) previous
    else Printf.sprintf "filter(d%d > %d)" (k / 2) (-k)
  in
  "let deep = t |> " ^ String.concat " |> " (List.init s.depth (fun k -> stage (k + 1)))
;;

let wide s =
  let doubled = List.map (fun c -> Printf.sprintf "w_%s = %s * 2" c c) (counts s) in
  let filled =
    List.map
      (fun i -> Printf.sprintf "f_%s = coalesce(%s, 0.0)" (column i) (column i))
      (of_kind s Measure)
  in
  let totals = List.map (fun c -> Printf.sprintf "total_%s = sum(w_%s)" c c) (counts s) in
  let means =
    List.map
      (fun i -> Printf.sprintf "mean_%s = mean(%s)" (column i) (column i))
      (of_kind s Measure)
  in
  Printf.sprintf
    "let wide = t |> mutate(%s) |> summarize(%s, by = s2, missing = skip)"
    (String.concat ", " (doubled @ filled))
    (String.concat ", " (totals @ means))
;;

let source ~file s =
  String.concat
    "\n"
    ([ "let scale(v) = v * 2 + 1"; Printf.sprintf "let t = read_csv(%S)" file ]
     @ chain s
     @ [ deep s; wide s ])
  ^ "\n"
;;

let inputs s : Scope.inputs =
  { Scope.offline with columns = (fun _ -> columns s); digest = (fun _ -> "scaled") }
;;
