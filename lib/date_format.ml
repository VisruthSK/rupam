type field =
  | Year
  | Month
  | Day

type piece =
  | Field of field
  | Literal of string

type t = piece list

let pieces picture = picture

let width = function
  | Year -> 4
  | Month | Day -> 2
;;

let letter = function
  | Year -> 'Y'
  | Month -> 'M'
  | Day -> 'D'
;;

let field_of = function
  | 'Y' -> Some Year
  | 'M' -> Some Month
  | 'D' -> Some Day
  | _ -> None
;;

let looks_like spec =
  List.exists
    (fun field -> Astring.String.is_infix ~affix:field spec)
    [ "YYYY"; "MM"; "DD" ]
;;

let parse picture =
  let n = String.length picture in
  let rec run c i = if i < n && picture.[i] = c then run c (i + 1) else i in
  let rec go i pieces =
    if i = n
    then Ok (List.rev pieces)
    else (
      match field_of picture.[i] with
      | Some field ->
        let stop = run picture.[i] i in
        if stop - i = width field
        then go stop (Field field :: pieces)
        else
          Error
            (Printf.sprintf
               "%s in a date format is not a field; write YYYY, MM or DD"
               (String.sub picture i (stop - i)))
      | None when String.contains "ymdhs" picture.[i] ->
        Error
          (Printf.sprintf
             "%c in a date format is not a field: dates are uppercase YYYY, MM and DD, \
              and lowercase letters are reserved for times"
             picture.[i])
      | None -> go (i + 1) (Literal (String.make 1 picture.[i]) :: pieces))
  in
  Result.bind (go 0 []) (fun pieces ->
    let count field = List.length (List.filter (( = ) (Field field)) pieces) in
    match List.find_opt (fun f -> count f <> 1) [ Year; Month; Day ] with
    | None -> Ok pieces
    | Some field ->
      let name = String.make (width field) (letter field) in
      Error (Printf.sprintf "A date format names %s exactly once, as in YYYY-MM-DD" name))
;;

let strftime pieces =
  String.concat
    ""
    (List.map
       (function
         | Field Year -> "%Y"
         | Field Month -> "%m"
         | Field Day -> "%d"
         | Literal "%" -> "%%"
         | Literal s -> s)
       pieces)
;;

let picture pieces =
  String.concat
    ""
    (List.map
       (function
         | Field f -> String.make (width f) (letter f)
         | Literal s -> s)
       pieces)
;;

let sexp_of_t pieces = Sexplib0.Sexp.Atom (picture pieces)

let pattern pieces =
  "^"
  ^ String.concat
      ""
      (List.map
         (function
           | Field f -> Printf.sprintf "[0-9]{%d}" (width f)
           | Literal s when String.contains "\\^$.|?*+()[]{}" s.[0] -> "\\" ^ s
           | Literal s -> s)
         pieces)
  ^ "$"
;;

let read pieces text =
  let n = String.length text in
  let digits i w =
    i + w <= n && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub text i w)
  in
  let rec go i fields = function
    | [] when i = n ->
      let value f = List.assoc f fields in
      Calendar.of_ymd (value Year, value Month, value Day)
    | [] -> None
    | Literal s :: rest ->
      let w = String.length s in
      if i + w <= n && String.sub text i w = s then go (i + w) fields rest else None
    | Field f :: rest ->
      let w = width f in
      if digits i w
      then go (i + w) ((f, int_of_string (String.sub text i w)) :: fields) rest
      else None
  in
  go 0 [] pieces
;;

let render pieces date =
  let year, month, day = Calendar.ymd date in
  String.concat
    ""
    (List.map
       (function
         | Field Year -> Printf.sprintf "%04d" year
         | Field Month -> Printf.sprintf "%02d" month
         | Field Day -> Printf.sprintf "%02d" day
         | Literal s -> s)
       pieces)
;;

let iso = [ Field Year; Literal "-"; Field Month; Literal "-"; Field Day ]
let of_iso = read iso
