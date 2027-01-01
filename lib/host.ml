module C = Program
module T = Ground

type printing =
  | Native
  | Rupam of { digits : int }

type names =
  { reserved : (string, unit) Hashtbl.t
  ; bound : (int, string) Hashtbl.t
  ; used : (string, unit) Hashtbl.t
  ; next : (string, int) Hashtbl.t
  ; values : (int, C.expr) Hashtbl.t
  ; checked : bool
  ; root : Location.root
  ; rooted_files : bool ref
  ; printing : printing
  ; folded : string -> string
  }

let names ?(digits = Display.default_digits) ?(folded = Fun.id) root reserved =
  { reserved = Hashtbl.of_seq (Seq.map (fun n -> n, ()) (List.to_seq reserved))
  ; bound = Hashtbl.create 64
  ; used = Hashtbl.create 64
  ; next = Hashtbl.create 64
  ; values = Hashtbl.create 64
  ; checked = false
  ; root
  ; rooted_files = ref false
  ; printing = Rupam { digits }
  ; folded
  }
;;

let digits names =
  match names.printing with
  | Rupam { digits } -> digits
  | Native -> Display.default_digits
;;

let checking names = { names with checked = true }
let unchecked names = { names with checked = false }
let checked names = names.checked
let printing printing names = { names with printing }
let prints_natively names = names.printing = Native
let rooted root names = { names with root }
let root names = names.root

type file =
  | Fixed of string
  | Under_root of string

let file names path =
  if Location.rooted path
  then Fixed (Location.lexical path)
  else (
    match names.root with
    | Resolved root -> Fixed (Location.absolute ~root path)
    | Project | Here ->
      names.rooted_files := true;
      Under_root (Location.lexical path))
;;

let uses_root names = !(names.rooted_files)

let stored span mapping =
  let constant literal : C.constant =
    match Terms.constant span literal with
    | Number i -> Int i
    | value -> value
  in
  List.map (fun (tag, literal) -> tag, constant literal) mapping
;;

let stored_as_named = List.for_all (fun (tag, (value : C.constant)) -> value = Text tag)

let needs_inline names body =
  (names.checked && C.integer_arithmetic body) || C.orders_enums body
;;

let policy_name names : C.policy -> string = function
  | Skip -> "skip"
  | Keep -> "keep"
  | Fail -> if names.checked then "error" else "skip"
;;

let identifier text =
  let s = Unicode.readable text in
  let starts =
    s <> ""
    && s.[0] <> '_'
    && Unicode.starts (Uchar.utf_decode_uchar (String.get_utf_8_uchar s 0))
  in
  if starts then s else "v" ^ s
;;

let name names (id : C.id) =
  match Hashtbl.find_opt names.bound id.stamp with
  | Some n -> n
  | None ->
    let base = identifier id.name in
    let base =
      if
        Hashtbl.mem names.reserved (names.folded base)
        || String.starts_with ~prefix:"rp_" base
      then base ^ "_"
      else base
    in
    let rec pick k =
      let candidate = if k = 1 then base else base ^ "_" ^ string_of_int k in
      if Hashtbl.mem names.used (names.folded candidate)
      then pick (k + 1)
      else (
        Hashtbl.replace names.next base (k + 1);
        candidate)
    in
    let chosen = pick (Option.value (Hashtbl.find_opt names.next base) ~default:1) in
    Hashtbl.replace names.used (names.folded chosen) ();
    Hashtbl.replace names.bound id.stamp chosen;
    chosen
;;

let bind names bound =
  List.iter
    (fun ((id : C.id), value) -> Hashtbl.replace names.values id.stamp value)
    bound
;;

let unproven names e =
  if names.checked
  then Fact.unproven ~values:(fun (id : C.id) -> Hashtbl.find_opt names.values id.stamp) e
  else []
;;

let unproven_domain names e =
  let domains =
    List.filter_map
      (fun o ->
         Option.map
           (fun (operand, domain) -> operand, (domain, Fact.violation_text o))
           (Fact.domain o))
      (unproven names e)
  in
  fun operand -> List.assq_opt operand domains
;;

type display =
  | Integer
  | Floating
  | Boolean
  | Quoted
  | Date
  | Time
  | Regex
  | Duration
  | Period
  | Function
  | Dynamic
  | List of display
  | Option of display
  | Tuple of display list
  | Record of (string * display) list
  | Enumerated
  | Wrapped of string * display

let rec display (t : T.t) =
  let value = if t.optional = Some true then Option (base t.base) else base t.base in
  if t.shape = Some Vector then List value else value

and base b =
  match b with
  | Int -> Integer
  | Float -> Floating
  | Bool -> Boolean
  | String | Path -> Quoted
  | Date -> Date
  | Time -> Time
  | Regex -> Regex
  | Duration -> Duration
  | Period -> Period
  | Nested t -> display t
  | Tuple ts -> Tuple (List.map display ts)
  | Record row -> Record (List.map (fun (n, t) -> n, display t) row.fields)
  | Enum _ -> Enumerated
  | Newtype { name; holds; _ } -> Wrapped (name, base holds)
  | Variant _ | Parameter _ | Table _ -> Dynamic
  | Arrow _ -> Function
;;

let rec descriptor : display -> Yojson.Basic.t = function
  | Integer -> `String "int"
  | Floating -> `String "float"
  | Boolean -> `String "bool"
  | Quoted -> `String "string"
  | Date -> `String "date"
  | Time -> `String "time"
  | Regex -> `String "regex"
  | Duration -> `String "duration"
  | Period -> `String "period"
  | Function -> `String "function"
  | Enumerated -> `String "enum"
  | Dynamic -> `String "any"
  | List element -> `List [ `String "list"; descriptor element ]
  | Option element -> `List [ `String "option"; descriptor element ]
  | Wrapped (name, value) -> `List [ `String "newtype"; `String name; descriptor value ]
  | Tuple fields -> `List (`String "tuple" :: List.map descriptor fields)
  | Record fields ->
    `List
      [ `String "record"
      ; `List
          (List.map
             (fun (n, field) ->
                let label = Identifier.quote n in
                `List
                  ((`String n :: [ descriptor field ])
                   @ if label = n then [] else [ `String label ]))
             fields)
      ]
;;

let float e = T.scalar e.C.typ = Float
let integer e = T.scalar e.C.typ = Int

let reduction_kind names (r : Prelude.reduction) e =
  if r = Fold Add && names.checked && integer e
  then "int_sum"
  else Prelude.reduction_name r
;;

let number_format e spec =
  let typed = spec <> "" && String.contains "dfeg%" spec.[String.length spec - 1] in
  if integer e && not typed then spec ^ "d" else spec
;;

let rec risky e =
  C.exists
    (fun e ->
       match e.node with
       | Binary ((Add | Sub | Mul | Div | Power), _, _) -> float e
       | Invoke (_, None, _) -> float e
       | Reduce (Fold (Add | Multiply), _, _) -> float e
       | Reduce (Defined { exact; _ }, _, _) -> exact <> As_given
       | Window (Running _, _) -> float e
       | Rowwise { body; _ } -> risky body
       | _ -> false)
    e
;;

let nonportable items =
  List.concat_map
    (fun (item : C.item) ->
       let found = ref [] in
       let visit e =
         ignore
           (C.exists
              (fun e ->
                 (match e.node with
                  | Foreign (m, f, _) ->
                    let n = m ^ "." ^ f in
                    if not (List.mem n !found) then found := n :: !found
                  | _ -> ());
                 false)
              e)
       in
       (match item with
        | Define (_, e) | Show e | Write (e, _) -> visit e
        | Variant _ -> ());
       List.rev !found)
    items
  |> List.sort_uniq compare
;;

let inserted_text pieces =
  List.map
    (function
      | C.Shown ({ node = Constant c; _ }, None) -> C.Fixed (C.constant_text c)
      | piece -> piece)
    pieces
;;

let printed_constant ~digits (e : C.expr) =
  match e.node with
  | Constant (Float f) -> Some (Display.digits digits f)
  | Constant (Text s | Path s) -> Some (Display.quote s)
  | Constant (Date _ as c) -> Some (Display.date_literal (C.constant_text c))
  | Constant (Time _ as c) -> Some (Display.time_literal (C.constant_text c))
  | Constant (Regex _ as c) -> Some (Display.regex_literal (C.constant_text c))
  | Constant ((Int _ | Number _ | Bool _) as c) -> Some (C.constant_text c)
  | Text pieces ->
    List.fold_right
      (fun piece rest ->
         match piece, rest with
         | C.Fixed s, Some rest -> Some (s ^ rest)
         | _ -> None)
      (inserted_text pieces)
      (Some "")
    |> Option.map Display.quote
  | _ -> None
;;

let patterns dialect (row : Prelude.row) (args : C.expr list) =
  match row, args with
  | Detect, [ x; ({ node = Constant (Regex r); _ } as pattern) ] ->
    let text = Ground.single String in
    [ x; C.remake ~typ:text pattern (Constant (Text (Regex.lower dialect r))) ]
  | _ -> args
;;
