open Syntax

let comma f xs = String.concat ", " (List.map f xs)
let names ns = String.concat ", " (List.map Identifier.quote ns)

let deriving constraints =
  if constraints = [] then "" else " deriving (" ^ names constraints ^ ")"
;;

let label_text = function
  | Plain name -> Identifier.quote name
  | Quoted name -> Identifier.backtick name
;;

let edge_text = function
  | { closed = false; _ } -> "<"
  | { marked = true; _ } -> "="
  | { marked = false; _ } -> ""
;;

let range_text ({ low; high } : range) =
  Option.fold
    ~none:""
    ~some:(fun (b : bound) -> literal_text b.value ^ edge_text b.edge)
    low
  ^ ".."
  ^ Option.fold
      ~none:""
      ~some:(fun (b : bound) -> edge_text b.edge ^ literal_text b.value)
      high
;;

let rec annotation = function
  | Atuple ts -> "(" ^ comma annotation ts ^ ")"
  | Alist t -> "[" ^ annotation t ^ "]"
  | Aarrow (a, b) -> "(" ^ annotation a ^ " -> " ^ annotation b ^ ")"
  | Arow (fs, tail) ->
    "{"
    ^ String.concat
        ", "
        (List.map (fun (n, t) -> Identifier.quote n ^ ": " ^ annotation t) fs
         @ Option.to_list (Option.map (fun n -> "..." ^ Identifier.quote n) tail))
    ^ "}"
  | Named (n, []) -> Identifier.quote n
  | Named (n, ts) -> Identifier.quote n ^ "<" ^ comma annotation ts ^ ">"
  | Optional t -> annotation t ^ "?"
  | Refined (t, Excludes l) -> annotation t ^ " != " ^ literal_text l
  | Refined (t, Within range) -> annotation t ^ " in " ^ range_text range
  | Refined (t, Compared (c, l)) ->
    annotation t
    ^ (match c with
       | Above -> " > "
       | At_least -> " >= "
       | Below -> " < "
       | At_most -> " <= ")
    ^ literal_text l
;;

let constructor { owner; tag } =
  match owner with
  | None -> Identifier.quote tag
  | Some owner -> Identifier.quote owner ^ "." ^ Identifier.after_dot tag
;;

let rec pattern = function
  | Precord ns -> "{" ^ names ns ^ "}"
  | Wildcard -> "_"
  | Bind n -> Identifier.quote n
  | Tag (c, []) -> constructor c
  | Pliteral l -> literal_text l
  | Tag (c, ps) -> constructor c ^ "(" ^ comma pattern ps ^ ")"
  | Ptuple ps -> "(" ^ comma pattern ps ^ ")"
  | Prange range -> range_text range
  | Palt ps -> String.concat " | " (List.map pattern ps)
  | Pas (n, p) -> Identifier.quote n ^ " @ " ^ pattern p
;;

let binary_level : binary -> int = function
  | Power -> 2
  | Mul | Div | Mod -> 4
  | Add | Sub -> 5
  | Less | Greater | Less_equal | Greater_equal | Equal | Not_equal | Approx -> 8
  | And -> 10
  | Or -> 11
;;

let level x =
  match x.form with
  | Name _
  | Literal _
  | Call _
  | Field _
  | Tuple _
  | List _
  | Record _
  | Interpolate _
  | Path _ -> 1
  | Annotated _ | Type_literal _ -> 1
  | Binary (op, _, _) -> binary_level op
  | Unary (Negate, _) -> 3
  | Range _ -> 6
  | Fallback _ -> 7
  | Sequence _ -> 6
  | Index _ | Last | Spread _ | Others -> 1
  | Tap _ -> 1
  | Member _ | Chain _ -> 8
  | Unary (Not, { form = Member _; _ }) -> 8
  | Unary (Not, _) -> 9
  | Formula _ -> 12
  | Pipe _ -> 13
  | Match _ | Match_present _ | Local _ | Set _ | Assert _ | If _ | Lambda _ -> 14
;;

let indent text = String.concat "\n  " (String.split_on_char '\n' text)

let fits offset text =
  offset + String.length text <= 80 && not (String.contains text '\n')
;;

let path_text text =
  let b = Buffer.create (String.length text) in
  String.iter
    (fun c ->
       if String.contains "\"{}" c then Buffer.add_char b '\\';
       Buffer.add_char b c)
    text;
  Buffer.contents b
;;

let rec stages x =
  match x.form with
  | Pipe (a, b) -> stages a @ [ b ]
  | _ -> [ x ]
;;

let note (c : comment) = "#" ^ c.text
let first (x : expr) = (fst x.span).Lexing.pos_lnum
let last (x : expr) = (snd x.span).Lexing.pos_lnum

type notes =
  { leading : comment list
  ; trailing : comment list
  }

let decorate notes separator text =
  String.concat "" (List.map (fun c -> note c ^ "\n") notes.leading)
  ^ text
  ^ separator
  ^ String.concat "" (List.map (fun c -> " " ^ note c) notes.trailing)
;;

let printer pool =
  let take keep =
    let taken, rest = List.partition keep !pool in
    pool := rest;
    taken
  in
  let attach ~closing (container : expr) elements =
    let top = first container
    and bottom = last container in
    let rec go previous = function
      | [] -> []
      | (e : expr) :: rest ->
        let leading = take (fun c -> c.line > previous && c.line < first e) in
        let trailing =
          match rest, closing with
          | next :: _, _ when first next > last e -> take (fun c -> c.line = last e)
          | [], `Always -> take (fun c -> c.line = last e)
          | [], `Below when last e < bottom -> take (fun c -> c.line = last e)
          | _ -> []
        in
        { leading; trailing } :: go (last e) rest
    in
    let start =
      match elements with
      | e :: _ when first e > top -> top - 1
      | _ -> top
    in
    let notes = go start elements in
    let ending = List.fold_left (fun _ e -> last e) top elements in
    let dangling =
      match closing with
      | `Below -> take (fun c -> c.line > ending && c.line < bottom)
      | `Always | `Never -> []
    in
    notes, dangling
  in
  let quiet notes dangling =
    dangling = [] && List.for_all (fun n -> n.leading = [] && n.trailing = []) notes
  in
  let lines separator notes dangling texts =
    let count = List.length texts in
    List.mapi
      (fun i (text, n) -> decorate n (if i < count - 1 then separator else "") text)
      (List.combine texts notes)
    @ List.map note dangling
  in
  let rec at limit x =
    let text = expr x in
    if level x > limit then "(" ^ text ^ ")" else text
  and arms keyword x subject bs =
    let notes, dangling = attach ~closing:`Below x (List.map (fun a -> a.body) bs) in
    let arm a =
      pattern a.pattern
      ^ Option.fold ~none:"" ~some:(fun g -> " if " ^ expr g) a.guard
      ^ " => "
      ^ expr a.body
    in
    let subject = at 13 subject in
    let texts = List.map (fun a -> arm a ^ ",") bs in
    keyword
    ^ " "
    ^ subject
    ^ " {\n  "
    ^ indent (String.concat "\n" (lines "" notes dangling texts))
    ^ "\n}"
  and listed offset x opening closing elements =
    let notes, dangling = attach ~closing:`Below x (List.map fst elements) in
    let texts = List.map (fun (_, print) -> print ()) elements in
    let inline = opening ^ String.concat ", " texts ^ closing in
    if quiet notes dangling && fits offset inline
    then inline
    else
      opening
      ^ "\n  "
      ^ indent (String.concat "\n" (lines "," notes dangling texts))
      ^ "\n"
      ^ closing
  and argument (label, x) =
    let named = function
      | Configures l -> label_text l ^ " = "
      | Defines l -> label_text l ^ " := "
    in
    x, fun () -> Option.fold ~none:"" ~some:named label ^ expr x
  and expr x = placed 4 x
  and placed offset x =
    let listed = listed offset x in
    match x.form with
    | Name (scope, name) ->
      (match scope with
       | Bare -> ""
       | Column -> "$"
       | Lexical -> "^")
      ^ Identifier.quote name
    | Match (subject, bs) -> arms "match" x subject bs
    | Member (a, b) -> at 7 a ^ " in " ^ at 7 b
    | Fallback (a, b) -> at 6 a ^ " ?? " ^ at 7 b
    | Sequence r ->
      at 5 r.first ^ edge_text r.first_edge ^ ".." ^ edge_text r.last_edge ^ at 5 r.last
    | Index (x, Element i) -> at 1 x ^ "[" ^ expr i ^ "]"
    | Index (x, From (i, edge)) -> at 1 x ^ "[" ^ at 5 i ^ edge_text edge ^ "..]"
    | Index (x, Upto (i, edge)) -> at 1 x ^ "[.." ^ edge_text edge ^ at 5 i ^ "]"
    | Last -> "end"
    | Tap (tap, args) ->
      listed ("!" ^ Syntax.tap_name tap ^ "(") ")" (List.map argument args)
    | Match_present (subject, bs) -> arms "match?" x subject bs
    | Interpolate pieces -> "\"" ^ template Display.source pieces ^ "\""
    | Path pieces -> "p\"" ^ template path_text pieces ^ "\""
    | Annotated (x, _) -> expr x
    | Type_literal t -> annotation t
    | Tuple xs -> listed "(" ")" (List.map (fun x -> x, fun () -> expr x) xs)
    | List xs -> listed "[" "]" (List.map (fun x -> x, fun () -> expr x) xs)
    | Record fields ->
      listed
        "{"
        "}"
        (List.map (fun (n, x) -> x, fun () -> Identifier.quote n ^ " = " ^ expr x) fields)
    | Local _ | Set _ | Assert _ ->
      let rec items x =
        match x.form with
        | Local (n, value, rest) ->
          (value, fun () -> Identifier.quote n ^ " := " ^ expr value) :: items rest
        | Set (setting, value, rest) ->
          ( { x with span = fst x.span, fst x.span }
          , fun () -> "set " ^ Identifier.quote setting ^ " = " ^ Identifier.quote value
          )
          :: items rest
        | Assert (condition, message, rest) ->
          ( { x with span = fst x.span, snd message.span }
          , fun () -> "assert(" ^ expr condition ^ ", " ^ expr message ^ ")" )
          :: items rest
        | _ -> [ (x, fun () -> expr x) ]
      in
      let items = items x in
      let notes, dangling = attach ~closing:`Always x (List.map fst items) in
      let texts = List.map (fun (_, print) -> print ()) items in
      "{\n  " ^ indent (String.concat "\n" (lines "" notes dangling texts)) ^ "\n}"
    | Literal l -> literal_text l
    | Field (record, name) -> at 1 record ^ "." ^ Identifier.after_dot name
    | Call (callee, args) -> listed (at 1 callee ^ "(") ")" (List.map argument args)
    | Pipe _ ->
      let parts = stages x in
      let notes, _ = attach ~closing:`Never x parts in
      let texts = List.map (at 12) parts in
      let inline = String.concat " |> " texts in
      if quiet notes [] && List.length texts <= 2 && fits offset inline
      then inline
      else String.concat "\n  " (List.map indent (lines " |>" notes [] texts))
    | Formula (lhs, rhs) ->
      Option.fold ~none:"" ~some:(fun l -> at 11 l ^ " ") lhs ^ "~ " ^ at 11 rhs
    | Range (a, b) -> at 5 a ^ ":" ^ at 5 b
    | Chain (a, links) ->
      at 7 a
      ^ String.concat
          ""
          (List.map (fun (op, x) -> " " ^ binary_symbol op ^ " " ^ at 7 x) links)
    | Binary (Power, a, b) -> at 1 a ^ " ^ " ^ at 3 b
    | Binary (op, a, b) ->
      let l = binary_level op in
      let left, right = if l = 8 then l - 1, l - 1 else l, l - 1 in
      at left a ^ " " ^ binary_symbol op ^ " " ^ at right b
    | Unary (Negate, a) -> "-" ^ at 1 a
    | Spread name -> "..." ^ Identifier.quote name
    | Others -> "..."
    | Unary (Not, { form = Member (a, b); _ }) -> at 7 a ^ " not in " ^ at 7 b
    | Unary (op, a) -> unary_symbol op ^ " " ^ at 9 a
    | If (c, y, n) -> "if (" ^ expr c ^ ") " ^ expr y ^ " else " ^ expr n
    | Lambda (ps, body) ->
      let body =
        match body.form with
        | Lambda _ -> "(" ^ expr body ^ ")"
        | _ -> expr body
      in
      "fn(" ^ names ps ^ ") " ^ body
  and template text pieces =
    String.concat
      ""
      (List.map
         (function
           | Syntax.Text_piece s -> text s
           | Placeholder { name; _ } -> "{" ^ name ^ "}"
           | Slot { format; written; _ } ->
             "{" ^ written ^ Option.fold ~none:"" ~some:(fun f -> "::" ^ f) format ^ "}")
         pieces)
  in
  let declaration = function
    | Import (n, alias) ->
      "import "
      ^ Identifier.quote n
      ^ if n = alias then "" else " as " ^ Identifier.quote alias
    | Alias (n, ps, t) ->
      "type "
      ^ Identifier.quote n
      ^ (if ps = [] then "" else "<" ^ names ps ^ ">")
      ^ " = "
      ^ annotation t
    | Type (n, ps, vs, constraints) ->
      "type "
      ^ Identifier.quote n
      ^ (if ps = [] then "" else "<" ^ names ps ^ ">")
      ^ " = "
      ^ String.concat
          " "
          (List.map
             (fun { constructor; fields; stored } ->
                "| "
                ^ Identifier.quote constructor
                ^
                match fields, stored with
                | [], None -> ""
                | [], Some value -> " = " ^ literal_text value
                | fields, _ ->
                  "("
                  ^ comma (fun (n, t) -> Identifier.quote n ^ ": " ^ annotation t) fields
                  ^ ")")
             vs)
      ^ deriving constraints
    | Newtype (n, t, constraints) ->
      "type " ^ Identifier.quote n ^ " = new " ^ annotation t ^ deriving constraints
    | Contract (path, name) ->
      "import contract " ^ Display.literal path ^ " as " ^ Identifier.quote name
    | Setting (name, value) ->
      "set " ^ Identifier.quote name ^ " = " ^ Identifier.quote value
    | Let (name, ps, body) ->
      let parameter (p : parameter) =
        (if p.pack then "..." else "")
        ^ Identifier.quote p.name
        ^ Option.fold ~none:"" ~some:(fun a -> ": " ^ annotation a) p.annotation
      in
      let params =
        Option.fold ~none:"" ~some:(fun ps -> "(" ^ comma parameter ps ^ ")") ps
      in
      let result, body =
        match body.form with
        | Annotated (x, t) -> ": " ^ annotation t, x
        | _ -> "", body
      in
      let head = Identifier.quote name ^ params ^ result ^ " := " in
      head ^ placed (String.length head) body
    | Evaluate x -> placed 0 x
  in
  expr, declaration
;;

let expression x = fst (printer (ref [])) x
let declaration d = snd (printer (ref [])) d

let kind = function
  | Import _ | Contract _ -> `Import
  | Setting _ -> `Set
  | Alias _ | Type _ | Newtype _ -> `Type
  | Let _ -> `Let
  | Evaluate _ -> `Evaluate
;;

type entry =
  { text : string
  ; kind : [ `Import | `Set | `Type | `Let | `Evaluate ] option
  ; first : int
  ; last : int
  }

let join entries =
  let separator a b =
    match a.kind, b.kind with
    | Some k, Some k' ->
      if k = k' && not (String.contains a.text '\n' || String.contains b.text '\n')
      then "\n"
      else "\n\n"
    | _ -> if b.first - a.last > 1 then "\n\n" else "\n"
  in
  match entries with
  | [] -> ""
  | first :: rest ->
    let _, text =
      List.fold_left
        (fun (previous, text) e -> e, text ^ separator previous e ^ e.text)
        (first, first.text)
        rest
    in
    text
;;

let program (items : item list) =
  join
    (List.map
       (fun (i : item) ->
          { text = declaration i.declaration
          ; kind = Some (kind i.declaration)
          ; first = 0
          ; last = 0
          })
       items)
;;

let file ~source ~(comments : comment list) (items : item list) =
  let rec unpadded line =
    match String.get line (String.length line - 1) with
    | ' ' | '\t' | '\r' -> unpadded (String.sub line 0 (String.length line - 1))
    | _ | (exception Invalid_argument _) -> line
  in
  let lines = Array.of_list (List.map unpadded (String.split_on_char '\n' source)) in
  let verbatim first last =
    String.concat "\n" (Array.to_list (Array.sub lines (first - 1) (last - first + 1)))
  in
  let standalone (c : comment) =
    { text = note c; kind = None; first = c.line; last = c.line }
  in
  let item (i : item) inside =
    let first = (fst i.span).pos_lnum
    and last = (snd i.span).pos_lnum in
    let pool = ref inside in
    let text = snd (printer pool) i.declaration in
    let text =
      match List.partition (fun (c : comment) -> c.line = last) !pool with
      | trailing, [] -> decorate { leading = []; trailing } "" text
      | _ -> verbatim first last
    in
    { text; kind = Some (kind i.declaration); first; last }
  in
  let rec weave comments = function
    | [] -> List.map standalone comments
    | (i : item) :: rest ->
      let before, comments =
        List.partition (fun (c : comment) -> c.line < (fst i.span).pos_lnum) comments
      in
      let inside, comments =
        List.partition (fun (c : comment) -> c.line <= (snd i.span).pos_lnum) comments
      in
      List.map standalone before @ (item i inside :: weave comments rest)
  in
  Lexer.keep_operators ~written:source (join (weave comments items) ^ "\n")
;;
