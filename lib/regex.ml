type node =
  | Set of (int * int) list
  | Start
  | End
  | Concat of node list
  | Alt of node list
  | Repeat of node * int * int option * bool

type t =
  { source : string
  ; tree : node
  }

let source r = r.source
let sexp_of_t r = Sexplib0.Sexp.Atom r.source

type dialect =
  | Icu
  | Rust
  | Python

exception Invalid of string

let normalize ranges =
  let merge acc (low, high) =
    match acc with
    | (l, h) :: rest when low <= h + 1 -> (l, max h high) :: rest
    | _ -> (low, high) :: acc
  in
  List.rev (List.fold_left merge [] (List.sort compare ranges))
;;

let complement ranges =
  let cut pieces (low, high) =
    List.concat_map
      (fun (l, h) ->
         List.filter (fun (l, h) -> l <= h) [ l, min h (low - 1); max l (high + 1), h ])
      pieces
  in
  List.fold_left cut [ 0, 0xD7FF; 0xE000, 0x10FFFF ] ranges
;;

let digit = [ 0x30, 0x39 ]
let word = [ 0x30, 0x39; 0x41, 0x5A; 0x5F, 0x5F; 0x61, 0x7A ]
let space = [ 0x09, 0x0D; 0x20, 0x20 ]
let single c = [ c, c ]

let code_points s =
  let rec go i acc =
    if i >= String.length s
    then Array.of_list (List.rev acc)
    else (
      let d = String.get_utf_8_uchar s i in
      go (i + Uchar.utf_decode_length d) (Uchar.to_int (Uchar.utf_decode_uchar d) :: acc))
  in
  go 0 []
;;

let ascii c = if c < 128 then Char.chr c else '\000'

let repeat_limit = 1000

let rec expanded_size = function
  | Set _ | Start | End -> 1
  | Concat parts | Alt parts ->
    List.fold_left
      (fun total node -> min (repeat_limit + 1) (total + expanded_size node))
      0
      parts
  | Repeat (inner, low, high, _) ->
    min (repeat_limit + 1) (expanded_size inner * max 1 (Option.value high ~default:low))
;;

let parse source =
  let p = code_points source in
  let i = ref 0 in
  let fail message = raise (Invalid message) in
  let peek () = if !i < Array.length p then Some (ascii p.(!i)) else None in
  let next () =
    if !i >= Array.length p then fail "the pattern ends too early";
    incr i;
    p.(!i - 1)
  in
  let eat c =
    peek () = Some c
    &&
    (incr i;
     true)
  in
  let number () =
    let rec digits n =
      match peek () with
      | Some ('0' .. '9' as d) ->
        incr i;
        let n = (n * 10) + Char.code d - Char.code '0' in
        if n > repeat_limit then fail "a repetition count exceeds 1000";
        digits n
      | _ -> n
    in
    match peek () with
    | Some '0' .. '9' -> Some (digits 0)
    | _ -> None
  in
  let escape () =
    let c = next () in
    match ascii c with
    | 'd' -> `Class digit
    | 'D' -> `Class (complement digit)
    | 'w' -> `Class word
    | 'W' -> `Class (complement word)
    | 's' -> `Class space
    | 'S' -> `Class (complement space)
    | 'n' -> `Char 0x0A
    | 't' -> `Char 0x09
    | 'r' -> `Char 0x0D
    | 'f' -> `Char 0x0C
    | 'v' -> `Char 0x0B
    | '1' .. '9' -> fail "backreferences are not supported"
    | 'a' .. 'z' | 'A' .. 'Z' | '0' ->
      fail (Printf.sprintf "\\%c is not an escape" (ascii c))
    | _ -> `Char c
  in
  let member () =
    let c = next () in
    if ascii c = '\\' then escape () else `Char c
  in
  let item () =
    match member () with
    | `Char low
      when peek () = Some '-' && !i + 1 < Array.length p && ascii p.(!i + 1) <> ']' ->
      incr i;
      (match member () with
       | `Char high when low <= high -> [ low, high ]
       | `Char _ -> fail "a class range runs backwards"
       | `Class _ -> fail "a class range cannot end in a shorthand")
    | `Char c -> single c
    | `Class ranges -> ranges
  in
  let set () =
    let negated = eat '^' in
    let rec items acc =
      match peek () with
      | None -> fail "a character class is not closed"
      | Some ']' when acc <> [] ->
        incr i;
        List.concat acc
      | Some _ -> items (item () :: acc)
    in
    let ranges = normalize (items []) in
    Set (if negated then complement ranges else ranges)
  in
  let bounds () =
    if eat '*'
    then Some (0, None)
    else if eat '+'
    then Some (1, None)
    else if eat '?'
    then Some (0, Some 1)
    else if eat '{'
    then (
      let low =
        match number () with
        | Some low -> low
        | None -> fail "a repetition needs a count, as in {2} or {2,5}"
      in
      let high = if eat ',' then number () else Some low in
      if not (eat '}') then fail "a repetition is not closed";
      if Option.fold ~none:false ~some:(fun h -> h < low) high
      then fail "a repetition's bounds run backwards";
      Some (low, high))
    else None
  in
  let rec alternation () =
    let rec branches acc =
      let branch = sequence [] in
      if eat '|' then branches (branch :: acc) else List.rev (branch :: acc)
    in
    match branches [] with
    | [ branch ] -> branch
    | all -> Alt all
  and sequence acc =
    match peek () with
    | None | Some ('|' | ')') -> Concat (List.rev acc)
    | Some _ -> sequence (repeated (atom ()) :: acc)
  and repeated a =
    match bounds () with
    | None -> a
    | Some (low, high) ->
      let greedy = not (eat '?') in
      (match peek () with
       | Some ('*' | '+' | '?' | '{') -> fail "a repetition repeats nothing"
       | _ ->
         let repeated = Repeat (a, low, high, greedy) in
         if expanded_size repeated > repeat_limit
         then fail "a repetition expands to more than 1000 pattern atoms";
         repeated)
  and atom () =
    let c = next () in
    match ascii c with
    | '(' -> group ()
    | '[' -> set ()
    | '.' -> Set (complement (single 0x0A))
    | '^' -> Start
    | '$' -> End
    | '\\' ->
      (match escape () with
       | `Char c -> Set (single c)
       | `Class ranges -> Set ranges)
    | '*' | '+' | '?' | '{' -> fail "a repetition repeats nothing"
    | _ -> Set (single c)
  and group () =
    if eat '?'
    then
      if eat ':'
      then ()
      else if eat '<' && not (peek () = Some '=' || peek () = Some '!')
      then (
        let rec name length =
          match peek () with
          | Some '>' when length > 0 -> incr i
          | Some ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_') ->
            incr i;
            name (length + 1)
          | _ -> fail "a group name is letters, digits and underscores"
        in
        name 0)
      else fail "a group starts with (, (?: or (?<name>; lookaround is not supported";
    let inner = alternation () in
    if not (eat ')') then fail "a group is not closed";
    inner
  in
  if not (String.is_valid_utf_8 source)
  then Error "the pattern is not valid UTF-8"
  else (
    match alternation () with
    | tree when !i = Array.length p -> Ok { source; tree }
    | _ -> Error "a closing parenthesis has no opening one"
    | exception Invalid message -> Error message)
;;

let search { tree; _ } text =
  let p = code_points text in
  let n = Array.length p in
  let rec at pattern i k =
    match pattern with
    | Set ranges ->
      i < n
      && List.exists (fun (low, high) -> low <= p.(i) && p.(i) <= high) ranges
      && k (i + 1)
    | Start -> i = 0 && k i
    | End -> i = n && k i
    | Concat parts -> List.fold_right (fun part k j -> at part j k) parts k i
    | Alt branches -> List.exists (fun b -> at b i k) branches
    | Repeat (inner, low, high, greedy) ->
      let rec repeat count i =
        let more () =
          Option.fold ~none:true ~some:(fun h -> count < h) high
          && at inner i (fun j -> (j > i || count < low) && repeat (count + 1) j)
        in
        let stop () = count >= low && k i in
        if greedy then more () || stop () else stop () || more ()
      in
      repeat 0 i
  in
  let starts =
    match tree with
    | Start | Concat (Start :: _) -> 1
    | _ -> n + 1
  in
  Seq.exists (fun i -> at tree i (fun _ -> true)) (Seq.init starts Fun.id)
;;

type level =
  | Alternative
  | Sequence
  | Operand

let lower dialect pattern =
  let b = Buffer.create 32 in
  let add = Buffer.add_string b in
  let code_point c =
    match Char.chr (min c 0x7F) with
    | _ when c > 0x7F -> Buffer.add_utf_8_uchar b (Uchar.of_int c)
    | '\t' -> add "\\t"
    | '\n' -> add "\\n"
    | '\r' -> add "\\r"
    | '\012' -> add "\\f"
    | ( '\\'
      | '.'
      | '+'
      | '*'
      | '?'
      | '('
      | ')'
      | '|'
      | '['
      | ']'
      | '{'
      | '}'
      | '^'
      | '$'
      | '#'
      | '&'
      | '-'
      | '~' ) as meta ->
      Buffer.add_char b '\\';
      Buffer.add_char b meta
    | ' ' .. '~' as plain -> Buffer.add_char b plain
    | _ -> add (Printf.sprintf "\\x%02x" c)
  in
  let range (low, high) =
    code_point low;
    if high > low
    then (
      Buffer.add_char b '-';
      code_point high)
  in
  let set ranges =
    let others = complement ranges in
    match ranges with
    | [ (c, c') ] when c = c' -> code_point c
    | _ ->
      let negated =
        others <> [] && (ranges = [] || List.length others < List.length ranges)
      in
      add (if negated then "[^" else "[");
      List.iter range (if negated then others else ranges);
      add "]"
  in
  let group f =
    add "(?:";
    f ();
    add ")"
  in
  let rec node level pattern =
    match level, pattern with
    | level, Concat [ part ] -> node level part
    | Operand, (Start | End | Alt _ | Repeat _ | Concat _) | Sequence, Alt _ ->
      group (fun () -> node Alternative pattern)
    | _, Set ranges -> set ranges
    | _, Start -> add "^"
    | _, End ->
      add
        (match dialect with
         | Icu | Rust -> "\\z"
         | Python -> "\\Z")
    | _, Concat parts -> List.iter (node Sequence) parts
    | _, Alt branches ->
      List.iteri
        (fun i branch ->
           if i > 0 then add "|";
           node Alternative branch)
        branches
    | _, Repeat (inner, low, high, greedy) ->
      node Operand inner;
      add
        (match low, high with
         | 0, None -> "*"
         | 1, None -> "+"
         | 0, Some 1 -> "?"
         | low, None -> Printf.sprintf "{%d,}" low
         | low, Some high when low = high -> Printf.sprintf "{%d}" low
         | low, Some high -> Printf.sprintf "{%d,%d}" low high);
      if not greedy then add "?"
  in
  node Alternative pattern.tree;
  Buffer.contents b
;;
