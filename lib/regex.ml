type node =
  | Set of (int * int) list
  | Start
  | End
  | Boundary of { word : bool }
  | Concat of node list
  | Alt of node list
  | Repeat of node * int * int option * bool
  | Group of string * node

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
  | Set _ | Start | End | Boundary _ -> 1
  | Concat parts | Alt parts ->
    List.fold_left
      (fun total node -> min (repeat_limit + 1) (total + expanded_size node))
      0
      parts
  | Repeat (inner, low, high, _) ->
    min (repeat_limit + 1) (expanded_size inner * max 1 (Option.value high ~default:low))
  | Group (_, inner) -> expanded_size inner
;;

let whole_match = "match"

type group =
  { name : string
  ; optional : bool
  }

let rec groups_of ~optional = function
  | Set _ | Start | End | Boundary _ -> []
  | Concat parts -> List.concat_map (groups_of ~optional) parts
  | Alt branches -> List.concat_map (groups_of ~optional:true) branches
  | Repeat (inner, low, _, _) -> groups_of ~optional:(optional || low = 0) inner
  | Group (name, inner) -> { name; optional } :: groups_of ~optional inner
;;

let groups { tree; _ } = groups_of ~optional:false tree

let repeated_group { tree; _ } =
  let rec find = function
    | Set _ | Start | End | Boundary _ -> None
    | Concat parts | Alt parts -> List.find_map find parts
    | Repeat (inner, _, Some (0 | 1), _) | Group (_, inner) -> find inner
    | Repeat (inner, _, _, _) ->
      List.nth_opt (groups_of ~optional:false inner) 0
      |> Option.map (fun group -> group.name)
  in
  find tree
;;

let matches_empty { tree; _ } =
  let rec empty = function
    | Set _ -> false
    | Start | End | Boundary _ -> true
    | Concat parts -> List.for_all empty parts
    | Alt branches -> List.exists empty branches
    | Repeat (inner, low, _, _) -> low = 0 || empty inner
    | Group (_, inner) -> empty inner
  in
  empty tree
;;

type surroundings =
  | Ignored
  | Neighbours
  | One_match
  | Whole_text

let surroundings { tree; _ } =
  let rec holds test node =
    test node
    ||
    match node with
    | Set _ | Start | End | Boundary _ -> false
    | Concat parts | Alt parts -> List.exists (holds test) parts
    | Repeat (inner, _, _, _) | Group (_, inner) -> holds test inner
  in
  let rec always anchor node =
    node = anchor
    ||
    match node with
    | Set _ | Start | End | Boundary _ | Alt [] -> false
    | Concat parts -> List.exists (always anchor) parts
    | Alt branches -> List.for_all (always anchor) branches
    | Repeat (inner, low, _, _) -> low > 0 && always anchor inner
    | Group (_, inner) -> always anchor inner
  in
  let is_boundary = function
    | Boundary _ -> true
    | _ -> false
  in
  if always Start tree || always End tree
  then One_match
  else if holds (fun node -> node = Start || node = End) tree
  then Whole_text
  else if holds is_boundary tree
  then Neighbours
  else Ignored
;;

let parse source =
  let p = code_points source in
  let i = ref 0 in
  let named = ref [] in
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
    | 'b' -> `Boundary true
    | 'B' -> `Boundary false
    | '1' .. '9' -> fail "backreferences are not supported"
    | 'a' .. 'z' | 'A' .. 'Z' | '0' ->
      fail (Printf.sprintf "\\%c is not an escape" (ascii c))
    | _ -> `Char c
  in
  let member () =
    let c = next () in
    if ascii c <> '\\'
    then `Char c
    else (
      match escape () with
      | (`Char _ | `Class _) as member -> member
      | `Boundary word ->
        let written = if word then "\\b" else "\\B" in
        fail
          (Printf.sprintf
             "%s stands between characters, so a character class cannot hold it. Write \
              it outside the [...]"
             written))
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
       | `Class ranges -> Set ranges
       | `Boundary word -> Boundary { word })
    | '*' | '+' | '?' | '{' -> fail "a repetition repeats nothing"
    | _ -> Set (single c)
  and group () =
    if eat '?'
    then
      if eat ':'
      then closed ()
      else if eat '<' && not (peek () = Some '=' || peek () = Some '!')
      then (
        let name = Buffer.create 8 in
        let rec read () =
          match peek () with
          | Some '>' when Buffer.length name > 0 -> incr i
          | Some (('a' .. 'z' | 'A' .. 'Z') as c) -> letter c
          | Some (('0' .. '9' | '_') as c) when Buffer.length name > 0 -> letter c
          | _ -> fail "a group name starts with a letter and holds letters, digits and _"
        and letter c =
          incr i;
          Buffer.add_char name c;
          read ()
        in
        read ();
        let name = Buffer.contents name in
        if name = whole_match
        then
          fail
            "the group name match is taken, because d.match is the whole match. Give the \
             group another name";
        if List.mem name !named then fail (Printf.sprintf "two groups are named %s" name);
        named := name :: !named;
        Group (name, closed ()))
      else if peek () = Some 'i'
      then
        fail
          "(?i) asks to ignore case, and a pattern always compares case. Lower the text \
           first, as in str_detect(str_to_lower(x), r\"...\")"
      else fail "a group starts with (, (?: or (?<name>; lookaround is not supported"
    else closed ()
  and closed () =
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

let exactly text =
  let escaped = Buffer.create (String.length text) in
  String.iter
    (fun c ->
       if String.contains {|\.^$|?*+()[]{}"|} c then Buffer.add_char escaped '\\';
       Buffer.add_char escaped c)
    text;
  match parse (Buffer.contents escaped) with
  | Ok regex -> regex
  | Error problem -> invalid_arg ("Regex.exactly: " ^ problem)
;;

type instruction =
  | Accept
  | Consume of (int * int) list * int
  | Begin of int
  | Finish of int
  | Between of
      { word : bool
      ; next : int
      }
  | Fork of int * int
  | Mark of int * int

type position =
  { first : int
  ; last : int
  }

type found =
  { whole : position
  ; named : (string * position option) list
  }

(* Thompson construction. A fork's first target has priority. Reuse the last
   required copy for an open upper bound. Empty groups must not multiply under
   nested counted repeats. *)
let machine slots tree =
  let code = Dynarray.create () in
  let emit op =
    let index = Dynarray.length code in
    Dynarray.add_last code op;
    index
  in
  let fork greedy inside past =
    if greedy then Fork (inside, past) else Fork (past, inside)
  in
  let rec compile node next =
    match node with
    | Set ranges -> emit (Consume (ranges, next))
    | Start -> emit (Begin next)
    | End -> emit (Finish next)
    | Boundary { word } -> emit (Between { word; next })
    | Concat parts -> List.fold_left (fun k part -> compile part k) next (List.rev parts)
    | Alt [] -> next
    | Alt branches ->
      (match List.rev_map (fun branch -> compile branch next) branches with
       | [] -> next
       | last :: earlier ->
         List.fold_left (fun k branch -> emit (Fork (branch, k))) last earlier)
    | Group (name, inner) ->
      let slot = List.assoc name slots in
      emit (Mark (slot, compile inner (emit (Mark (slot + 1, next)))))
    | Repeat (inner, _, high, _)
      when expanded_size inner = 0
           && (high <> Some 1 || groups_of ~optional:false inner = []) -> next
    | Repeat (inner, low, high, greedy) ->
      let rec copies n k = if n = 0 then k else copies (n - 1) (compile inner k) in
      (match high with
       | Some high ->
         let rec optional n k =
           if n = 0
           then k
           else optional (n - 1) (emit (fork greedy (compile inner k) next))
         in
         copies low (optional (high - low) next)
       | None ->
         let loop = emit Accept in
         let body = compile inner loop in
         Dynarray.set code loop (fork greedy body next);
         if low = 0 then loop else copies (low - 1) body)
  in
  let start = compile tree (emit Accept) in
  start, Dynarray.to_array code
;;

let is_word c = List.exists (fun (low, high) -> low <= c && c <= high) word

(* Threads run in order of priority, and every instruction runs at most once at
   each scalar boundary. For S expanded instructions, R ranges across them and
   G groups, O((n+1)(SG+R)) time and O(SG) space. *)
let matcher { tree; _ } text =
  let names = List.map (fun group -> group.name) (groups_of ~optional:false tree) in
  let slots = List.mapi (fun i name -> name, (2 * i) + 2) names in
  let start, code = machine slots tree in
  let seen = Array.make (Array.length code) (-1) in
  let length = String.length text in
  let read i =
    if i < length then String.get_utf_8_uchar text i else Uchar.utf_decode_invalid 1
  in
  let position marks slot =
    if marks.(slot + 1) < 0
    then None
    else Some { first = marks.(slot); last = marks.(slot + 1) }
  in
  let found marks =
    { whole = Option.get (position marks 0)
    ; named = List.map (fun (name, slot) -> name, position marks slot) slots
    }
  in
  fun ~from ~after_word ->
    Array.fill seen 0 (Array.length seen) (-1);
    let rec step i after_word threads best =
      let d = read i in
      let c = Uchar.to_int (Uchar.utf_decode_uchar d) in
      let before_word = i < length && is_word c in
      let fresh = Array.make ((2 * List.length slots) + 2) (-1) in
      let threads = if Option.is_none best then threads @ [ start, fresh ] else threads in
      let rec run threads next best =
        match threads with
        | [] -> List.rev next, best
        | (k, _) :: rest when seen.(k) = i -> run rest next best
        | (k, marks) :: rest ->
          seen.(k) <- i;
          let continue k = run ((k, marks) :: rest) next best in
          (match code.(k) with
           | Accept ->
             let marks = Array.copy marks in
             marks.(1) <- i;
             List.rev next, Some marks
           | Begin k -> if i = 0 then continue k else run rest next best
           | Finish k -> if i = length then continue k else run rest next best
           | Between { word; next = k } ->
             if word = (after_word <> before_word) then continue k else run rest next best
           | Fork (a, b) -> run ((a, marks) :: (b, marks) :: rest) next best
           | Mark (slot, k) ->
             let marks = Array.copy marks in
             marks.(slot) <- i;
             run ((k, marks) :: rest) next best
           | Consume (ranges, k) ->
             if
               i < length && List.exists (fun (low, high) -> low <= c && c <= high) ranges
             then run rest ((k, marks) :: next) best
             else run rest next best)
      in
      fresh.(0) <- i;
      let threads, best = run threads [] best in
      if i >= length || (threads = [] && Option.is_some best)
      then Option.map found best
      else step (i + Uchar.utf_decode_length d) before_word threads best
    in
    step from after_word [] None
;;

let first pattern text = matcher pattern text ~from:0 ~after_word:false
let search pattern text = Option.is_some (first pattern text)

let all pattern text =
  let next = matcher pattern text in
  let rec go from found_rev =
    let after_word = from > 0 && is_word (Char.code text.[from - 1]) in
    match next ~from ~after_word with
    | Some found when found.whole.last > found.whole.first ->
      go found.whole.last (found :: found_rev)
    | Some _ | None -> List.rev found_rev
  in
  go 0 []
;;

type level =
  | Alternative
  | Sequence
  | Operand

let written ~groups dialect pattern =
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
  let group ?(opening = "(?:") f =
    add opening;
    f ();
    add ")"
  in
  let rec node level pattern =
    match level, pattern with
    | level, Concat [ part ] -> node level part
    | level, Group (_, inner) when not groups -> node level inner
    | _, Group (name, inner) ->
      let opening =
        match dialect with
        | Icu -> "("
        | Rust -> Printf.sprintf "(?<%s>" name
        | Python -> Printf.sprintf "(?P<%s>" name
      in
      group ~opening (fun () -> node Alternative inner)
    | Operand, (Start | End | Boundary _ | Alt _ | Repeat _ | Concat _) | Sequence, Alt _
      -> group (fun () -> node Alternative pattern)
    | _, Set ranges -> set ranges
    | _, Start -> add "^"
    | _, End ->
      add
        (match dialect with
         | Icu | Rust -> "\\z"
         | Python -> "\\Z")
    | _, Boundary { word } ->
      add
        (match dialect, word with
         | Rust, true -> {|(?-u:\b)|}
         | Rust, false -> {|(?-u:\B)|}
         | Python, true -> {|(?a:\b)|}
         | Python, false -> {|(?a:\B)|}
         | Icu, true ->
           "(?:(?<=[0-9A-Z_a-z])(?![0-9A-Z_a-z])|(?<![0-9A-Z_a-z])(?=[0-9A-Z_a-z]))"
         | Icu, false ->
           "(?:(?<=[0-9A-Z_a-z])(?=[0-9A-Z_a-z])|(?<![0-9A-Z_a-z])(?![0-9A-Z_a-z]))")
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
  node Alternative pattern;
  (* stringr rejects an empty pattern, even though ICU accepts an empty group. *)
  if dialect = Icu && Buffer.length b = 0 then "(?:)" else Buffer.contents b
;;

let lower dialect { tree; _ } = written ~groups:false dialect tree

let capture dialect ~whole { tree; _ } =
  written ~groups:true dialect (if whole then Group (whole_match, tree) else tree)
;;
