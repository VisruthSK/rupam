type shorthand =
  | Digit
  | Word
  | Space

type item =
  | Range of int * int
  | Shorthand of shorthand * bool

type t =
  | Char of int
  | Any
  | Class of bool * item list
  | Start
  | End
  | Concat of t list
  | Alt of t list
  | Repeat of t * int * int option * bool

exception Invalid of string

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
        digits ((n * 10) + Char.code d - Char.code '0')
      | _ -> n
    in
    if Option.fold ~none:false ~some:(fun c -> c >= '0' && c <= '9') (peek ())
    then Some (digits 0)
    else None
  in
  let single c = Range (c, c) in
  let escape () =
    let c = next () in
    match ascii c with
    | 'd' -> Shorthand (Digit, false)
    | 'D' -> Shorthand (Digit, true)
    | 'w' -> Shorthand (Word, false)
    | 'W' -> Shorthand (Word, true)
    | 's' -> Shorthand (Space, false)
    | 'S' -> Shorthand (Space, true)
    | 'n' -> single 0x0A
    | 't' -> single 0x09
    | 'r' -> single 0x0D
    | 'f' -> single 0x0C
    | 'v' -> single 0x0B
    | '1' .. '9' -> fail "backreferences are not supported"
    | 'a' .. 'z' | 'A' .. 'Z' | '0' ->
      fail (Printf.sprintf "\\%c is not an escape" (ascii c))
    | _ -> single c
  in
  let member () =
    let c = next () in
    if ascii c = '\\' then escape () else single c
  in
  let item () =
    match member () with
    | Range (low, _)
      when peek () = Some '-' && !i + 1 < Array.length p && ascii p.(!i + 1) <> ']' ->
      incr i;
      (match member () with
       | Range (high, _) when low <= high -> Range (low, high)
       | Range _ -> fail "a class range runs backwards"
       | Shorthand _ -> fail "a class range cannot end in a shorthand")
    | item -> item
  in
  let set () =
    let negated = eat '^' in
    let rec items acc =
      match peek () with
      | None -> fail "a character class is not closed"
      | Some ']' when acc <> [] ->
        incr i;
        List.rev acc
      | Some _ -> items (item () :: acc)
    in
    Class (negated, items [])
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
       | _ -> Repeat (a, low, high, greedy))
  and atom () =
    let c = next () in
    match ascii c with
    | '(' -> group ()
    | '[' -> set ()
    | '.' -> Any
    | '^' -> Start
    | '$' -> End
    | '\\' ->
      (match escape () with
       | Range (c, _) -> Char c
       | shorthand -> Class (false, [ shorthand ]))
    | '*' | '+' | '?' | '{' -> fail "a repetition repeats nothing"
    | _ -> Char c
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
    | pattern when !i = Array.length p -> Ok pattern
    | _ -> Error "a closing parenthesis has no opening one"
    | exception Invalid message -> Error message)
;;

let within shorthand c =
  match shorthand with
  | Digit -> c >= 0x30 && c <= 0x39
  | Word ->
    (c >= 0x30 && c <= 0x39)
    || (c >= 0x41 && c <= 0x5A)
    || (c >= 0x61 && c <= 0x7A)
    || c = 0x5F
  | Space -> c = 0x20 || (c >= 0x09 && c <= 0x0D)
;;

let contains c = function
  | Range (low, high) -> low <= c && c <= high
  | Shorthand (s, negated) -> within s c <> negated
;;

let search pattern text =
  let p = code_points text in
  let n = Array.length p in
  let rec at pattern i k =
    match pattern with
    | Char c -> i < n && p.(i) = c && k (i + 1)
    | Any -> i < n && p.(i) <> 0x0A && k (i + 1)
    | Class (negated, items) ->
      i < n && List.exists (contains p.(i)) items <> negated && k (i + 1)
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
  Seq.exists (fun i -> at pattern i (fun _ -> true)) (Seq.init (n + 1) Fun.id)
;;
