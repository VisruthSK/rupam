type scalar =
  | Int
  | Float
  | Bool
  | Text
  | Date

type value =
  | Missing
  | Integer of int
  | Real of float
  | Logical of bool
  | Chars of string
  | Day of int

type column =
  { name : string
  ; scalar : scalar
  ; optional : bool
  }

type table =
  { file : string
  ; columns : column list
  ; rows : value list list
  }

type policy =
  | Skip
  | Keep
  | Error

type reduction =
  | Sum
  | Product
  | Mean
  | Min
  | Max
  | Median
  | Distinct
  | Rows

type binary =
  | Add
  | Sub
  | Mul
  | Div
  | Less
  | Less_equal
  | Equal
  | Not_equal
  | And
  | Or

type expr =
  { form : form
  ; result : scalar
  ; nullable : bool
  }

and form =
  | Column of string
  | Literal of value
  | Binary of binary * expr * expr
  | Not of expr
  | Negate of expr
  | If of expr * expr * expr
  | Coalesce of expr * expr
  | Call of string * expr list
  | Shift of expr * int
  | Reduce of reduction * expr option

type join =
  | Inner
  | Left
  | Right
  | Full
  | Semi
  | Anti

type relationship =
  | One_to_one
  | One_to_many
  | Many_to_one
  | Many_to_many

type coverage =
  | Unchecked
  | Covered

type joining =
  { kind : join
  ; right : table
  ; key : string
  ; missing : policy option
  ; relationship : relationship
  ; coverage : coverage
  }

type verb =
  | Filter of expr * policy option
  | Mutate of (string * expr) list * string list * policy option
  | Across of string list * string * string list * policy option
  | Select of string list
  | Rename of (string * string) list
  | Arrange of (string * bool) list
  | Distinct of string list * policy option
  | Count of string list * policy option
  | Summarize of (string * expr) list * string list * policy option
  | Join of joining
  | Assert_key of string list
  | Head of int
  | Pivot_longer of string list * string * string
  | Pivot_wider of string * string * string list

type program =
  { input : table
  ; verbs : verb list
  }

type ordering =
  | Unordered
  | Sorted of string list

let scalar_name : scalar -> string = function
  | Int -> "Int"
  | Float -> "Float"
  | Bool -> "Bool"
  | Text -> "String"
  | Date -> "Date"
;;

let civil days =
  let z = days + 719468 in
  let era = (if z >= 0 then z else z - 146096) / 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  let y = yoe + (era * 400) + if m <= 2 then 1 else 0 in
  Printf.sprintf "%04d-%02d-%02d" y m d
;;

let shortest f =
  List.find
    (fun s -> float_of_string s = f)
    [ Printf.sprintf "%.15g" f; Printf.sprintf "%.16g" f; Printf.sprintf "%.17g" f ]
;;

let float_literal f =
  let text = shortest f in
  if String.exists (fun c -> c = '.' || c = 'e' || c = 'n' || c = 'i') text
  then text
  else text ^ ".0"
;;

let negative text =
  if String.length text > 0 && text.[0] = '-' then "(" ^ text ^ ")" else text
;;

let literal = function
  | Missing -> "None"
  | Integer i -> negative (string_of_int i)
  | Real f -> negative (float_literal f)
  | Logical b -> if b then "TRUE" else "FALSE"
  | Chars s -> Rupam.Syntax.literal_text (Text s)
  | Day d -> "d\"" ^ civil d ^ "\""
;;

let operator = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Less -> "<"
  | Less_equal -> "<="
  | Equal -> "=="
  | Not_equal -> "!="
  | And -> "and"
  | Or -> "or"
;;

let reduction_name = function
  | Sum -> "sum"
  | Product -> "prod"
  | Mean -> "mean"
  | Min -> "min"
  | Max -> "max"
  | Median -> "median"
  | Distinct -> "n_distinct"
  | Rows -> "n"
;;

let rec expression e =
  match e.form with
  | Column n -> n
  | Literal v -> literal v
  | Binary (op, a, b) -> "(" ^ expression a ^ " " ^ operator op ^ " " ^ expression b ^ ")"
  | Not a -> "(not " ^ expression a ^ ")"
  | Negate a -> "(-" ^ expression a ^ ")"
  | If (c, a, b) ->
    "(if (" ^ expression c ^ ") " ^ expression a ^ " else " ^ expression b ^ ")"
  | Coalesce (a, b) -> "coalesce(" ^ expression a ^ ", " ^ expression b ^ ")"
  | Call (f, args) -> f ^ "(" ^ String.concat ", " (List.map expression args) ^ ")"
  | Shift (d, n) -> "(" ^ expression d ^ " + days(" ^ literal (Integer n) ^ "))"
  | Reduce (r, x) ->
    reduction_name r ^ "(" ^ Option.fold ~none:"" ~some:expression x ^ ")"
;;

let policy_name = function
  | Skip -> "skip"
  | Keep -> "keep"
  | Error -> "error"
;;

let options ?(by = []) policy =
  (match by with
   | [] -> []
   | [ key ] -> [ "by = " ^ key ]
   | keys -> [ "by = [" ^ String.concat ", " keys ^ "]" ])
  @ Option.to_list (Option.map (fun p -> "missing = " ^ policy_name p) policy)
;;

let schema t =
  "{"
  ^ String.concat
      ", "
      (List.map
         (fun c -> c.name ^ ": " ^ scalar_name c.scalar ^ if c.optional then "?" else "")
         t.columns)
  ^ "}"
;;

let read t = Printf.sprintf "read_csv(%S, schema = %s)" t.file (schema t)
let arguments parts = "(" ^ String.concat ", " parts ^ ")"
let binding (n, e) = n ^ " := " ^ expression e

let join_name = function
  | Inner -> "inner_join"
  | Left -> "left_join"
  | Right -> "right_join"
  | Full -> "full_join"
  | Semi -> "semi_join"
  | Anti -> "anti_join"
;;

let relationship_name = function
  | One_to_one -> "one_to_one"
  | One_to_many -> "one_to_many"
  | Many_to_one -> "many_to_one"
  | Many_to_many -> "many_to_many"
;;

let verb_name v =
  match v with
  | Join { kind; _ } -> join_name kind
  | Filter _ -> "filter"
  | Mutate (_, [], _) -> "mutate"
  | Mutate _ -> "grouped mutate"
  | Across _ -> "across"
  | Select _ -> "select"
  | Rename _ -> "rename"
  | Arrange _ -> "arrange"
  | Distinct _ -> "distinct"
  | Count _ -> "count"
  | Summarize (_, [], _) -> "summarize"
  | Summarize _ -> "grouped summarize"
  | Assert_key _ -> "assert_key"
  | Head _ -> "slice_head"
  | Pivot_longer _ -> "pivot_longer"
  | Pivot_wider _ -> "pivot_wider"
;;

let verb_names =
  [ "filter"
  ; "mutate"
  ; "grouped mutate"
  ; "across"
  ; "select"
  ; "rename"
  ; "arrange"
  ; "distinct"
  ; "count"
  ; "summarize"
  ; "grouped summarize"
  ; "inner_join"
  ; "left_join"
  ; "right_join"
  ; "full_join"
  ; "semi_join"
  ; "anti_join"
  ; "assert_key"
  ; "slice_head"
  ; "pivot_longer"
  ; "pivot_wider"
  ]
;;

let verb = function
  | Filter (p, policy) -> "filter" ^ arguments (expression p :: options policy)
  | Mutate (bindings, by, policy) ->
    "mutate" ^ arguments (List.map binding bindings @ options ~by policy)
  | Across (columns, f, by, policy) ->
    let across = Printf.sprintf "across([%s], %s)" (String.concat ", " columns) f in
    "mutate" ^ arguments (across :: options ~by policy)
  | Select columns -> "select" ^ arguments columns
  | Rename pairs -> "rename" ^ arguments (List.map (fun (n, o) -> n ^ " := " ^ o) pairs)
  | Arrange keys ->
    "arrange"
    ^ arguments (List.map (fun (k, d) -> if d then "desc(" ^ k ^ ")" else k) keys)
  | Distinct (keys, policy) -> "distinct" ^ arguments (keys @ options policy)
  | Count (keys, policy) -> "count" ^ arguments (keys @ options policy)
  | Summarize (bindings, by, policy) ->
    "summarize" ^ arguments (List.map binding bindings @ options ~by policy)
  | Join { kind; right; key; missing; relationship; coverage } ->
    join_name kind
    ^ arguments
        ((read right :: options ~by:[ key ] missing)
         @ (match kind with
            | Semi | Anti -> []
            | Inner | Left | Right | Full ->
              [ "relationship = " ^ relationship_name relationship ])
         @
         match coverage with
         | Unchecked -> []
         | Covered -> [ "unmatched = error" ])
  | Assert_key keys -> "assert_key" ^ arguments keys
  | Head n -> Printf.sprintf "slice_head(n = %d)" n
  | Pivot_longer (columns, names_to, values_to) ->
    Printf.sprintf
      "pivot_longer(cols = [%s], names_to := %s, values_to := %s)"
      (String.concat ", " columns)
      names_to
      values_to
  | Pivot_wider (names_from, values_from, levels) ->
    Printf.sprintf
      "pivot_wider(names_from = %s, values_from = %s, levels = [%s])"
      names_from
      values_from
      (String.concat ", " (List.map (fun l -> "\"" ^ l ^ "\"") levels))
;;

let source p =
  "t := " ^ String.concat " |> " (read p.input :: List.map verb p.verbs) ^ "\n"
;;

let tables p =
  p.input
  :: List.filter_map
       (function
         | Join { right; _ } -> Some right
         | _ -> None)
       p.verbs
;;

let cell scalar position = function
  | Missing -> if scalar = Float && position mod 3 = 0 then "NaN" else ""
  | Integer i -> string_of_int i
  | Real f -> shortest f
  | Logical b -> if b then "TRUE" else "FALSE"
  | Chars s -> "\"" ^ String.concat "\"\"" (String.split_on_char '"' s) ^ "\""
  | Day d -> civil d
;;

let csv t =
  let header = String.concat "," (List.map (fun c -> c.name) t.columns) in
  let row i values =
    String.concat
      ","
      (List.mapi
         (fun j (c, v) -> cell c.scalar (i + j) v)
         (List.combine t.columns values))
  in
  String.concat "\n" (header :: List.mapi row t.rows) ^ "\n"
;;

let mentions keys names = List.exists (fun k -> List.mem k names) keys

let ordering p =
  List.fold_left
    (fun order v ->
       match order, v with
       | _, Arrange keys -> Sorted (List.map fst keys)
       | Unordered, _ -> Unordered
       | Sorted _, (Filter _ | Join { kind = Semi | Anti; _ } | Assert_key _ | Head _) ->
         order
       | Sorted keys, Mutate (bindings, _, _) ->
         if mentions keys (List.map fst bindings) then Unordered else order
       | Sorted keys, Across (columns, _, _, _) ->
         if mentions keys columns then Unordered else order
       | Sorted keys, Select columns ->
         if List.for_all (fun k -> List.mem k columns) keys then order else Unordered
       | Sorted keys, Rename pairs ->
         Sorted
           (List.map
              (fun k ->
                 match List.find_opt (fun (_, o) -> o = k) pairs with
                 | Some (n, _) -> n
                 | None -> k)
              keys)
       | ( Sorted _
         , (Distinct _ | Count _ | Summarize _ | Join _ | Pivot_longer _ | Pivot_wider _)
         ) -> Unordered)
    Unordered
    p.verbs
;;

let write ~directory p =
  List.iter
    (fun t ->
       Out_channel.with_open_bin (Filename.concat directory t.file) (fun oc ->
         output_string oc (csv t)))
    (tables p)
;;

let children e =
  match e.form with
  | Column _ | Literal _ -> []
  | Binary (_, a, b) | Coalesce (a, b) -> [ a; b ]
  | Not a | Negate a | Shift (a, _) -> [ a ]
  | If (c, a, b) -> [ c; a; b ]
  | Call (_, args) -> args
  | Reduce (_, x) -> Option.to_list x
;;

let rebuild e parts =
  let form =
    match e.form, parts with
    | Binary (op, _, _), [ a; b ] -> Binary (op, a, b)
    | Coalesce _, [ a; b ] -> Coalesce (a, b)
    | Not _, [ a ] -> Not a
    | Negate _, [ a ] -> Negate a
    | Shift (_, n), [ a ] -> Shift (a, n)
    | If _, [ c; a; b ] -> If (c, a, b)
    | Call (f, _), args -> Call (f, args)
    | Reduce (r, Some _), [ x ] -> Reduce (r, Some x)
    | form, _ -> form
  in
  { e with form }
;;

let rec subexpressions e = e :: List.concat_map subexpressions (children e)

let columns e =
  List.fold_left
    (fun names sub ->
       match sub.form with
       | Column n when not (List.mem n names) -> names @ [ n ]
       | _ -> names)
    []
    (subexpressions e)
;;

let replace_nth n replacement e =
  let position = ref (-1) in
  let rec go e =
    incr position;
    if !position = n
    then replacement
    else (
      let parts = List.map go (children e) in
      rebuild e parts)
  in
  go e
;;

let helper_name = "extracted"

let expression_sites = function
  | Filter (p, _) -> [ p ]
  | Mutate (bindings, _, _) | Summarize (bindings, _, _) -> List.map snd bindings
  | Across _
  | Select _
  | Rename _
  | Arrange _
  | Distinct _
  | Count _
  | Join _
  | Assert_key _
  | Head _
  | Pivot_longer _
  | Pivot_wider _ -> []
;;

let with_sites verb sites =
  match verb, sites with
  | Filter (_, policy), [ p ] -> Filter (p, policy)
  | Mutate (bindings, by, policy), es ->
    Mutate (List.map2 (fun (n, _) e -> n, e) bindings es, by, policy)
  | Summarize (bindings, by, policy), es ->
    Summarize (List.map2 (fun (n, _) e -> n, e) bindings es, by, policy)
  | verb, _ -> verb
;;

let extractions p =
  List.concat
    (List.mapi
       (fun v verb ->
          let sites = expression_sites verb in
          List.concat
            (List.mapi
               (fun s site ->
                  List.concat
                    (List.mapi
                       (fun k sub ->
                          match sub.form, columns sub with
                          | Column _, _ | _, [] -> []
                          | _, parameters ->
                            let call =
                              { sub with
                                form =
                                  Call
                                    ( helper_name
                                    , List.map
                                        (fun n ->
                                           { form = Column n
                                           ; result = sub.result
                                           ; nullable = sub.nullable
                                           })
                                        parameters )
                              }
                            in
                            let sites =
                              List.mapi
                                (fun i e -> if i = s then replace_nth k call e else e)
                                sites
                            in
                            let definition =
                              Printf.sprintf
                                "%s(%s) := %s"
                                helper_name
                                (String.concat ", " parameters)
                                (expression sub)
                            in
                            [ ( definition
                              , { p with
                                  verbs =
                                    List.mapi
                                      (fun i w -> if i = v then with_sites w sites else w)
                                      p.verbs
                                } )
                            ])
                       (subexpressions site)))
               sites))
       p.verbs)
;;

let rec without i = function
  | [] -> []
  | x :: rest -> if i = 0 then rest else x :: without (i - 1) rest
;;

let removals xs = Seq.init (List.length xs) (fun i -> without i xs)

let default (scalar : scalar) : value =
  match scalar with
  | Int -> Integer 0
  | Float -> Real 0.
  | Bool -> Logical false
  | Text -> Chars ""
  | Date -> Day 0
;;

let rec smaller e =
  let same (x : expr) = x.result = e.result && ((not x.nullable) || e.nullable) in
  let parts =
    match e.form with
    | Column _ | Literal _ | Reduce (Rows, _) -> []
    | Binary (_, a, b) | Coalesce (a, b) -> [ a; b ]
    | Not a | Negate a | Shift (a, _) -> [ a ]
    | If (c, a, b) -> [ c; a; b ]
    | Call (_, args) -> args
    | Reduce (_, x) -> Option.to_list x
  in
  let leaf =
    match e.form with
    | Literal _ | Reduce _ -> Seq.empty
    | _ -> Seq.return { e with form = Literal (default e.result); nullable = false }
  in
  let rebuilt =
    match e.form with
    | Binary (op, a, b) ->
      Seq.append
        (Seq.map (fun a -> { e with form = Binary (op, a, b) }) (smaller a))
        (Seq.map (fun b -> { e with form = Binary (op, a, b) }) (smaller b))
    | If (c, a, b) ->
      Seq.append
        (Seq.map (fun a -> { e with form = If (c, a, b) }) (smaller a))
        (Seq.map (fun b -> { e with form = If (c, a, b) }) (smaller b))
    | _ -> Seq.empty
  in
  Seq.append leaf (Seq.append (List.to_seq (List.filter same parts)) rebuilt)
;;

let shrink_bindings bindings =
  Seq.append
    (if List.length bindings > 1 then removals bindings else Seq.empty)
    (Seq.concat
       (Seq.mapi
          (fun i (n, e) ->
             Seq.map
               (fun e -> List.mapi (fun j b -> if i = j then n, e else b) bindings)
               (smaller e))
          (List.to_seq bindings)))
;;

let shrink_verb = function
  | Filter (p, policy) -> Seq.map (fun p -> Filter (p, policy)) (smaller p)
  | Mutate (bindings, by, policy) ->
    Seq.map (fun b -> Mutate (b, by, policy)) (shrink_bindings bindings)
  | Summarize (bindings, by, policy) ->
    Seq.map (fun b -> Summarize (b, by, policy)) (shrink_bindings bindings)
  | Join j ->
    Seq.append
      (match j.coverage with
       | Covered -> Seq.return (Join { j with coverage = Unchecked })
       | Unchecked -> Seq.empty)
      (Seq.map
         (fun rows -> Join { j with right = { j.right with rows } })
         (removals j.right.rows))
  | Across (columns, f, by, policy) ->
    Seq.filter_map
      (fun columns ->
         if columns = [] then None else Some (Across (columns, f, by, policy)))
      (removals columns)
  | Select _
  | Rename _
  | Arrange _
  | Distinct _
  | Count _
  | Assert_key _
  | Head _
  | Pivot_longer _
  | Pivot_wider _ -> Seq.empty
;;

let shrink p yield =
  let candidates =
    Seq.append
      (Seq.map (fun verbs -> { p with verbs }) (removals p.verbs))
      (Seq.append
         (Seq.map
            (fun rows -> { p with input = { p.input with rows } })
            (removals p.input.rows))
         (Seq.concat
            (Seq.mapi
               (fun i v ->
                  Seq.map
                    (fun v ->
                       { p with
                         verbs = List.mapi (fun j w -> if i = j then v else w) p.verbs
                       })
                    (shrink_verb v))
               (List.to_seq p.verbs))))
  in
  Seq.iter yield candidates
;;
