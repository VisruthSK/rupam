open Rupam
open Rupam_native
module G = QCheck.Gen

type outcome =
  | Value of string
  | Rows of string list * string list list
  | Failed

let ( let* ) = G.( >>= )
let pick xs = G.oneof_list xs
let call name args = name ^ "(" ^ String.concat ", " args ^ ")"
let binary op a b = "(" ^ a ^ " " ^ op ^ " " ^ b ^ ")"

let rec int depth =
  let leaf = G.map string_of_int (G.int_range (-20) 20) in
  if depth = 0
  then leaf
  else (
    let sub = int (depth - 1) in
    G.oneof
      [ leaf
      ; G.map3 binary (pick [ "+"; "-"; "*" ]) sub sub
      ; G.map (fun a -> call "abs" [ a ]) sub
      ; G.map3 (fun f a b -> call f [ a; b ]) (pick [ "pmin"; "pmax" ]) sub sub
      ; G.map3
          (fun c a b -> "if (" ^ c ^ ") " ^ a ^ " else " ^ b)
          (bool (depth - 1))
          sub
          sub
      ; G.map (fun xs -> call "length" [ xs ]) (ints (depth - 1))
      ; G.map (fun xs -> call "reduce" [ xs; "0"; "fn(a, v) a + v" ]) (ints (depth - 1))
      ; G.map (fun a -> call "coalesce" [ "None"; a ]) sub
      ; G.map2
          (fun f d -> call f [ d ])
          (pick [ "year"; "month"; "day"; "wday"; "yday" ])
          (date (depth - 1))
      ; G.map2 (fun a b -> binary "-" a b) (date (depth - 1)) (date (depth - 1))
      ])

and float depth =
  let leaf =
    G.map (fun n -> Printf.sprintf "%.2f" (float_of_int n /. 4.)) (G.int_range (-40) 40)
  in
  if depth = 0
  then leaf
  else (
    let sub = float (depth - 1) in
    G.oneof
      [ leaf
      ; G.map3 binary (pick [ "+"; "-"; "*" ]) sub sub
      ; G.map2 (fun a d -> call "round" [ a; string_of_int d ]) sub (G.int_range 0 2)
      ; G.map (fun a -> call "sqrt" [ call "abs" [ a ] ]) sub
      ; G.map (fun a -> binary "*" a "1.0") (int (depth - 1))
      ])

and bool depth =
  let leaf = pick [ "TRUE"; "FALSE" ] in
  if depth = 0
  then leaf
  else (
    let sub = bool (depth - 1) in
    G.oneof
      [ leaf
      ; G.map3 binary (pick [ "<"; "<="; "=="; "!=" ]) (int (depth - 1)) (int (depth - 1))
      ; G.map (fun a -> "(not " ^ a ^ ")") sub
      ; G.map3 binary (pick [ "and"; "or" ]) sub sub
      ; G.map2
          (fun s p -> call "str_detect" [ s; p ])
          (text (depth - 1))
          (pick [ {|"o"|}; {|"^b"|} ])
      ])

and date depth =
  let leaf =
    G.map3
      (fun y m d -> Printf.sprintf {|d"%04d-%02d-%02d"|} y m d)
      (G.int_range 1999 2030)
      (G.int_range 1 12)
      (G.int_range 1 28)
  in
  if depth = 0
  then leaf
  else (
    let sub = date (depth - 1) in
    G.oneof
      [ leaf
      ; G.map3
          binary
          (pick [ "+"; "-" ])
          sub
          (G.map (fun n -> call "months" [ string_of_int n ]) (G.int_range (-30) 30))
      ; G.map3
          binary
          (pick [ "+"; "-" ])
          sub
          (G.map (fun n -> call "days" [ string_of_int n ]) (G.int_range (-400) 400))
      ; G.map2
          (fun d u -> call "floor_date" [ d; u ])
          sub
          (pick [ {|"year"|}; {|"month"|}; {|"week"|} ])
      ])

and text depth =
  let leaf = pick [ {|"foo"|}; {|"Bar"|}; {|"  baz "|}; {|""|} ] in
  if depth = 0
  then leaf
  else
    G.oneof
      [ leaf
      ; G.map2
          (fun f s -> call f [ s ])
          (pick [ "str_to_upper"; "str_to_lower"; "str_trim" ])
          (text (depth - 1))
      ; G.map3
          (fun f s (p, r) -> call f [ s; p; r ])
          (pick [ "str_replace"; "str_replace_all" ])
          (text (depth - 1))
          (G.pair
             (pick
                [ {|r"(?<y>o|a)(?<m>o)?"|}
                ; {|r"\b(?<y>\w)(?<m>\w+)?"|}
                ; {|r"^(?<y>.)|(?<m>.)$"|}
                ])
             (pick
                [ {|"$0\\1"|}
                ; {|fn(d) "<{d.y ?? "-"}|{d.m ?? ""}>"|}
                ; {|fn(d) str_to_upper(d.match)|}
                ]))
      ]

and ints depth =
  let literal =
    G.map
      (fun xs -> "[" ^ String.concat ", " xs ^ "]")
      (G.list_size (G.int_range 0 5) (int 0))
  in
  if depth = 0
  then literal
  else (
    let sub = ints (depth - 1) in
    G.oneof
      [ literal
      ; G.map2 (fun f xs -> call f [ xs ]) (pick [ "sort"; "rev"; "unique" ]) sub
      ; G.map (fun xs -> call "map" [ xs; "fn(v) v * 2" ]) sub
      ; G.map (fun xs -> call "keep" [ xs; "fn(v) v > 0" ]) sub
      ; G.map3
          (fun a b s -> call "seq" [ a; b; s ])
          (int 0)
          (int 0)
          (pick [ "1"; "2"; "-1"; "-3" ])
      ])
;;

let scalar =
  let* parts =
    G.list_size
      (G.int_range 1 4)
      (G.oneof [ int 3; float 3; bool 3; text 2; ints 2; date 2 ])
  in
  G.return
    (match parts with
     | [ one ] -> one
     | parts -> "(" ^ String.concat ", " parts ^ ")")
;;

let pipeline =
  let stage =
    pick
      [ "filter(x > 0, missing = skip)"
      ; "filter(some(y))"
      ; "filter(g != \"b\")"
      ; "mutate(z := x * 3 + 1)"
      ; "mutate(w := coalesce(y, 0.0) * 2.0)"
      ; "mutate(u := str_to_upper(coalesce(s, \"none\")))"
      ; "mutate(e := d + months(1), f := floor_date(d, \"week\"), k := d - \
         d\"2025-01-01\", q := wday(d))"
      ; "filter(d >= d\"2025-01-01\", missing = skip)"
      ; "mutate(centered := y - mean(y, missing = skip), by = g)"
      ; "mutate(c := if (x > 0) sum(x, missing = skip) else 0, by = g)"
      ; "left_join(read_csv(\"labels.csv\"), by = g, missing = skip, relationship = \
         many_to_one)"
      ]
  in
  let* stages = G.list_size (G.int_range 0 4) stage in
  let* order = pick [ []; [ "arrange(g, x)" ]; [ "arrange(desc(y))" ] ] in
  let* last =
    pick
      [ []
      ; [ "select(g, x)" ]
      ; [ "summarize(n := n(), total := sum(x, missing = skip), by = g)" ]
      ; [ "summarize(mean_y := mean(y, missing = skip))" ]
      ]
  in
  G.return (String.concat " |> " ({|read_csv("small.csv")|} :: (stages @ order @ last)))
;;

let helpers =
  let body depth =
    let rec go depth =
      let leaf = pick [ "x"; "x"; "1.5"; "2" ] in
      if depth = 0
      then leaf
      else (
        let sub = go (depth - 1) in
        G.oneof
          [ leaf
          ; G.map2 (fun a b -> binary "+" a b) sub sub
          ; G.map2 (fun a b -> binary "*" a b) sub sub
          ; G.map (fun a -> binary "-" a "mean(x)") sub
          ; G.map (fun a -> call "coalesce" [ a; "0.0" ]) sub
          ; G.map (fun a -> "if (x > 0) " ^ a ^ " else 0.0") sub
          ])
    in
    go depth
  in
  let* first = body 2 in
  let* uses =
    G.list_size
      (G.int_range 1 3)
      (pick
         [ (fun h -> h ^ "(x) * 2.0")
         ; (fun h -> h ^ "(x) - mean(" ^ h ^ "(x))")
         ; (fun h -> "apply(" ^ h ^ ", x) + 1.0")
         ; (fun h -> "coalesce(" ^ h ^ "(x), 0.0)")
         ])
  in
  let chain =
    List.mapi
      (fun i use ->
         Printf.sprintf "h%d(x) := %s\n" (i + 1) (use (Printf.sprintf "h%d" i)))
      uses
  in
  let last = Printf.sprintf "h%d" (List.length uses) in
  let* verb =
    pick
      [ Printf.sprintf "mutate(z := %s(coalesce(y, 0.0)))" last
      ; Printf.sprintf "mutate(z := %s(coalesce(y, 0.0)), by = g)" last
      ; Printf.sprintf
          "summarize(z := sum(%s(coalesce(y, 0.0)), missing = skip), by = g)"
          last
      ; Printf.sprintf "summarize(z := mean(%s(y), missing = skip), missing = skip)" last
      ]
  in
  G.return
    ( "apply(f, v) := f(v)\nh0(x) := " ^ first ^ "\n" ^ String.concat "" chain
    , {|read_csv("small.csv") |> |} ^ verb ^ " |> select(z)" )
;;

let defined =
  let entry =
    G.oneof_weighted
      [ 1, G.return "None"
      ; ( 4
        , G.map
            (fun n -> Printf.sprintf "%.1f" (float_of_int n /. 10.))
            (G.int_range (-90) 90) )
      ]
  in
  let name = pick (List.map (fun (d : Definition.t) -> d.name) Definition.all) in
  let policy = pick [ "skip"; "keep" ] in
  let reduce name policy x = call name [ x; "missing = " ^ policy ] in
  let vector =
    let* entries = G.list_size (G.int_range 0 6) entry in
    let entries =
      Printf.sprintf
        "keep([%s], fn(v) coalesce(v, 0.0) < 100.0)"
        (String.concat ", " ("100.0" :: "None" :: entries))
    in
    let* values =
      pick [ entries; "keep([100.0], fn(v) v < 100.0)"; "[2.5]"; "[None, 2.5]" ]
    in
    G.map2
      (fun name policy -> Printf.sprintf "Table([{z = %s}])" (reduce name policy values))
      name
      policy
  in
  let column =
    let* random =
      G.list_size (G.int_range 0 12) (G.pair (pick [ "a"; "b"; "c" ]) entry)
    in
    let rows =
      [ "one", "1.5"; "none", "None"; "none", "None"; "some", "0.1"; "some", "None" ]
      @ random
      |> List.map (fun (g, x) -> Printf.sprintf "{g = \"%s\", x = %s}" g x)
    in
    let* kept = pick [ ""; ""; " |> filter(g == \"nowhere\")" ] in
    let* name = name in
    let* policy = policy in
    let z = "z := " ^ reduce name policy "x" in
    G.map
      (fun verb ->
         Printf.sprintf "Table([%s])%s |> %s" (String.concat ", " rows) kept verb)
      (pick
         [ "summarize(" ^ z ^ ", by = g) |> arrange(g)"
         ; "summarize(" ^ z ^ ")"
         ; "mutate(" ^ z ^ ", by = g) |> select(g, z)"
         ; "mutate(" ^ z ^ ") |> select(g, z)"
         ])
  in
  G.oneof_weighted [ 1, vector; 2, column ]
;;

type body =
  | Parameter
  | Literal of string
  | Operator of string * body * body
  | Centered of body
  | Fallback of body
  | Positive of body

let rec body depth =
  let leaf =
    G.oneof [ G.return Parameter; G.map (fun l -> Literal l) (pick [ "1.5"; "2" ]) ]
  in
  if depth = 0
  then leaf
  else (
    let sub = body (depth - 1) in
    G.oneof
      [ leaf
      ; G.map3 (fun op a b -> Operator (op, a, b)) (pick [ "+"; "*" ]) sub sub
      ; G.map (fun a -> Centered a) sub
      ; G.map (fun a -> Fallback a) sub
      ; G.map (fun a -> Positive a) sub
      ])
;;

let rec render argument = function
  | Parameter -> argument
  | Literal l -> l
  | Operator (op, a, b) -> binary op (render argument a) (render argument b)
  | Centered a -> binary "-" (render argument a) (call "mean" [ argument ])
  | Fallback a -> call "coalesce" [ render argument a; "0.0" ]
  | Positive a -> "if (" ^ argument ^ " > 0) " ^ render argument a ^ " else 0.0"
;;

let rec swapped = function
  | (Parameter | Literal _) as leaf -> leaf
  | Operator (op, a, b) -> Operator (op, swapped b, swapped a)
  | Centered a -> Centered (swapped a)
  | Fallback a -> Fallback (swapped a)
  | Positive a -> Positive (swapped a)
;;

let extraction =
  let* b = body 3 in
  let* table, argument, context =
    pick
      [ (true, "y", fun e -> "mutate(z := " ^ e ^ ", missing = skip)")
      ; (true, "coalesce(y, 0.0)", fun e -> "mutate(z := " ^ e ^ ", by = g)")
      ; (true, "x", fun e -> "mutate(z := " ^ e ^ ", by = g, missing = skip)")
      ; (true, "y", fun e -> "summarize(z := sum(" ^ e ^ "), by = g, missing = skip)")
      ; (true, "2.5", fun e -> "mutate(z := " ^ e ^ ")")
      ; false, "[1.0, 2.0, 4.0]", Fun.id
      ; false, "2.5", Fun.id
      ; false, "Some(2.5)", Fun.id
      ]
  in
  let source e =
    if table then {|read_csv("small.csv") |> |} ^ context e ^ " |> select(z)" else e
  in
  G.return
    (b, table, source (call "f" [ argument ]), source (render ("(" ^ argument ^ ")") b))
;;

let signature source =
  match
    Elaborate.program
      (Elaborate.environment ~inputs:Native.inputs ~directory:"." ~strict:true ())
      (Frontend.read source)
  with
  | env, _ -> String.concat "\n" (List.map (fun (_, _, d) -> d) (Scope.bindings env))
  | exception Diagnostic.Error d -> Diagnostic.name d.code
;;

let reference source =
  match
    let items =
      snd
        (Elaborate.program
           (Elaborate.environment ~inputs:Native.inputs ~directory:"." ~strict:true ())
           (Frontend.read source))
    in
    let env, shown = Reference.run ~root:(Sys.getcwd ()) [] items in
    match List.rev items with
    | Program.Define (id, _) :: _ ->
      Option.get (Reference.rows (List.assoc id.stamp env))
      |> fun (names, rows) -> Rows (names, rows)
    | _ ->
      let e, v = List.hd (List.rev shown) in
      Value (Reference.display e.typ v)
  with
  | outcome -> outcome
  | exception Diagnostic.Error _ -> Failed
;;

let counter = ref 0

let host session ~definitions source ~table =
  match
    if definitions <> "" then ignore (Session.submit session (Frontend.read definitions));
    if table
    then (
      incr counter;
      let name = Printf.sprintf "t%d" !counter in
      ignore (Session.submit session (Frontend.read (name ^ " := " ^ source)));
      let result = Session.result session (Session.table session name) in
      let names = List.map fst (Session.table session name).schema in
      Rows
        ( names
        , List.init (Session.total result) (fun row ->
            List.map
              (fun n ->
                 let typ, value = Session.cell result ~row n in
                 Rupam_fixture.Fixture.cell typ value)
              names) ))
    else (
      match
        List.find_map
          (function
            | Session.Value (text, _) -> Some text
            | _ -> None)
          (Session.submit session (Frontend.read source))
      with
      | Some text -> Value text
      | None -> Failed)
  with
  | outcome -> outcome
  | exception _ -> Failed
;;

let show = function
  | Value v -> v
  | Failed -> "<failed>"
  | Rows (names, rows) ->
    String.concat "\n" (String.concat "," names :: List.map (String.concat ",") rows)
;;

let sessions =
  List.map
    (fun name ->
       let target = List.assoc name Target.targets in
       let session = Session.create ~project:Project.standalone ~directory:"." in
       Session.set_target session target ~origin:"differential";
       name, session)
    (List.map Target.name Target.sessions)
;;

let ran = Hashtbl.create 2

let close a b =
  a = b
  ||
  match Float.of_string_opt a, Float.of_string_opt b with
  | Some x, Some y when String.contains a '.' || String.contains b '.' ->
    Float.abs (x -. y) <= Float.max 1e-12 (1e-8 *. Float.max (Float.abs x) (Float.abs y))
  | _ -> false
;;

let equivalent expected actual =
  match expected, actual with
  | Rows (names, rows), Rows (names', rows') ->
    names = names'
    && List.length rows = List.length rows'
    && List.for_all2
         (fun row row' ->
            List.length row = List.length row' && List.for_all2 close row row')
         rows
         rows'
  | _ -> expected = actual
;;

let agree ?key ?(definitions = "") ~table source =
  let expected = reference (definitions ^ if table then "t := " ^ source else source) in
  let key =
    match key with
    | Some key -> key
    | None when definitions <> "" -> "composed helpers"
    | None when table -> "table pipelines"
    | None -> "scalars and vectors"
  in
  let total, failed = Option.value (Hashtbl.find_opt ran key) ~default:(0, 0) in
  Hashtbl.replace ran key (total + 1, if expected = Failed then failed + 1 else failed);
  List.for_all
    (fun (name, session) ->
       Session.Dev.reset session;
       let actual = host session ~definitions source ~table in
       equivalent expected actual
       || QCheck.Test.fail_reportf
            "%s%s\nreference:\n%s\n%s:\n%s"
            definitions
            source
            (show expected)
            name
            (show actual))
    sessions
;;

let () =
  let tests =
    [ QCheck.Test.make
        ~count:150
        ~name:"scalars and vectors"
        (QCheck.make ~print:Fun.id scalar)
        (agree ~table:false)
    ; QCheck.Test.make
        ~count:60
        ~name:"table pipelines"
        (QCheck.make ~print:Fun.id pipeline)
        (agree ~table:true)
    ; QCheck.Test.make
        ~count:80
        ~name:"definitions and native operations"
        (QCheck.make ~print:Fun.id defined)
        (agree ~key:"definitions and native operations" ~table:true)
    ; QCheck.Test.make
        ~count:60
        ~name:"composed helpers"
        (QCheck.make ~print:(fun (defs, t) -> defs ^ t) helpers)
        (fun (definitions, table) -> agree ~definitions ~table:true table)
    ; QCheck.Test.make
        ~count:80
        ~name:"extracted and inlined helpers"
        (QCheck.make
           ~print:(fun (b, _, extracted, inlined) ->
             "f(x) := " ^ render "x" b ^ "\n" ^ extracted ^ "\n" ^ inlined)
           extraction)
        (fun (b, table, extracted, inlined) ->
           let definitions = "f(x) := " ^ render "x" b ^ "\n" in
           let wrap source = if table then "t := " ^ source else source in
           let outside = reference (definitions ^ wrap extracted)
           and inside = reference (wrap inlined) in
           (equivalent outside inside
            || QCheck.Test.fail_reportf
                 "extracted:\n%s\ninlined:\n%s"
                 (show outside)
                 (show inside))
           && agree ~definitions ~table extracted
           && agree ~table inlined)
    ; QCheck.Test.make
        ~count:300
        ~name:"helpers check in either operand order"
        (QCheck.make ~print:(render "x") (body 4))
        (fun b ->
           let scheme b = signature ("f(x) := " ^ render "x" b) in
           scheme b = scheme (swapped b)
           || QCheck.Test.fail_reportf "%s\nversus\n%s" (scheme b) (scheme (swapped b)))
    ]
  in
  let failed =
    List.filter
      (fun test ->
         match QCheck.Test.check_exn test with
         | () -> false
         | exception exn ->
           prerr_endline (Printexc.to_string exn);
           true)
      tests
  in
  Hashtbl.iter
    (fun name (total, failed) ->
       Printf.printf
         "differential %s: %d programs, %d rejected by the reference\n"
         name
         total
         failed)
    ran;
  List.iter (fun (_, s) -> Session.close s) sessions;
  if failed <> [] then exit 1
;;
