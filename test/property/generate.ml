open Program
module G = QCheck.Gen

let ( let* ) = G.( >>= )
let pick = G.oneof_list
let make form result nullable = { form; result; nullable }

let value (scalar : scalar) =
  match scalar with
  | Int ->
    G.oneof_weighted
      [ 8, G.int_range (-3) 5
      ; 2, G.int_range (-1000) 1000
      ; 1, pick [ 9007199254740991; -9007199254740991; 0 ]
      ]
    |> G.map (fun i -> Program.Integer i)
  | Float ->
    G.oneof_weighted
      [ 6, G.map (fun n -> float_of_int n /. 4.) (G.int_range (-12) 12)
      ; 1, pick [ 0.; -0.; 1e300; -1e300; 1e-300; 0.1; 3.141592653589793; 123456789.125 ]
      ]
    |> G.map (fun f -> Program.Real f)
  | Bool -> G.map (fun b -> Program.Logical b) G.bool
  | Text ->
    G.map
      (fun s -> Program.Chars s)
      (pick [ "a"; "b"; "B"; "é"; "日本"; "x,y"; "q\"t"; " sp "; "Zebra" ])
  | Date -> G.map (fun d -> Program.Day d) (G.int_range 10592 21914)
;;

let cell column =
  if column.optional
  then G.oneof_weighted [ 1, G.return Missing; 4, value column.scalar ]
  else value column.scalar
;;

let scalar = pick [ Int; Int; Float; Float; Bool; Text; Text; Date ]

let columns names =
  let* count = G.int_range 1 (List.length names) in
  let* shuffled = G.shuffle_list names in
  G.flatten_list
    (List.map
       (fun name ->
          let* scalar = scalar in
          let* optional = G.bool in
          G.return { name; scalar; optional })
       (List.filteri (fun i _ -> i < count) shuffled))
;;

let rows columns =
  let* count = G.int_range 0 8 in
  G.list_size (G.return count) (G.flatten_list (List.map cell columns))
;;

let table ~file =
  let* columns = columns [ "a"; "b"; "c"; "d" ] in
  let* rows = rows columns in
  G.return { file; columns; rows }
;;

let literal (scalar : scalar) =
  let* v =
    match scalar with
    | Int -> G.map (fun i -> Program.Integer i) (G.int_range (-5) 10)
    | Float -> G.map (fun n -> Program.Real (float_of_int n /. 2.)) (G.int_range (-6) 6)
    | Text ->
      G.map
        (fun s -> Program.Chars s)
        (G.oneof_weighted
           [ 6, pick [ "a"; "B"; ""; "é" ]
           ; 1, pick [ "q\"t"; "back\\slash"; "{brace}"; "tab\there"; "line\nbreak" ]
           ])
    | Bool | Date -> value scalar
  in
  G.return (make (Literal v) scalar false)
;;

let numeric s = s = Int || s = Float

let rec expression columns (scalar : scalar) depth =
  let usable = List.filter (fun c -> c.scalar = scalar) columns in
  let leaf =
    match usable with
    | [] -> literal scalar
    | _ ->
      G.oneof_weighted
        [ ( 3
          , G.map
              (fun c -> make (Column c.name) c.scalar c.optional)
              (G.oneof_list usable) )
        ; 1, literal scalar
        ]
  in
  if depth = 0
  then leaf
  else (
    let sub s = expression columns s (depth - 1) in
    let binary op a b scalar =
      make (Binary (op, a, b)) scalar (a.nullable || b.nullable)
    in
    let cases =
      match scalar with
      | Int ->
        [ ( 3
          , let* op = pick [ Add; Sub; Mul ] in
            let* a = sub Int in
            let* b = sub Int in
            G.return (binary op a b Int) )
        ; 1, G.map (fun a -> make (Negate a) Int a.nullable) (sub Int)
        ; 1, G.map (fun a -> make (Call ("abs", [ a ])) Int a.nullable) (sub Int)
        ; ( 1
          , let* f = pick [ "pmin"; "pmax" ] in
            let* a = sub Int in
            let* b = sub Int in
            G.return (make (Call (f, [ a; b ])) Int (a.nullable || b.nullable)) )
        ; ( 1
          , let* f = pick [ "round"; "floor"; "ceiling"; "trunc" ] in
            G.map
              (fun a ->
                 make
                   (Call ("Int", [ make (Call (f, [ a ])) Float a.nullable ]))
                   Int
                   a.nullable)
              (sub Float) )
        ; 1, G.map (fun a -> make (Call ("Int", [ a ])) Int a.nullable) (sub Bool)
        ; 1, G.map (fun a -> make (Call ("parse_int_or_none", [ a ])) Int true) (sub Text)
        ; 1, G.map (fun a -> make (Call ("str_length", [ a ])) Int a.nullable) (sub Text)
        ; ( 1
          , let* f = pick [ "year"; "month"; "day" ] in
            G.map (fun a -> make (Call (f, [ a ])) Int a.nullable) (sub Date) )
        ]
      | Float ->
        [ ( 3
          , let* op = pick [ Add; Sub; Mul ] in
            let* sa = pick [ Int; Float ] in
            let* a = sub sa in
            let* b = sub Float in
            G.return (binary op a b Float) )
        ; ( 1
          , let* a = sub Float in
            let* d = pick [ 2.; 4.; -0.5 ] in
            G.return (binary Div a (make (Literal (Real d)) Float false) Float) )
        ; 1, G.map (fun a -> make (Negate a) Float a.nullable) (sub Float)
        ; 1, G.map (fun a -> make (Call ("round", [ a ])) Float a.nullable) (sub Float)
        ; ( 1
          , let* s = pick [ Int; Bool ] in
            G.map (fun a -> make (Call ("Float", [ a ])) Float a.nullable) (sub s) )
        ; ( 1
          , G.map
              (fun a -> make (Call ("parse_float_or_none", [ a ])) Float true)
              (sub Text) )
        ; 1, G.map (fun a -> make (Call ("abs", [ a ])) Float a.nullable) (sub Float)
        ]
      | Bool ->
        [ ( 4
          , let* s = pick [ Int; Float; Text; Date ] in
            let* op = pick [ Less; Less_equal; Equal; Not_equal ] in
            let* a = sub s in
            let* b = if numeric s then sub (if s = Int then Int else Float) else sub s in
            G.return (binary op a b Bool) )
        ; ( 2
          , let* op = pick [ And; Or ] in
            let* a = sub Bool in
            let* b = sub Bool in
            G.return (binary op a b Bool) )
        ; 1, G.map (fun a -> make (Not a) Bool a.nullable) (sub Bool)
        ; ( 1
          , let* f = pick [ "str_starts"; "str_ends"; "str_detect" ] in
            let* a = sub Text in
            let* p = pick [ "a"; "b"; "é" ] in
            G.return
              (make
                 (Call (f, [ a; make (Literal (Chars p)) Text false ]))
                 Bool
                 a.nullable) )
        ]
      | Text ->
        [ ( 2
          , let* f = pick [ "str_to_upper"; "str_to_lower"; "str_trim" ] in
            G.map (fun a -> make (Call (f, [ a ])) Text a.nullable) (sub Text) )
        ; ( 1
          , let* s = pick [ Int; Bool; Date ] in
            G.map (fun a -> make (Call ("String", [ a ])) Text a.nullable) (sub s) )
        ]
      | Date ->
        [ ( 2
          , let* n = G.int_range (-400) 400 in
            G.map (fun a -> make (Shift (a, n)) Date a.nullable) (sub Date) )
        ; ( 1
          , let* unit = pick [ "year"; "month"; "week" ] in
            G.map
              (fun a ->
                 make
                   (Call ("floor_date", [ a; make (Literal (Chars unit)) Text false ]))
                   Date
                   a.nullable)
              (sub Date) )
        ]
    in
    let conditional =
      ( 1
      , let* c = sub Bool in
        let c =
          if c.nullable
          then make (Coalesce (c, make (Literal (Logical false)) Bool false)) Bool false
          else c
        in
        let* a = sub scalar in
        let* b = sub scalar in
        G.return (make (If (c, a, b)) scalar (a.nullable || b.nullable)) )
    in
    let fallback =
      ( 1
      , let* a = sub scalar in
        if a.nullable
        then G.map (fun b -> make (Coalesce (a, b)) scalar false) (literal scalar)
        else G.return a )
    in
    G.oneof_weighted ((3, leaf) :: conditional :: fallback :: cases))
;;

type state =
  { columns : column list
  ; fresh : int
  ; pivots : (string * string * string list) list
  }

let fresh state prefix =
  Printf.sprintf "%s%d" prefix state.fresh, { state with fresh = state.fresh + 1 }
;;

let policy optional =
  if optional
  then G.map Option.some (pick [ Skip; Skip; Keep; Error ])
  else G.oneof_weighted [ 4, G.return None; 1, G.return (Some Skip) ]
;;

let keys columns = List.filter (fun c -> c.scalar <> Float) columns

let subset xs =
  let* shuffled = G.shuffle_list xs in
  let* n = G.int_range 1 (List.length xs) in
  G.return (List.filteri (fun i _ -> i < n) shuffled)
;;

let replace columns column =
  if List.exists (fun c -> c.name = column.name) columns
  then List.map (fun c -> if c.name = column.name then column else c) columns
  else columns @ [ column ]
;;

let measure columns =
  let numbers = List.filter (fun c -> numeric c.scalar) columns in
  let column_of c = make (Column c.name) c.scalar c.optional in
  G.oneof_weighted
    ([ 2, G.return (make (Reduce (Rows, None)) Int false)
     ; ( 1
       , G.map
           (fun c -> make (Reduce (Distinct, Some (column_of c))) Int false)
           (G.oneof_list columns) )
     ]
     @
     match numbers with
     | [] -> []
     | _ ->
       [ ( 4
         , let* c = G.oneof_list numbers in
           let* r = pick [ Sum; Product; Mean; Min; Max; Median ] in
           let scalar = if r = Sum || r = Min || r = Max then c.scalar else Float in
           G.return (make (Reduce (r, Some (column_of c))) scalar true) )
       ])
;;

let rec inputs_optional columns e =
  match e.form with
  | Column n -> (List.find (fun c -> c.name = n) columns).optional
  | Literal _ | Reduce (Rows, None) -> false
  | Reduce (_, x) -> Option.fold ~none:false ~some:(inputs_optional columns) x
  | Binary (_, a, b) | Coalesce (a, b) ->
    inputs_optional columns a || inputs_optional columns b
  | Not a | Negate a | Shift (a, _) -> inputs_optional columns a
  | If (c, a, b) ->
    inputs_optional columns c || inputs_optional columns a || inputs_optional columns b
  | Call (_, args) -> List.exists (inputs_optional columns) args
;;

let rec mentions_column e =
  match e.form with
  | Column _ -> true
  | Literal _ | Reduce (_, None) -> false
  | Reduce (_, Some x) | Not x | Negate x | Shift (x, _) -> mentions_column x
  | Binary (_, a, b) | Coalesce (a, b) -> mentions_column a || mentions_column b
  | If (c, a, b) -> mentions_column c || mentions_column a || mentions_column b
  | Call (_, args) -> List.exists mentions_column args
;;

let step state =
  let columns = state.columns in
  let filter =
    ( 3
    , let rec condition attempts =
        let* p = expression columns Bool 2 in
        if mentions_column p
        then G.return p
        else if attempts > 0
        then condition (attempts - 1)
        else (
          let c = List.hd columns in
          let column = make (Column c.name) c.scalar c.optional in
          G.return (make (Binary (Equal, column, column)) Bool c.optional))
      in
      let* p = condition 4 in
      let* policy = policy p.nullable in
      G.return (Filter (p, policy), state) )
  in
  let mutate =
    ( 3
    , let* s = scalar in
      let* e = expression columns s 2 in
      let* replacing = G.bool in
      let name, state =
        match replacing, List.find_opt (fun c -> c.scalar = s) columns with
        | true, Some c -> c.name, state
        | _ -> fresh state "m"
      in
      let column = { name; scalar = e.result; optional = e.nullable } in
      G.return
        (Mutate ([ name, e ], [], None), { state with columns = replace columns column })
    )
  in
  let grouped =
    match keys columns, List.filter (fun c -> numeric c.scalar) columns with
    | [], _ | _, [] -> []
    | groups, numbers ->
      [ ( 2
        , let* key = G.oneof_list groups in
          let* c = G.oneof_list numbers in
          let* r = pick [ Mean; Sum; Max ] in
          let reduced =
            make
              (Reduce (r, Some (make (Column c.name) c.scalar c.optional)))
              (if r = Mean then Float else c.scalar)
              true
          in
          let e =
            make
              (Binary (Sub, make (Column c.name) c.scalar c.optional, reduced))
              reduced.result
              true
          in
          let* policy = policy (c.optional || key.optional) in
          let name, state = fresh state "g" in
          G.return
            ( Mutate ([ name, e ], [ key.name ], policy)
            , { state with
                columns = replace columns { name; scalar = e.result; optional = true }
              } ) )
      ]
  in
  let across =
    match List.filter (fun c -> numeric c.scalar) columns with
    | [] -> []
    | numbers ->
      [ ( 2
        , let* chosen = subset numbers in
          let names = List.map (fun c -> c.name) chosen in
          let groups =
            List.filter (fun c -> not (List.mem c.name names)) (keys columns)
          in
          let* by =
            match groups with
            | [] -> G.return []
            | _ ->
              G.oneof_weighted
                [ 1, G.return []; 1, G.map (fun c -> [ c ]) (G.oneof_list groups) ]
          in
          let* f = G.oneof_list [ "abs"; "max"; "mean" ] in
          let applied c =
            { c with
              scalar = (if f = "mean" then Float else c.scalar)
            ; optional = c.optional || f <> "abs"
            }
          in
          let* policy = policy (List.exists (fun c -> c.optional) (by @ chosen)) in
          G.return
            ( Across (names, f, List.map (fun c -> c.name) by, policy)
            , { state with
                columns = List.fold_left replace columns (List.map applied chosen)
              } ) )
      ]
  in
  let select =
    ( 1
    , let* chosen = subset columns in
      G.return
        (Select (List.map (fun c -> c.name) chosen), { state with columns = chosen }) )
  in
  let rename =
    ( 1
    , let* c = G.oneof_list columns in
      let name, state = fresh state "r" in
      G.return
        ( Rename [ name, c.name ]
        , { state with
            columns =
              List.map (fun d -> if d.name = c.name then { d with name } else d) columns
          } ) )
  in
  let arrange =
    ( 2
    , let* chosen = subset columns in
      let chosen = List.filteri (fun i _ -> i < 2) chosen in
      let* keys =
        G.flatten_list (List.map (fun c -> G.map (fun d -> c.name, d) G.bool) chosen)
      in
      G.return (Arrange keys, state) )
  in
  let grouping =
    match keys columns with
    | [] -> []
    | groups ->
      [ ( 1
        , let* chosen = subset groups in
          let* policy = policy (List.exists (fun c -> c.optional) chosen) in
          G.return
            ( Distinct (List.map (fun c -> c.name) chosen, policy)
            , { state with columns = chosen } ) )
      ; ( 1
        , let* chosen = subset groups in
          let chosen = List.filteri (fun i _ -> i < 2) chosen in
          let* policy = policy (List.exists (fun c -> c.optional) chosen) in
          if List.exists (fun c -> c.name = "n") columns
          then G.return (Select (List.map (fun c -> c.name) columns), state)
          else
            G.return
              ( Count (List.map (fun c -> c.name) chosen, policy)
              , { state with
                  columns = chosen @ [ { name = "n"; scalar = Int; optional = false } ]
                } ) )
      ; ( 2
        , let* by =
            G.oneof_weighted
              [ 1, G.return []; 2, G.map (fun c -> [ c ]) (G.oneof_list groups) ]
          in
          let* count = G.int_range 1 2 in
          let* measures = G.list_size (G.return count) (measure columns) in
          let names, state =
            List.fold_left
              (fun (names, state) _ ->
                 let name, state = fresh state "s" in
                 names @ [ name ], state)
              ([], state)
              measures
          in
          let optional =
            List.exists (fun c -> c.optional) by
            || List.exists (inputs_optional columns) measures
          in
          let* policy = policy optional in
          G.return
            ( Summarize
                (List.combine names measures, List.map (fun c -> c.name) by, policy)
            , { state with
                columns =
                  by
                  @ List.map2
                      (fun name (e : expr) ->
                         { name; scalar = e.result; optional = e.nullable })
                      names
                      measures
              } ) )
      ]
  in
  let join =
    match keys columns with
    | [] -> []
    | candidates ->
      [ ( 6
        , let* key = G.oneof_list candidates in
          let* kind = pick [ Inner; Left; Right; Full; Semi; Anti ] in
          let* extra = G.int_range 0 2 in
          let names, state =
            List.fold_left
              (fun (names, state) _ ->
                 let name, state = fresh state "j" in
                 names @ [ name ], state)
              ([], state)
              (List.init extra Fun.id)
          in
          let* others =
            G.flatten_list
              (List.map
                 (fun name ->
                    let* scalar = scalar in
                    let* optional = G.bool in
                    G.return { name; scalar; optional })
                 names)
          in
          let* right_optional =
            G.oneof_weighted [ 3, G.return false; 1, G.return true ]
          in
          let right_key = { key with optional = right_optional } in
          let right_columns = right_key :: others in
          let* repeats = G.oneof_weighted [ 3, G.return false; 2, G.return true ] in
          let* drawn = G.list_size (G.int_range 0 7) (cell right_key) in
          let keys = if repeats then drawn else List.sort_uniq compare drawn in
          let* rest =
            G.flatten_list
              (List.map (fun _ -> G.flatten_list (List.map cell others)) keys)
          in
          let rows = List.map2 (fun k r -> k :: r) keys rest in
          let* relationship =
            if repeats
            then
              G.oneof_weighted
                [ 3, G.return Many_to_many
                ; 1, G.return Many_to_one
                ; 1, G.return One_to_many
                ]
            else
              G.oneof_weighted
                [ 4, G.return Many_to_one
                ; 1, G.return One_to_one
                ; 1, G.return One_to_many
                ; 1, G.return Many_to_many
                ]
          in
          let* coverage =
            match kind with
            | Semi | Anti -> G.return Unchecked
            | Inner | Left | Right | Full ->
              G.oneof_weighted [ 3, G.return Unchecked; 1, G.return Covered ]
          in
          let* missing =
            if key.optional || right_optional
            then
              G.map Option.some (G.oneof_weighted [ 4, G.return Skip; 1, G.return Error ])
            else G.return None
          in
          let file, state = fresh state "right" in
          let right = { file = file ^ ".csv"; columns = right_columns; rows } in
          let optional c = { c with optional = true } in
          let joined =
            match kind with
            | Semi | Anti -> columns
            | Inner -> columns @ others
            | Left -> columns @ List.map optional others
            | Right ->
              List.map
                (fun c -> if c.name = key.name then right_key else optional c)
                columns
              @ others
            | Full ->
              List.map
                (fun c ->
                   if c.name = key.name
                   then { c with optional = c.optional || right_optional }
                   else optional c)
                columns
              @ List.map optional others
          in
          G.return
            ( Join { kind; right; key = key.name; missing; relationship; coverage }
            , { state with columns = joined } ) )
      ]
  in
  let single =
    List.map
      (fun (w, g) -> w, G.map (fun (v, s) -> [ v ], s) g)
      ([ filter; mutate; select; rename; arrange ] @ grouped @ across @ grouping @ join)
  in
  let top =
    match List.filter (fun c -> not c.optional) (keys columns) with
    | [] -> []
    | candidates ->
      [ ( 1
        , let* chosen = subset candidates in
          let names =
            List.map (fun c -> c.name) (List.filteri (fun i _ -> i < 2) chosen)
          in
          let* descending = G.bool in
          let* n = G.int_range 0 4 in
          G.return
            ( [ Assert_key names
              ; Arrange (List.map (fun k -> k, descending) names)
              ; Head n
              ]
            , state ) )
      ]
  in
  let longer =
    let by_scalar =
      List.filter
        (fun (_, cs) -> List.length cs >= 2)
        (List.map
           (fun s -> s, List.filter (fun c -> c.scalar = s) columns)
           [ Int; Float; Bool; Text; Date ])
    in
    match by_scalar, columns with
    | [], _ -> []
    | _, _ when List.length columns < 3 -> []
    | groups, _ ->
      [ ( 3
        , let* scalar, candidates = G.oneof_list groups in
          let* chosen = subset candidates in
          let chosen =
            if List.length chosen >= 2
            then chosen
            else List.filteri (fun i _ -> i < 2) candidates
          in
          let chosen =
            if List.length chosen = List.length columns then List.tl chosen else chosen
          in
          if List.length chosen < 2
          then G.return ([ Select (List.map (fun c -> c.name) columns) ], state)
          else (
            let names = List.map (fun c -> c.name) chosen in
            let key, state = fresh state "k" in
            let value, state = fresh state "v" in
            let ids = List.filter (fun c -> not (List.mem c.name names)) columns in
            G.return
              ( [ Pivot_longer (names, key, value) ]
              , { state with
                  columns =
                    ids
                    @ [ { name = key; scalar = Text; optional = false }
                      ; { name = value
                        ; scalar
                        ; optional = List.exists (fun c -> c.optional) chosen
                        }
                      ]
                ; pivots = (key, value, names) :: state.pivots
                } )) )
      ]
  in
  let wider =
    let present name = List.exists (fun c -> c.name = name) columns in
    match
      List.filter
        (fun (k, v, _) ->
           present k
           && present v
           && (List.find (fun c -> c.name = k) columns).scalar = Text)
        state.pivots
    with
    | [] -> []
    | pivots ->
      [ ( 8
        , let* key, value, levels = G.oneof_list pivots in
          let v = List.find (fun c -> c.name = value) columns in
          let ids = List.filter (fun c -> c.name <> key && c.name <> value) columns in
          let clashes = List.exists (fun c -> List.mem c.name levels) ids in
          if clashes
          then G.return ([ Select (List.map (fun c -> c.name) columns) ], state)
          else
            G.return
              ( [ Pivot_wider (key, value, levels) ]
              , { state with
                  columns =
                    ids
                    @ List.map
                        (fun l -> { name = l; scalar = v.scalar; optional = true })
                        levels
                } ) )
      ]
  in
  let reshape =
    List.map
      (fun (_, longer) ->
         ( 2
         , let* verbs, state = longer in
           match verbs with
           | [ Pivot_longer (names, key, value) ] ->
             let v = List.find (fun c -> c.name = value) state.columns in
             let ids =
               List.filter (fun c -> c.name <> key && c.name <> value) state.columns
             in
             G.return
               ( verbs @ [ Pivot_wider (key, value, names) ]
               , { state with
                   columns =
                     ids
                     @ List.map
                         (fun l -> { name = l; scalar = v.scalar; optional = true })
                         names
                 } )
           | _ -> G.return (verbs, state) ))
      longer
  in
  G.oneof_weighted (single @ top @ longer @ wider @ reshape)
;;

let program =
  let* input = table ~file:"input.csv" in
  let* count = G.int_range 0 5 in
  let rec go state n verbs =
    if n = 0
    then G.return (List.rev verbs)
    else
      let* step_verbs, state = step state in
      go state (n - 1) (List.rev_append step_verbs verbs)
  in
  let* verbs = go { columns = input.columns; fresh = 1; pivots = [] } count [] in
  G.return { input; verbs }
;;
