open Generated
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
    |> G.map (fun i -> Generated.Integer i)
  | Float ->
    G.oneof_weighted
      [ 6, G.map (fun n -> float_of_int n /. 4.) (G.int_range (-12) 12)
      ; 1, pick [ 0.; -0.; 1e300; -1e300; 1e-300; 0.1; 3.141592653589793; 123456789.125 ]
      ]
    |> G.map (fun f -> Generated.Real f)
  | Bool -> G.map (fun b -> Generated.Logical b) G.bool
  | Text ->
    G.map
      (fun s -> Generated.Chars s)
      (pick [ "a"; "b"; "B"; "é"; "日本"; "x,y"; "q\"t"; " sp "; "Zebra" ])
  | Date -> G.map (fun d -> Generated.Day d) (G.int_range 10592 21914)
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

let inline = G.oneof_weighted [ 3, G.return false; 1, G.return true ]

let table ~file =
  let* columns = columns [ "a"; "b"; "c"; "d" ] in
  let* rows = rows columns in
  let* inline = inline in
  G.return { file; columns; rows; inline }
;;

let literal (scalar : scalar) =
  let* v =
    match scalar with
    | Int -> G.map (fun i -> Generated.Integer i) (G.int_range (-5) 10)
    | Float -> G.map (fun n -> Generated.Real (float_of_int n /. 2.)) (G.int_range (-6) 6)
    | Text ->
      G.map
        (fun s -> Generated.Chars s)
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
    let partial (operand : expr) ~accepts scalar result =
      let zero s = make (Literal (if s = Int then Integer 0 else Real 0.)) s false in
      let inside = accepts (zero operand.result) in
      let inside =
        if inside.nullable
        then
          make (Coalesce (inside, make (Literal (Logical false)) Bool false)) Bool false
        else inside
      in
      G.oneof_weighted
        [ 1, G.return result
        ; 3, G.return (make (If (inside, result, zero scalar)) scalar result.nullable)
        ]
    in
    let cases =
      match scalar with
      | Int ->
        [ ( 1
          , let* a = sub Int in
            let* b = sub Int in
            partial
              b
              ~accepts:(fun zero -> binary Not_equal b zero Bool)
              Int
              (binary Mod a b Int) )
        ; ( 3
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
        ; ( 1
          , let* a = sub Float in
            let* s = pick [ Int; Float ] in
            let* b = sub s in
            partial
              b
              ~accepts:(fun zero -> binary Not_equal b zero Bool)
              Float
              (binary Div a b Float) )
        ; ( 1
          , let* a = sub Float in
            partial
              a
              ~accepts:(fun zero -> binary Less zero a Bool)
              Float
              (make (Call ("sqrt", [ a ])) Float a.nullable) )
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
          , let* every = G.bool in
            let* pattern =
              pick
                [ {|(?<y>a|é|B)(?<m>[ab])?|}
                ; {|(?<y>.+?)(?<m>,)?|}
                ; {|\b(?<y>\w)(?<m>\w+)?|}
                ; {|(?<y>\w)(?<m>,)?\b|}
                ; {|\B(?<y>.)(?<m>b)?\B|}
                ; {|^(?<y>.)(?<m>\w)?|}
                ; {|(?<y>.)(?<m>\w)?$|}
                ]
            in
            let* replacement =
              pick
                [ {|"$0\\1"|}
                ; {|fn(d) "<$1{d.y}|{d.m ?? ""}>"|}
                ; {|fn(d) "{str_to_upper(d.match)}{d.m ?? "?"}"|}
                ]
            in
            G.map
              (fun text ->
                 make (Replace { every; text; pattern; replacement }) Text text.nullable)
              (sub Text) )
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
  ; combined : bool
  }

let fresh state prefix =
  Printf.sprintf "%s%d" prefix state.fresh, { state with fresh = state.fresh + 1 }
;;

let policy optional =
  if optional
  then G.map Option.some (pick [ Skip; Skip; Keep; Error ])
  else G.oneof_weighted [ 4, G.return None; 1, G.return (Some Skip) ]
;;

let kept policy c = if policy = Some Skip then { c with optional = false } else c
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
  let flags = List.filter (fun c -> c.scalar = Bool) columns in
  let column_of c = make (Column c.name) c.scalar c.optional in
  G.oneof_weighted
    ([ 2, G.return (make (Reduce (Rows, None)) Int false)
     ; ( 1
       , G.map
           (fun c -> make (Reduce (Distinct, Some (column_of c))) Int false)
           (G.oneof_list columns) )
     ]
     @ (match flags with
        | [] -> []
        | _ ->
          [ ( 2
            , let* c = G.oneof_list flags in
              let* r = pick [ Any; All ] in
              G.return (make (Reduce (r, Some (column_of c))) Bool c.optional) )
          ])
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
  | Replace { text; _ } -> inputs_optional columns text
;;

let rec mentions_column e =
  match e.form with
  | Column _ -> true
  | Literal _ | Reduce (_, None) -> false
  | Reduce (_, Some x) | Not x | Negate x | Shift (x, _) -> mentions_column x
  | Binary (_, a, b) | Coalesce (a, b) -> mentions_column a || mentions_column b
  | If (c, a, b) -> mentions_column c || mentions_column a || mentions_column b
  | Call (_, args) -> List.exists mentions_column args
  | Replace { text; _ } -> mentions_column text
;;

let step state =
  let columns = state.columns in
  let filter =
    let rec condition attempts =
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
    ( 4
    , let* p = condition 4 in
      let* policy = policy p.nullable in
      let* limit = G.oneof_list [ None; Some "0"; Some "0.5"; Some "0.9" ] in
      let* step =
        G.oneof_weighted
          [ 3, G.return (Filter (p, policy)); 1, G.return (Validate (p, policy, limit)) ]
      in
      G.return (step, state) )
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
            , { state with columns = List.map (kept policy) chosen } ) )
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
                  columns =
                    List.map (kept policy) chosen
                    @ [ { name = "n"; scalar = Int; optional = false } ]
                } ) )
      ; ( 3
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
                  List.map (kept policy) by
                  @ List.map2
                      (fun name (e : expr) ->
                         { name; scalar = e.result; optional = e.nullable })
                      names
                      measures
              } ) )
      ]
  in
  let bind =
    [ ( 3
      , let* shared = subset columns in
        let name, state = fresh state "u" in
        let number, state = state.fresh, { state with fresh = state.fresh + 1 } in
        let* own = pick [ []; [ { name; scalar = Text; optional = false } ] ] in
        let* own_first = G.bool in
        let* shared =
          G.flatten_list
            (List.map
               (fun c ->
                  let* scalar =
                    if numeric c.scalar then pick [ Int; Float ] else G.return c.scalar
                  in
                  let* optional = G.bool in
                  G.return { c with scalar; optional })
               shared)
        in
        let others = if own_first then own @ shared else shared @ own in
        let* rows = rows others in
        let* inline = inline in
        let find name = List.find_opt (fun c -> c.name = name) in
        let merged c =
          match find c.name shared with
          | None -> { c with optional = true }
          | Some o ->
            { c with
              scalar = (if o.scalar = Float then Float else c.scalar)
            ; optional = c.optional || o.optional
            }
        in
        G.return
          ( Bind_rows
              { file = Printf.sprintf "right%d.csv" number
              ; columns = others
              ; rows
              ; inline
              }
          , { state with
              columns =
                List.map merged columns
                @ List.map (fun c -> { c with optional = true }) own
            } ) )
    ]
  in
  let join =
    match keys columns with
    | [] -> []
    | candidates ->
      [ ( 6
        , let* chosen = subset candidates in
          let* several = G.oneof_weighted [ 2, G.return false; 1, G.return true ] in
          let on = List.filteri (fun i _ -> i = 0 || (several && i = 1)) chosen in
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
          let* right_keys =
            G.flatten_list
              (List.map
                 (fun key ->
                    let* optional =
                      G.oneof_weighted [ 3, G.return false; 1, G.return true ]
                    in
                    G.return { key with optional })
                 on)
          in
          let right_key c = List.find_opt (fun key -> key.name = c.name) right_keys in
          let right_columns = right_keys @ others in
          let* repeats = G.oneof_weighted [ 3, G.return false; 2, G.return true ] in
          let* drawn =
            G.list_size (G.int_range 0 7) (G.flatten_list (List.map cell right_keys))
          in
          let keys = if repeats then drawn else List.sort_uniq compare drawn in
          let* rest =
            G.flatten_list
              (List.map (fun _ -> G.flatten_list (List.map cell others)) keys)
          in
          let rows = List.map2 (fun k r -> k @ r) keys rest in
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
            if List.exists (fun key -> key.optional) (on @ right_keys)
            then
              G.map Option.some (G.oneof_weighted [ 4, G.return Skip; 1, G.return Error ])
            else G.return None
          in
          let file, state = fresh state "right" in
          let* inline = inline in
          let right = { file = file ^ ".csv"; columns = right_columns; rows; inline } in
          let optional c = { c with optional = true } in
          let joined =
            match kind with
            | Semi | Anti -> columns
            | Inner -> columns @ others
            | Left -> columns @ List.map optional others
            | Right ->
              List.map (fun c -> Option.value (right_key c) ~default:(optional c)) columns
              @ others
            | Full ->
              List.map
                (fun c ->
                   match right_key c with
                   | Some key -> { c with optional = c.optional || key.optional }
                   | None -> optional c)
                columns
              @ List.map optional others
          in
          G.return
            ( Join
                { kind
                ; right
                ; keys = List.map (fun key -> key.name) on
                ; missing
                ; relationship
                ; coverage
                }
            , { state with columns = joined } ) )
      ]
  in
  let single =
    List.map
      (fun (w, g) -> w, G.map (fun (v, s) -> [ v ], s) g)
      ([ filter; mutate; select; rename; arrange ]
       @ grouped
       @ across
       @ grouping
       @ join
       @ bind)
  in
  let top =
    match List.filter (fun c -> not c.optional) (keys columns) with
    | [] -> []
    | candidates ->
      [ ( 2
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
  let widened key value levels columns state =
    let v = List.find (fun c -> c.name = value) columns in
    let keyed = List.exists (fun c -> c.name = key && c.optional) columns in
    let others = List.filter (fun c -> c.name <> key && c.name <> value) columns in
    let* ids =
      if others = []
      then G.return None
      else
        G.oneof_weighted
          [ 3, G.return None
          ; 1, G.map Option.some (subset others)
          ; 1, G.return (Some [])
          ]
    in
    let* reduction =
      match v.scalar with
      | Int | Float ->
        G.oneof_weighted
          [ 2, G.return None
          ; 3, G.map Option.some (pick [ "sum"; "mean"; "min"; "max" ])
          ]
      | Date -> G.oneof_weighted [ 2, G.return None; 1, G.return (Some "max") ]
      | Bool | Text -> G.return None
    in
    let scalar = if reduction = Some "mean" then Generated.Float else v.scalar in
    let* fill =
      G.oneof_weighted [ 2, G.return None; 1, G.map Option.some (literal scalar) ]
    in
    let* missing = policy (keyed || (v.optional && reduction <> None)) in
    let* listed = G.oneof_weighted [ 2, G.return true; 1, G.return false ] in
    let kept = Option.value ids ~default:others in
    let cell name = { name; scalar; optional = v.optional || fill = None } in
    G.return
      ( [ Generated.Pivot_wider
            { names_from = key
            ; values_from = value
            ; levels = (if listed then Some levels else None)
            ; ids = Option.map (List.map (fun c -> c.name)) ids
            ; reduction
            ; fill
            ; missing
            }
        ]
      , { state with columns = kept @ List.map cell levels } )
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
          let ids = List.filter (fun c -> c.name <> key && c.name <> value) columns in
          let clashes = List.exists (fun c -> List.mem c.name levels) ids in
          if clashes
          then G.return ([ Select (List.map (fun c -> c.name) columns) ], state)
          else widened key value levels columns state )
      ]
  in
  let transforms =
    let ordered = List.filteri (fun i _ -> i < 4) (keys columns) in
    let numbers = List.filter (fun c -> numeric c.scalar) columns in
    let ranked = List.filter (fun c -> c.scalar <> Bool) columns in
    let transform input (transform : Generated.transform) result order =
      let others = List.filter (fun c -> c.name <> input.name) (keys columns) in
      let* per =
        if others = []
        then G.return None
        else
          G.oneof_weighted
            [ 2, G.return None; 1, G.map Option.some (G.oneof_list others) ]
      in
      let grouped = Option.fold ~none:false ~some:(fun c -> c.optional) per in
      let* missing = policy (input.optional || grouped) in
      let output, state = fresh state "w" in
      let optional = input.optional || (missing = Some Skip && grouped) in
      G.return
        ( [ Generated.Transform
              { output
              ; transform
              ; input = input.name
              ; order
              ; per = Option.map (fun c -> c.name) per
              ; missing
              }
          ]
        , { state with
            columns = replace columns { name = output; scalar = result; optional }
          } )
    in
    (if ranked = []
     then []
     else
       [ ( 2
         , let* input = G.oneof_list ranked in
           let* ties =
             pick [ None; Some "average"; Some "min"; Some "max"; Some "dense" ]
           in
           let result : Generated.scalar =
             match ties with
             | None | Some "average" -> Float
             | Some _ -> Int
           in
           transform input (Rank ties) result [] )
       ])
    @
    if numbers = [] || ordered = []
    then []
    else
      [ ( 4
        , let* input = G.oneof_list numbers in
          let* average = G.bool in
          let* directions = G.list_size (G.return (List.length ordered)) G.bool in
          let order = List.map2 (fun c d -> c.name, d) ordered directions in
          if average
          then transform input Cumulative_mean Float order
          else transform input Cumulative_sum input.scalar order )
      ]
  in
  let combine =
    let candidates = keys columns in
    if state.combined || candidates = []
    then []
    else
      [ ( 3
        , let* chosen = subset candidates in
          let chosen = List.filteri (fun i _ -> i < 3) chosen in
          let* completes = G.bool in
          let* domains =
            match chosen with
            | [ a; b ] -> G.oneof_list [ [ [ a ]; [ b ] ]; [ [ a; b ] ]; [ [ a ] ] ]
            | [ a; b; c ] -> G.oneof_list [ [ [ a; b ]; [ c ] ]; [ [ c ]; [ a ] ] ]
            | one -> G.return [ one ]
          in
          let used = List.concat domains in
          let spare = List.filter (fun c -> not (List.memq c used)) candidates in
          let* within =
            if spare = []
            then G.return None
            else
              G.oneof_weighted
                [ 2, G.return None; 1, G.map Option.some (G.oneof_list spare) ]
          in
          let left =
            List.filter
              (fun c -> not (List.exists (( == ) c) used || within = Some c))
              candidates
          in
          let given c =
            G.map (fun vs -> c, vs) (G.list_size (G.int_range 1 3) (value c.scalar))
          in
          let* supplied =
            if left <> []
            then
              G.oneof_weighted
                [ 1, G.return None; 1, G.map Option.some (G.oneof_list left) ]
            else G.return None
          in
          let* supplied =
            match supplied with
            | None -> G.return None
            | Some c -> G.map Option.some (given c)
          in
          let read = Option.to_list within @ used in
          let* policy = policy (List.exists (fun c -> c.optional) read) in
          let taken = read @ Option.to_list (Option.map fst supplied) in
          let others = List.filter (fun c -> not (List.memq c taken)) columns in
          let* filled = if others = [] then G.return [] else subset others in
          let* fill =
            G.flatten_list
              (List.map (fun c -> G.map (fun e -> c.name, e) (literal c.scalar)) filled)
          in
          let* everywhere = G.bool in
          let step : Generated.combining =
            { domains =
                List.map
                  (fun cs -> Generated.Observed (List.map (fun c -> c.name) cs))
                  domains
                @ List.map
                    (fun (c, vs) -> Generated.Supplied (c.name, vs))
                    (Option.to_list supplied)
            ; within = Option.map (fun c -> c.name) within
            ; completes = (if completes then Some (fill, everywhere) else None)
            ; policy
            }
          in
          let after =
            if completes
            then
              List.map
                (fun c ->
                   if List.memq c taken
                   then c
                   else if List.mem_assoc c.name fill
                   then { c with optional = c.optional && not everywhere }
                   else { c with optional = true })
                columns
            else
              List.map (kept policy) read
              @ List.map
                  (fun (c, _) -> { c with optional = false })
                  (Option.to_list supplied)
          in
          G.return
            ([ Generated.Combine step ], { state with columns = after; combined = true })
        )
      ]
  in
  let reshape =
    List.map
      (fun (_, longer) ->
         ( 2
         , let* verbs, state = longer in
           match verbs with
           | [ Pivot_longer (names, key, value) ] ->
             let* wide, state = widened key value names state.columns state in
             G.return (verbs @ wide, state)
           | _ -> G.return (verbs, state) ))
      longer
  in
  G.oneof_weighted (single @ top @ longer @ wider @ reshape @ transforms @ combine)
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
  let* verbs =
    go { columns = input.columns; fresh = 1; pivots = []; combined = false } count []
  in
  G.return { input; verbs }
;;
