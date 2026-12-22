module C = TransformIR
module T = Types
module P = Python_syntax

let pl name = P.Attribute (P.Name "pl", name)
let col n = P.Call (pl "col", [ P.Positional (P.Str n) ])
let positional xs = List.map (fun x -> P.Positional x) xs
let cast x dtype = P.meth x "cast" [ P.Positional (pl dtype) ]
let alias n e = P.meth e "alias" [ P.Positional (P.Str n) ]
let wide e = cast e "Int128"
let length = cast (P.Call (pl "len", [])) "Int64"

let choose condition yes no =
  P.meth
    (P.meth (P.Call (pl "when", [ P.Positional condition ])) "then" [ P.Positional yes ])
    "otherwise"
    [ P.Positional no ]
;;

let dtype t =
  match T.repr (T.scalar t) with
  | Int -> "Int64"
  | Float -> "Float64"
  | Bool -> "Boolean"
  | Date -> "Date"
  | Duration -> "Duration"
  | Period -> "Int64"
  | _ -> "String"
;;

let batches e f dtype' =
  P.meth e "map_batches" [ P.Positional f; P.Keyword ("return_dtype", pl dtype') ]
;;

let extreme (keeps : P.operator) a b =
  let branch condition value chain =
    P.meth (P.meth chain "when" [ P.Positional condition ]) "then" [ P.Positional value ]
  in
  let first =
    P.meth
      (P.Call (pl "when", [ P.Positional (P.Binary (keeps, a, b)) ]))
      "then"
      [ P.Positional a ]
  in
  branch (P.Unary (Invert, P.Binary (keeps, a, b))) b first
;;

let elements e f =
  P.meth e "map_elements" [ P.Positional f; P.Keyword ("return_dtype", pl "String") ]
;;

let parse_date_strictly text format =
  P.meth (P.Attribute (text, "str")) "to_date" [ P.Positional format ]
;;

let parse_date text format =
  let parsed =
    P.meth
      (P.Attribute (text, "str"))
      "to_date"
      [ P.Keyword ("format", format); P.Keyword ("strict", P.Bool false) ]
  in
  P.meth
    (P.Call
       ( pl "when"
       , [ P.Positional
             (P.Binary
                ( Equal
                , P.meth (P.Attribute (parsed, "dt")) "to_string" [ P.Positional format ]
                , text ))
         ] ))
    "then"
    [ P.Positional parsed ]
;;

let verified helper dtype ~aggregated e =
  P.meth
    e
    "map_batches"
    [ P.Positional (P.Name helper)
    ; P.Keyword ("return_dtype", pl dtype)
    ; P.Keyword ("returns_scalar", P.Bool aggregated)
    ]
;;

let narrow = verified "rp_int_column" "Int64"
let date_range = verified "rp_date_column" "Date"
let int_max = P.Int (Integer.to_string Integer.max)

let overflow =
  P.Call
    ( pl "lit"
    , [ P.Positional (P.Binary (Add, int_max, P.Int "1"))
      ; P.Keyword ("dtype", pl "Int128")
      ] )
;;

let within_int x = P.Binary (Less_equal, P.meth x "abs" [], int_max)

let read_primitive (kind : Primitive_text.kind) text =
  match kind with
  | Int -> cast text "Int64"
  | Float -> cast text "Float64"
  | Bool -> P.Binary (Equal, text, P.Str "TRUE")
;;

let parse_primitive (kind : Primitive_text.kind) text =
  let read pattern dtype accepted =
    let matches =
      P.meth
        (P.Attribute (text, "str"))
        "contains"
        [ P.Positional (P.Str ("^" ^ pattern ^ "$")) ]
    in
    let value =
      P.meth
        (choose matches text P.Null)
        "cast"
        [ P.Positional (pl dtype); P.Keyword ("strict", P.Bool false) ]
    in
    choose (accepted value) value P.Null
  in
  match kind with
  | Int -> read Primitive_text.integer_pattern "Int64" within_int
  | Float ->
    read Primitive_text.decimal_pattern "Float64" (fun v -> P.meth v "is_finite" [])
  | Bool ->
    choose
      (P.meth text "is_in" [ P.Positional (P.List [ P.Str "TRUE"; P.Str "FALSE" ]) ])
      (P.Binary (Equal, text, P.Str "TRUE"))
      P.Null
;;

let dt x name = cast (P.meth (P.Attribute (x, "dt")) name []) "Int64"

let truncate x every =
  P.meth (P.Attribute (x, "dt")) "truncate" [ P.Positional (P.Str every) ]
;;

let builtin (row : Prelude.row) args =
  let on x name = P.meth x name [] in
  let text x name args = P.meth (P.Attribute (x, "str")) name (positional args) in
  match row, args with
  | Year_of, [ x ] -> dt x "year"
  | Month_of, [ x ] -> dt x "month"
  | Day_of, [ x ] -> dt x "day"
  | Wday, [ x ] -> dt x "weekday"
  | Yday, [ x ] -> dt x "ordinal_day"
  | Hour_of, [ x ] -> dt x "hour"
  | Minute_of, [ x ] -> dt x "minute"
  | Second_of, [ x ] -> dt x "second"
  | Floor_year, [ x ] -> truncate x "1y"
  | Floor_month, [ x ] -> truncate x "1mo"
  | Floor_week, [ x ] -> truncate x "1w"
  | Days, [ n ] -> P.Call (pl "duration", [ P.Keyword ("days", n) ])
  | Months, [ n ] -> n
  | Years, [ n ] -> P.Binary (Multiply, n, P.Int "12")
  | Abs, [ x ] -> on x "abs"
  | Sign, [ x ] -> cast (on x "sign") "Int64"
  | Sqrt, [ x ] -> on x "sqrt"
  | Exp, [ x ] -> on x "exp"
  | Log, [ x ] -> on x "log"
  | Log2, [ x ] -> P.meth x "log" [ P.Positional (P.Int "2") ]
  | Log10, [ x ] -> on x "log10"
  | Floor, [ x ] -> on x "floor"
  | Ceiling, [ x ] -> on x "ceil"
  | Trunc, [ x ] ->
    choose (P.Binary (Greater_equal, x, P.Int "0")) (on x "floor") (on x "ceil")
  | Round, [ x ] ->
    P.meth
      x
      "round"
      [ P.Positional (P.Int "0"); P.Keyword ("mode", P.Str "half_to_even") ]
  | Round_digits, [ x; d ] ->
    P.meth x "round" [ P.Positional d; P.Keyword ("mode", P.Str "half_to_even") ]
  | Pmin, [ a; b ] -> extreme Less_equal a b
  | Pmax, [ a; b ] -> extreme Greater_equal a b
  | Present, [ x ] -> on x "is_not_null"
  | Absent, [ x ] -> on x "is_null"
  | Length, [ x ] -> cast (text x "len_chars" []) "Int64"
  | Lower, [ x ] -> text x "to_lowercase" []
  | Upper, [ x ] -> text x "to_uppercase" []
  | Trim, [ x ] -> text x "strip_chars" []
  | Starts, [ x; p ] -> text x "starts_with" [ p ]
  | Ends, [ x; p ] -> text x "ends_with" [ p ]
  | Detect, [ x; p ] -> text x "contains" [ p ]
  | _ -> invalid_arg "Wrong arguments to a builtin"
;;

let operator : Syntax.binary -> P.operator = function
  | Add -> Add
  | Sub -> Subtract
  | Mul -> Multiply
  | Div -> Divide
  | Mod -> Modulo
  | Power -> Power
  | Less -> Less
  | Greater -> Greater
  | Less_equal -> Less_equal
  | Greater_equal -> Greater_equal
  | Equal -> Equal
  | Not_equal -> Not_equal
  | Approx -> invalid_arg "~= lowers to a tolerance expression"
  | And -> Both
  | Or -> Either
;;

let columnar =
  C.exists (fun e ->
    match e.node with
    | Reduce (_, _, x) when C.shape x = Scalar -> false
    | Column _ | Reduce _ | Window _ | Count -> true
    | _ -> false)
;;

let rec expression ?(deferred = false) ?selected ~checked ~scalar (e : C.expr) : P.expr =
  let go = expression ~deferred ?selected ~checked ~scalar in
  let considered x =
    Option.fold ~none:x ~some:(fun rows -> choose rows x P.Null) selected
  in
  let parsed parsed text value dtype =
    P.Call
      ( pl "map_batches"
      , [ P.Positional (P.List [ considered text; value ])
        ; P.Positional
            (P.Lambda
               ( [ "columns" ]
               , P.call
                   "rp_parsed_column"
                   [ P.Name "columns"; P.Str (Prelude.expected parsed) ] ))
        ; P.Keyword ("return_dtype", pl dtype)
        ; P.Keyword ("returns_scalar", P.Bool (C.shape e = Scalar))
        ] )
  in
  let narrow x = if deferred then x else narrow ~aggregated:(C.shape e = Scalar) x in
  let dated x =
    if checked && not deferred then date_range ~aggregated:(C.shape e = Scalar) x else x
  in
  let integer = T.repr (T.scalar e.typ) = Int in
  if not (columnar e)
  then
    P.Call (pl "lit", [ P.Positional (scalar e); P.Keyword ("dtype", pl (dtype e.typ)) ])
  else (
    match e.node with
    | Column n -> col n
    | If (c, a, b) -> choose (go c) (go a) (go b)
    | Guarded (selects, value) ->
      let any = P.meth (go selects) "any" [] in
      let selected =
        Option.fold ~none:any ~some:(fun rows -> P.Binary (Both, rows, any)) selected
      in
      let after check =
        check
          (choose any (expression ~deferred:true ~selected ~checked ~scalar value) P.Null)
      in
      (match T.repr (T.scalar value.typ) with
       | Int when checked -> after narrow
       | Date when checked -> after dated
       | _ -> choose any (expression ~deferred ~selected ~checked ~scalar value) P.Null)
    | Coalesce (a, b) -> P.Call (pl "coalesce", positional [ go a; go b ])
    | Builtin (Parse (Primitive_text kind, invalid), [ s ]) ->
      let text = go s in
      (match invalid with
       | Is_missing -> parse_primitive kind text
       | Fails when checked ->
         parsed (Primitive_text kind) text (parse_primitive kind text) (dtype e.typ)
       | Fails -> read_primitive kind text)
    | Builtin (Parse (Date_text, Fails), [ s; { node = Constant (Picture p); _ } ]) ->
      let text = go s
      and format = P.Str (Date_format.strftime p) in
      if checked
      then dated (parsed Date_text text (parse_date text format) "Date")
      else parse_date_strictly text format
    | Builtin (Parse (Date_text, Is_missing), [ s; { node = Constant (Picture p); _ } ])
      -> dated (parse_date (go s) (P.Str (Date_format.strftime p)))
    | Absolute_path _ -> P.Call (pl "lit", [ P.Positional (scalar e) ])
    | Builtin (Round_digits, [ x; digits ]) ->
      if columnar digits
      then
        Diagnostic.fail
          ~span:digits.span
          Dialect_capability
          "Polars rounds a whole column to one number of digits";
      builtin Round_digits [ go x; scalar digits ]
    | Builtin (row, args) -> builtin row (List.map go (Host.patterns Rust row args))
    | Foreign ("polars", "sqrt", [ x ]) -> P.meth (go x) "sqrt" []
    | Convert x when integer ->
      if checked && T.repr (T.scalar x.typ) = Float
      then
        verified
          "rp_whole_column"
          "Int64"
          ~aggregated:(C.shape e = Scalar)
          (considered (go x))
      else cast (go x) "Int64"
    | Convert x -> cast (go x) "Float64"
    | Count -> length
    | Unary (Not, x) -> P.Unary (Invert, go x)
    | Unary (Negate, x) -> P.Unary (Negate, go x)
    | Binary (Approx, a, b) ->
      let magnitude x = P.meth x "abs" [] in
      P.Binary
        ( Less_equal
        , magnitude (P.Binary (Subtract, go a, go b))
        , P.Binary
            ( Multiply
            , P.Float "1.4901161193847656e-08"
            , P.Call
                (pl "max_horizontal", positional [ magnitude (go a); magnitude (go b) ])
            ) )
    | Binary (((Add | Sub) as op), a, b) when T.repr (T.scalar a.typ) = Date ->
      let offset sign =
        P.meth
          (P.Attribute (go a, "dt"))
          "offset_by"
          [ P.Positional
              (P.Call
                 ( pl "format"
                 , [ P.Positional (P.Str (sign ^ "{}mo")); P.Positional (go b) ] ))
          ]
      in
      (match op, T.repr (T.scalar b.typ) with
       | Add, Period -> dated (offset "")
       | Sub, Period -> dated (offset "-")
       | Sub, Date ->
         cast
           (P.meth (P.Attribute (P.Binary (Subtract, go a, go b), "dt")) "total_days" [])
           "Int64"
       | _ -> dated (P.Binary (operator op, go a, go b)))
    | Binary (((Add | Sub | Mul) as op), a, b) when integer && checked ->
      narrow (P.Binary (operator op, wide (go a), go b))
    | Binary (op, a, b) -> P.Binary (operator op, go a, go b)
    | Require x when checked -> batches (go x) (P.Name "rp_present") "Boolean"
    | Require x -> go x
    | Member (x, { node = List items; _ }) ->
      P.meth (go x) "is_in" [ P.Positional (P.List (List.map scalar items)) ]
    | Text pieces ->
      let part = function
        | C.Fixed s -> P.Call (pl "lit", [ P.Positional (P.Str s) ])
        | Shown (x, format) ->
          let v = go x in
          (match format, T.repr (T.scalar x.typ) with
           | Some (Date_picture p), _ ->
             P.meth
               (P.Attribute (v, "dt"))
               "strftime"
               [ P.Positional (P.Str (Date_format.strftime p)) ]
           | Some (Number_format spec), _ ->
             elements v (P.Lambda ([ "v" ], P.call "format" [ P.Name "v"; P.Str spec ]))
           | None, String -> v
           | None, Int -> cast v "String"
           | None, Float -> elements v (P.Name "repr")
           | None, Bool ->
             P.meth
               v
               "replace_strict"
               [ P.Positional
                   (P.Dict [ P.Bool true, P.Str "TRUE"; P.Bool false, P.Str "FALSE" ])
               ; P.Keyword ("return_dtype", pl "String")
               ]
           | None, _ -> cast v "String")
      in
      P.Call
        ( pl "concat_str"
        , [ P.Positional (P.List (List.map part pieces))
          ; P.Keyword ("separator", P.Str "")
          ] )
    | Window (window, order) ->
      let position = P.Call (pl "int_range", [ P.Positional length ]) in
      let sorted x =
        P.meth
          x
          "sort_by"
          [ P.Positional (P.List (List.map (fun (x, _) -> go x) order))
          ; P.Keyword
              ( "descending"
              , P.List (List.map (fun (_, d) -> P.Bool (d = C.Descending)) order) )
          ; P.Keyword ("nulls_last", P.Bool true)
          ]
      in
      let places () = P.meth (sorted position) "arg_sort" [] in
      (match window with
       | Rank ->
         let x, direction = List.hd order in
         let place =
           P.meth
             (go x)
             "rank"
             [ P.Positional (P.Str "min")
             ; P.Keyword ("descending", P.Bool (direction = C.Descending))
             ]
         in
         cast
           (if T.is_optional x.typ
            then
              P.meth
                place
                "fill_null"
                [ P.Positional (P.Binary (Add, P.meth (go x) "count" [], P.Int "1")) ]
            else place)
           "Int64"
       | Position ->
         let start = if order = [] then position else places () in
         cast (P.Binary (Add, start, P.Int "1")) "Int64"
       | Shift { positions; input; default } ->
         let shift x =
           P.meth
             x
             "shift"
             (P.Positional (P.Int (string_of_int positions))
              :: Option.to_list
                   (Option.map (fun d -> P.Keyword ("fill_value", go d)) default))
         in
         if order = []
         then shift (go input)
         else P.meth (shift (sorted (go input))) "gather" [ P.Positional (places ()) ])
    | Reduce (r, decision, x) ->
      reduce ~deferred ~checked ~scalar (Dialect.reduction ~checked r decision x)
    | Let (id, v, body) -> go (C.substitute id v body)
    | Lift (bound, body) -> go (Dialect.lifted bound body)
    | Foreign (m, f, _) ->
      Diagnostic.fail
        ~span:e.span
        Dialect_capability
        (m ^ "." ^ f ^ " is not available in Polars")
    | _ ->
      Diagnostic.fail
        ~span:e.span
        Unsupported_feature
        "This expression has no Polars lowering")

and reduce
      ?(deferred = false)
      ~checked
      ~scalar
      ({ reduction = r; input = x; drop_missing; _ } as plan : Dialect.reduction)
  =
  let source = expression ~checked ~scalar x in
  let a =
    if plan.require_present
    then batches source (P.Name "rp_complete") (dtype x.typ)
    else source
  in
  let drop a = if drop_missing then P.meth a "drop_nulls" [] else a in
  let ddof = [ P.Keyword ("ddof", P.Int "1") ] in
  let value =
    match (r : Prelude.reduction) with
    | Sum ->
      let total =
        if checked && T.repr (T.scalar x.typ) = Int
        then (
          let magnitude = P.meth (P.meth (wide a) "abs" []) "sum" [] in
          let exact =
            choose
              (P.Binary (Less_equal, magnitude, int_max))
              (P.meth (wide a) "sum" [])
              overflow
          in
          if deferred then exact else narrow ~aggregated:true exact)
        else P.meth a "sum" []
      in
      choose (P.Binary (Greater, P.meth a "count" [], P.Int "0")) total P.Null
    | Mean -> P.meth a "mean" []
    | Median -> P.meth a "median" []
    | Var -> P.meth a "var" ddof
    | Sd -> P.meth a "std" ddof
    | Min -> P.meth a "min" []
    | Max -> P.meth a "max" []
    | Count -> length
    | Distinct -> cast (P.meth (drop a) "n_unique" []) "Int64"
    | First | Last -> P.meth (drop a) (if r = First then "first" else "last") []
  in
  if plan.missing_if_any
  then choose (P.Binary (Equal, P.meth source "null_count" [], P.Int "0")) value P.Null
  else value
;;

let finite n = batches (col n) (P.Name "rp_finite") "Float64"

let checks ~checked columns =
  if not checked
  then []
  else (
    match List.filter (fun (_, x) -> Host.risky x && Host.float x) columns with
    | [] -> []
    | risky ->
      [ P.link "with_columns" (List.map (fun (n, _) -> P.Positional (finite n)) risky) ])
;;

let step ~checked ~scalar span : C.step -> P.link list =
  let go = expression ~checked ~scalar in
  let at name args = P.link ~span name args in
  function
  | Filter x -> [ at "filter" [ P.Positional (go x) ] ]
  | Mutate { name; value; by } ->
    let v = go value in
    let v = if by = [] then v else P.meth v "over" [ P.Positional (P.names by) ] in
    at "with_columns" [ P.Positional (alias name v) ] :: checks ~checked [ name, value ]
  | Select columns -> [ at "select" [ P.Positional (P.names columns) ] ]
  | Rename changes ->
    [ at
        "rename"
        [ P.Positional
            (P.Dict (List.map (fun (fresh, old) -> P.Str old, P.Str fresh) changes))
        ]
    ]
  | Summarize { by; measures } ->
    let aggregates = P.List (List.map (fun (n, x) -> alias n (go x)) measures) in
    (if by = []
     then [ at "select" [ P.Positional aggregates ] ]
     else
       [ at
           "group_by"
           [ P.Positional (P.names by); P.Keyword ("maintain_order", P.Bool true) ]
       ; P.link "agg" [ P.Positional aggregates ]
       ])
    @ checks ~checked measures
  | Arrange keys ->
    [ at
        "sort"
        [ P.Positional (P.List (List.map (fun (x, _) -> go x) keys))
        ; P.Keyword
            ( "descending"
            , P.List (List.map (fun (_, d) -> P.Bool (d = C.Descending)) keys) )
        ; P.Keyword ("nulls_last", P.Bool true)
        ]
    ]
  | Take n -> [ at "head" [ P.Positional (P.Int (string_of_int n)) ] ]
  | Distinct _ -> [ at "unique" [ P.Keyword ("maintain_order", P.Bool true) ] ]
  | Assert_key columns ->
    [ at "pipe" [ P.Positional (P.Name "rp_assert_key"); P.Positional (P.names columns) ]
    ]
  | Assert_present columns ->
    [ at
        "pipe"
        [ P.Positional (P.Name "rp_assert_present"); P.Positional (P.names columns) ]
    ]
  | Assert_cutoff { place; count; columns } ->
    [ at
        "pipe"
        [ P.Positional (P.Name "rp_assert_cutoff")
        ; P.Positional (P.Str place)
        ; P.Positional (P.Int (string_of_int count))
        ; P.Positional (P.names columns)
        ]
    ]
  | Assert_total columns ->
    [ at
        "pipe"
        [ P.Positional (P.Name "rp_assert_total"); P.Positional (P.names columns) ]
    ]
  | Pivot_longer { ids; columns; names_to; values_to; _ } ->
    [ at
        "unpivot"
        [ P.Positional (P.names columns)
        ; P.Keyword ("index", P.names ids)
        ; P.Keyword ("variable_name", P.Str names_to)
        ; P.Keyword ("value_name", P.Str values_to)
        ]
    ]
  | Pivot_wider { ids; names_from; values_from; levels } ->
    (if checked
     then
       [ at
           "pipe"
           (positional
              [ P.Name "rp_pivot_keys"; P.names ids; P.Str names_from; P.names levels ])
       ]
     else [])
    @ [ at
          "pivot"
          [ P.Positional (P.Str names_from)
          ; P.Keyword ("on_columns", P.names levels)
          ; P.Keyword ("index", P.names ids)
          ; P.Keyword ("values", P.Str values_from)
          ]
      ]
;;

let file (f : C.file) ~path =
  let scan =
    match f.format with
    | Parquet ->
      P.Chain
        ( P.Call (pl "scan_parquet", [ P.Positional path ])
        , [ P.link "select" [ P.Positional (P.names (List.map fst f.columns)) ]
          ; P.link
              "cast"
              [ P.Positional
                  (P.Dict (List.map (fun (n, t) -> P.Str n, pl (dtype t)) f.columns))
              ]
          ] )
    | format ->
      P.Call
        ( pl "scan_csv"
        , [ P.Positional path ]
          @ (if format = Input.Tsv then [ P.Keyword ("separator", P.Str "\t") ] else [])
          @ [ P.Keyword
                ( "schema_overrides"
                , P.Dict (List.map (fun (n, t) -> P.Str n, pl (dtype t)) f.columns) )
            ; P.Keyword ("null_values", P.Str "")
            ] )
  in
  P.Chain
    ( scan
    , [ P.link
          "with_columns"
          [ P.Positional
              (P.meth
                 (P.Call (pl "col", [ P.Positional (pl "Float64") ]))
                 "fill_nan"
                 [ P.Positional P.Null ])
          ]
      ] )
;;

let chain base = function
  | [] -> base
  | links -> P.Chain (base, links)
;;

let frame_function body = P.Lambda ([ "rp_frame" ], body (P.Name "rp_frame"))

let select_values values frame =
  P.Chain (frame, [ P.link "select" [ P.Positional values ] ])
;;

let staged ~checked ~scalar (s : C.stage) =
  let go = expression ~checked ~scalar in
  let apply =
    frame_function (fun frame -> chain frame (step ~checked ~scalar s.at s.step))
  in
  let checked_by helper witness =
    P.call helper [ apply; frame_function (select_values witness) ]
  in
  match s.step with
  | Filter x -> checked_by "rp_check_input" (go x)
  | Mutate { name; _ } -> checked_by "rp_check_output" (P.Str name)
  | Summarize { measures; _ } ->
    checked_by "rp_check_output" (P.names (List.map fst measures))
  | Arrange keys ->
    checked_by
      "rp_check_output"
      (P.List
         (List.mapi (fun i (x, _) -> alias (Printf.sprintf "rp_key%d" i) (go x)) keys))
  | Select _
  | Rename _
  | Take _
  | Distinct _
  | Assert_key _
  | Assert_present _
  | Assert_total _
  | Assert_cutoff _
  | Pivot_longer _
  | Pivot_wider _ -> P.call "rp_unchecked" [ apply ]
;;

let rec render ~checked ~scalar ~name ~path (t : C.table) =
  let base =
    match t.source with
    | Read f | Load { file = f; _ } -> file f ~path:(path f.location)
    | Bound id -> P.Name (name id)
    | Join { left; right; key; kind; covered; relationship } ->
      let joined l r =
        let l =
          if covered
          then P.call "rp_covered" [ l; r; P.Str key; P.Str (C.join_name kind) ]
          else l
        in
        let l =
          match relationship with
          | Some ((One_to_one | Many_to_one | One_to_many) as rel) when checked ->
            P.call "rp_relationship" [ l; r; P.Str key; P.Str (C.relationship_name rel) ]
          | Some _ | None -> l
        in
        let fields =
          C.names left
          @
          match kind with
          | Semi | Anti -> []
          | _ -> List.filter (( <> ) key) (C.names right)
        in
        let probe, build, kind =
          match kind with
          | Right -> r, l, C.Left
          | _ -> l, r, kind
        in
        P.Chain
          ( probe
          , [ P.link
                "join"
                ([ P.Positional build
                 ; P.Keyword ("on", P.Str key)
                 ; P.Keyword ("how", P.Str (C.join_name kind))
                 ; P.Keyword
                     ( "maintain_order"
                     , P.Str
                         (match kind with
                          | Full -> "left_right"
                          | _ -> "left") )
                 ]
                 @ [ P.Keyword ("nulls_equal", P.Bool false)
                   ; P.Keyword ("coalesce", P.Bool true)
                   ])
            ; P.link "select" [ P.Positional (P.names fields) ]
            ] )
      in
      let l = render ~checked ~scalar ~name ~path left
      and r = render ~checked ~scalar ~name ~path right in
      if checked
      then
        P.call
          "rp_joined"
          [ l
          ; r
          ; P.Lambda
              ([ "rp_left"; "rp_right" ], joined (P.Name "rp_left") (P.Name "rp_right"))
          ]
      else joined l r
  in
  match checked, C.stages t with
  | false, stages ->
    chain
      base
      (List.concat_map (fun (s : C.stage) -> step ~checked ~scalar s.at s.step) stages)
  | true, [] -> base
  | true, stages ->
    P.call "rp_staged" [ base; P.List (List.map (staged ~checked ~scalar) stages) ]
;;

let table ~checked ~scalar ~name ~path t =
  render ~checked ~scalar ~name ~path (Dialect.table ~checked t)
;;
