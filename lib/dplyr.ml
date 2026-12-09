module C = TransformIR
module T = Types
module R = R_syntax

let double e = R.call "as.numeric" [ e ]
let integer i = R.Number (Integer.to_string i)

let integer_text e =
  R.Call
    ( R.Name "format"
    , [ R.Positional e
      ; R.Named ("scientific", R.Logical false)
      ; R.Named ("trim", R.Logical true)
      ] )
;;

let if_else c a b =
  R.qualified "dplyr" "if_else" [ R.Positional c; R.Positional a; R.Positional b ]
;;

let all_of names = R.call "all_of" [ R.strings names ]

let missing typ =
  match T.repr (T.scalar typ) with
  | Int | Float -> R.Na_real
  | String -> R.Na_character
  | Date -> R.call "as.Date" [ R.Na ]
  | _ -> R.Na
;;

let operator : Syntax.binary -> R.operator = function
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
  | Approx -> invalid_arg "~= lowers to rp_approx"
  | And -> Both
  | Or -> Either
;;

let posix a field = R.Dollar (R.call "as.POSIXlt" [ a ], field)
let plus a n = R.Binary (Add, a, R.Number n)
let monday_offset a = R.Binary (Modulo, plus (posix a "wday") "6L", R.Number "7L")

let dates (row : Prelude.row) args =
  match row, args with
  | Year_of, [ a ] -> Some (double (plus (posix a "year") "1900L"))
  | Month_of, [ a ] -> Some (double (plus (posix a "mon") "1L"))
  | Day_of, [ a ] -> Some (double (posix a "mday"))
  | Wday, [ a ] -> Some (double (plus (monday_offset a) "1L"))
  | Yday, [ a ] -> Some (double (plus (posix a "yday") "1L"))
  | Floor_year, [ a ] ->
    Some (R.call "as.Date" [ R.call "format" [ a; R.String "%Y-01-01" ] ])
  | Floor_month, [ a ] ->
    Some (R.call "as.Date" [ R.call "format" [ a; R.String "%Y-%m-01" ] ])
  | Floor_week, [ a ] -> Some (R.Binary (Subtract, a, monday_offset a))
  | (Days | Months), [ n ] -> Some (R.call "as.integer" [ n ])
  | Years, [ n ] -> Some (R.Binary (Multiply, R.call "as.integer" [ n ], R.Number "12L"))
  | Parse_date, [ s; f ] -> Some (R.call "rp_parse_date" [ s; f ])
  | _ -> None
;;

let date_arithmetic (op : Syntax.binary) ta tb a b =
  match op, T.repr (T.scalar ta), T.repr (T.scalar tb) with
  | Add, Date, Period -> Some (R.call "rp_add_months" [ a; b ])
  | Sub, Date, Period -> Some (R.call "rp_add_months" [ a; R.Negate b ])
  | Sub, Date, Date -> Some (double (R.Binary (Subtract, a, b)))
  | _ -> None
;;

let builtin (row : Prelude.row) args =
  match dates row args with
  | Some e -> e
  | None ->
    (match row, args with
     | Abs, [ x ] -> R.call "abs" [ x ]
     | Sign, [ x ] -> R.call "sign" [ x ]
     | Sqrt, [ x ] -> R.call "sqrt" [ x ]
     | Exp, [ x ] -> R.call "exp" [ x ]
     | Log, [ x ] -> R.call "log" [ x ]
     | Log2, [ x ] -> R.call "log2" [ x ]
     | Log10, [ x ] -> R.call "log10" [ x ]
     | Floor, [ x ] -> R.call "floor" [ x ]
     | Ceiling, [ x ] -> R.call "ceiling" [ x ]
     | Trunc, [ x ] -> R.call "trunc" [ x ]
     | Round, [ x ] -> R.call "round" [ x ]
     | Round_digits, [ x; d ] -> R.call "round" [ x; R.call "as.integer" [ d ] ]
     | Pmin, [ a; b ] -> R.call "pmin" [ a; b ]
     | Pmax, [ a; b ] -> R.call "pmax" [ a; b ]
     | Present, [ x ] -> R.Not (R.call "is.na" [ x ])
     | Absent, [ x ] -> R.call "is.na" [ x ]
     | Length, [ x ] ->
       double
         (R.Call (R.Name "nchar", [ R.Positional x; R.Named ("type", R.String "chars") ]))
     | Lower, [ x ] -> R.call "tolower" [ x ]
     | Upper, [ x ] -> R.call "toupper" [ x ]
     | Trim, [ x ] -> R.call "trimws" [ x ]
     | Starts, [ x; p ] -> R.call "startsWith" [ x; p ]
     | Ends, [ x; p ] -> R.call "endsWith" [ x; p ]
     | Detect, [ x; p ] ->
       if_else
         (R.call "is.na" [ x ])
         R.Na
         (R.Call
            ( R.Name "grepl"
            , [ R.Positional p; R.Positional x; R.Named ("perl", R.Logical true) ] ))
     | _ -> invalid_arg "Wrong arguments to a builtin")
;;

let vector_reduction names (r : Prelude.reduction) policy (x : C.expr) value =
  R.call
    "rp_vreduce"
    [ R.String (Host.reduction_kind names r x)
    ; R.String (Host.policy_name names policy)
    ; value
    ]
;;

let rec expression names (e : C.expr) : R.expr =
  let go = expression names in
  match e.node with
  | Column n -> R.Name n
  | Variable { stamp = 0; name } -> R.Name name
  | Variable id -> R.Dollar (R.Name ".env", Host.name names id)
  | Constant (Int i | Number i) -> integer i
  | Constant (Float f) -> R.Number (R.number f)
  | Constant (Bool b) -> R.Logical b
  | Constant (Text s) -> R.String s
  | Constant (Date d) -> R.call "as.Date" [ R.String (Calendar.to_iso d) ]
  | Absent -> missing e.typ
  | If (c, a, b) when C.shape c = Scalar -> R.If (go c, go a, go b)
  | If (c, a, b) -> if_else (go c) (go a) (go b)
  | Guarded (selects, value) ->
    R.If
      ( R.Call
          (R.Name "any", [ R.Positional (go selects); R.Named ("na.rm", R.Logical true) ])
      , go value
      , R.Na )
  | Coalesce (a, b) ->
    R.qualified "dplyr" "coalesce" [ R.Positional (go a); R.Positional (go b) ]
  | Builtin (row, args) -> builtin row (List.map go args)
  | Convert x -> go x
  | Unary (Not, x) -> R.Not (go x)
  | Unary (Negate, x) -> R.Negate (go x)
  | Binary (Approx, a, b) -> R.call "rp_approx" [ go a; go b ]
  | Binary (((Add | Sub | Mul) as op), a, b)
    when Host.checked names && Host.integer a && Host.integer b ->
    R.call "rp_int" [ R.Binary (operator op, go a, go b) ]
  | Binary (op, a, b) ->
    Option.value
      (date_arithmetic op a.typ b.typ (go a) (go b))
      ~default:(R.Binary (operator op, go a, go b))
  | Require x when Host.checked names -> R.call "rp_present" [ go x ]
  | Require x -> go x
  | Count -> double (R.qualified "dplyr" "n" [])
  | Reduce (r, C.Decided policy, x) when C.shape x = Scalar ->
    vector_reduction names r policy x (go x)
  | Reduce (r, decision, x) ->
    reduce names (Dialect.reduction ~checked:(Host.checked names) r decision x)
  | Let (id, v, body) -> R.Block ([ Host.name names id, go v ], go body)
  | Lift (bound, body) -> go (Dialect.lifted bound body)
  | Member (x, { node = List items; _ }) ->
    let x = go x in
    if_else
      (R.call "is.na" [ x ])
      R.Na
      (R.Binary (In_set, x, R.call "c" (List.map go items)))
  | Text pieces -> text names pieces
  | Apply (f, args) -> R.Call (go f, List.map (fun a -> R.Positional (go a)) args)
  | Call _ -> invalid_arg "A helper call reached dplyr before lowering"
  | Foreign (m, f, _) ->
    Diagnostic.fail
      ~span:e.span
      Dialect_capability
      ("R target cannot execute the Python capability " ^ m ^ "." ^ f)
  | Member _
  | Each _
  | Sequence _
  | Element _
  | Slice _
  | Match _
  | Lambda _
  | Construct _
  | Tuple _
  | List _
  | Record _
  | Field _
  | Table _ ->
    Diagnostic.fail
      ~span:e.span
      Unsupported_feature
      "This expression has no dplyr lowering"

and reduce names ({ reduction = r; input; drop_missing; _ } as plan : Dialect.reduction) =
  let source = expression names input in
  let x = if plan.require_present then R.call "rp_present" [ source ] else source in
  let present f = R.Call (f, [ R.Positional x; R.Named ("na.rm", R.Logical true) ]) in
  let unless_empty value = if_else (R.call "all" [ R.call "is.na" [ x ] ]) R.Na value in
  let value =
    match (r : Prelude.reduction) with
    | Mean ->
      R.qualified
        "dplyr"
        "na_if"
        [ R.Positional (present (R.Name "mean")); R.Positional R.Not_a_number ]
    | Median -> present (R.Namespaced ("stats", "median"))
    | Var -> present (R.Namespaced ("stats", "var"))
    | Sd -> present (R.Namespaced ("stats", "sd"))
    | Sum when Host.checked names && Host.integer input ->
      unless_empty (R.call "rp_int_sum" [ x ])
    | Sum -> unless_empty (present (R.Name "sum"))
    | Min -> unless_empty (present (R.Name "min"))
    | Max -> unless_empty (present (R.Name "max"))
    | Distinct ->
      double
        (R.qualified
           "dplyr"
           "n_distinct"
           [ R.Positional x; R.Named ("na.rm", R.Logical drop_missing) ])
    | First | Last ->
      R.qualified
        "dplyr"
        (if r = First then "first" else "last")
        [ R.Positional x; R.Named ("na_rm", R.Logical drop_missing) ]
    | Count -> double (R.qualified "dplyr" "n" [])
  in
  if plan.missing_if_any then if_else (R.call "anyNA" [ source ]) R.Na value else value

and text names pieces =
  let shown =
    List.filter_map
      (function
        | C.Shown (x, _) when T.is_optional x.typ -> Some (expression names x)
        | _ -> None)
      pieces
  in
  let part = function
    | C.Fixed s -> R.String s
    | Shown (x, format) ->
      let v = expression names x in
      (match format, T.repr (T.scalar x.typ) with
       | Some spec, _ ->
         R.call "rp_format_number" [ v; R.String (Host.number_format x spec) ]
       | None, String -> v
       | None, Int -> integer_text v
       | None, Float -> R.call "rp_float" [ v ]
       | None, Bool -> if_else v (R.String "TRUE") (R.String "FALSE")
       | None, _ -> R.call "as.character" [ v ])
  in
  let joined = R.call "paste0" (List.map part pieces) in
  match shown with
  | [] -> joined
  | first :: rest ->
    if_else
      (List.fold_left
         (fun a b -> R.Binary (Either, a, R.call "is.na" [ b ]))
         (R.call "is.na" [ first ])
         rest)
      R.Na_character
      joined
;;

let checked names e =
  let v = expression names e in
  if Host.checked names && Host.risky e then R.call "rp_finite" [ v ] else v
;;

let deferred_counts measures =
  List.filter_map
    (fun (name, (x : C.expr)) ->
       match x.node with
       | Count | Reduce (Count, Decided (Skip | Fail), _) -> Some name
       | _ -> None)
    measures
;;

let step names : C.step -> R.expr = function
  | Filter x -> R.call "filter" [ expression names x ]
  | Mutate { name; value; by } ->
    R.Call
      ( R.Name "mutate"
      , R.Named (name, checked names value)
        :: (if by = [] then [] else [ R.Named (".by", all_of by) ]) )
  | Select columns -> R.call "select" [ all_of columns ]
  | Rename changes ->
    R.Call
      (R.Name "rename", List.map (fun (fresh, old) -> R.Named (fresh, R.Name old)) changes)
  | Summarize { by; measures } ->
    let deferred = deferred_counts measures in
    let measure (n, x) =
      R.Named
        (n, if List.mem n deferred then R.qualified "dplyr" "n" [] else checked names x)
    in
    R.Call
      ( R.Name "summarise"
      , List.map measure measures @ if by = [] then [] else [ R.Named (".by", all_of by) ]
      )
  | Arrange keys ->
    R.call
      "arrange"
      (List.map
         (fun (x, d) ->
            let x = expression names x in
            if d = C.Descending then R.call "desc" [ x ] else x)
         keys)
  | Take n -> R.Call (R.Name "slice_head", [ R.Named ("n", R.Number (string_of_int n)) ])
  | Distinct _ -> R.call "distinct" []
  | Assert_key columns -> R.call "rp_assert_key" [ R.strings columns ]
  | Pivot_longer { columns; names_to; values_to; _ } ->
    R.qualified
      "tidyr"
      "pivot_longer"
      [ R.Positional (all_of columns)
      ; R.Named ("names_to", R.String names_to)
      ; R.Named ("values_to", R.String values_to)
      ]
  | Pivot_wider { ids; names_from; values_from; levels } ->
    R.call
      "rp_wider"
      [ R.strings ids; R.String names_from; R.String values_from; R.strings levels ]
;;

let file names (f : C.file) =
  let read =
    R.call
      "rp_read"
      [ R.String f.path
      ; R.String (Input.format_name f.format)
      ; R.Call
          ( R.Name "c"
          , List.map (fun (n, t) -> R.Named (n, R.String (Host.column_kind t))) f.columns
          )
      ]
  in
  if Host.checked names then R.qualified "dplyr" "collect" [ R.Positional read ] else read
;;

let rec render names (t : C.table) =
  let base =
    match t.source with
    | Read f | Load { file = f; _ } -> file names f
    | Bound id -> R.Name (Host.name names id)
    | Join { left; right; key; kind; relationship; covered } ->
      let left_table = render names left
      and right_table = render names right in
      let left_table =
        if covered
        then
          R.call
            "rp_covered"
            [ left_table; right_table; R.String key; R.String (C.join_name kind) ]
        else left_table
      in
      R.Call
        ( R.Name (C.join_name kind ^ "_join")
        , [ R.Positional left_table
          ; R.Positional right_table
          ; R.Named ("by", R.String key)
          ; R.Named ("na_matches", R.String "never")
          ]
          @
          match relationship with
          | None -> []
          | Some r ->
            [ R.Named
                ( "relationship"
                , R.String
                    (String.map
                       (function
                         | '_' -> '-'
                         | c -> c)
                       (C.relationship_name r)) )
            ] )
  in
  List.fold_left
    (fun input (s : C.stage) ->
       match s.step with
       | Summarize { measures; _ } as kind ->
         let summarised = R.pipe input (R.Located (s.at, step names kind)) in
         (match deferred_counts measures with
          | [] -> summarised
          | counts ->
            R.pipe
              summarised
              (R.Located
                 ( s.at
                 , R.Call
                     ( R.Name "mutate"
                     , List.map (fun n -> R.Named (n, double (R.Name n))) counts ) )))
       | kind -> R.pipe input (R.Located (s.at, step names kind)))
    base
    t.stages
;;

let table names t = render names (Dialect.table ~checked:(Host.checked names) t)

let integer_columns (t : C.table) =
  R.strings
    (List.filter_map
       (fun (n, typ) -> if T.scalar typ = Int then Some n else None)
       t.schema)
;;
