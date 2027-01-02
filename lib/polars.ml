module C = Program
module T = Ground
module P = Python_syntax

let pl name = P.Attribute (P.Name "pl", name)
let col n = P.Call (pl "col", [ P.Positional (P.Str n) ])
let positional xs = List.map (fun x -> P.Positional x) xs
let cast_to x dtype = P.meth x "cast" [ P.Positional dtype ]
let cast x dtype = cast_to x (pl dtype)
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
  match T.levels t, T.scalar t with
  | Some levels, _ -> P.Call (pl "Enum", [ P.Positional (P.names levels) ])
  | None, Int -> pl "Int64"
  | None, Float -> pl "Float64"
  | None, Bool -> pl "Boolean"
  | None, Date -> pl "Date"
  | None, Time -> pl "Time"
  | None, Duration -> pl "Duration"
  | None, Period -> pl "Int64"
  | None, _ -> pl "String"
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

let int_max = P.Int (Integer.to_string Integer.max)
let int_min = P.Unary (Negate, int_max)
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

let truncate x every =
  P.meth (P.Attribute (x, "dt")) "truncate" [ P.Positional (P.Str every) ]
;;

let rec filled args : Host_code.t -> P.expr =
  let native ({ from; name } : Host_code.name) =
    match from with
    | None -> P.Name name
    | Some from -> P.Attribute (P.Name from, name)
  in
  let given : Host_code.argument -> P.argument = function
    | Positional x -> P.Positional (filled args x)
    | Named (n, x) -> P.Keyword (n, filled args x)
  in
  function
  | Argument i -> List.nth args i
  | Matching ({ argument; refusal; _ } as matching) ->
    (match P.unlocated (List.nth args argument) with
     | P.Str s -> P.Str (Host_code.regex matching s)
     | _ -> Diagnostic.fail Dialect_capability refusal)
  | Text s -> P.Str s
  | Whole i -> P.Int (string_of_int i)
  | Name n -> native n
  | Call (f, given_args) -> P.Call (native f, List.map given given_args)
  | Method (x, name, given_args) ->
    P.meth (filled args x) name (List.map given given_args)
  | Attribute (x, name) -> P.Attribute (filled args x, name)
  | Operation (op, a, b) ->
    let op : P.operator =
      match op with
      | Greater -> Greater
      | Greater_equal -> Greater_equal
      | Less -> Less
      | Subtract -> Subtract
    in
    P.Binary (op, filled args a, filled args b)
  | Applied (parameter, body, x) ->
    P.Call (P.Lambda ([ parameter ], filled args body), [ P.Positional (filled args x) ])
;;

let builtin (row : Prelude.row) args =
  let on x name = P.meth x name [] in
  let text x name args = P.meth (P.Attribute (x, "str")) name (positional args) in
  match row, args with
  | Floor_year, [ x ] -> truncate x "1y"
  | Floor_month, [ x ] -> truncate x "1mo"
  | Floor_week, [ x ] -> truncate x "1w"
  | Days, [ n ] -> P.Call (pl "duration", [ P.Keyword ("days", n) ])
  | Months, [ n ] -> n
  | Floor, [ x ] -> on x "floor"
  | Round_digits, [ x; d ] ->
    P.meth x "round" [ P.Positional d; P.Keyword ("mode", P.Str "half_to_even") ]
  | Pmin, [ a; b ] -> extreme Less_equal a b
  | Pmax, [ a; b ] -> extreme Greater_equal a b
  | Present, [ x ] -> on x "is_not_null"
  | Absent, [ x ] -> on x "is_null"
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

let columnar ?(fields = []) =
  C.exists (fun e ->
    match e.node with
    | Variable id -> List.mem_assoc id.C.stamp fields
    | Reduce (_, _, x) when C.shape x = Scalar -> false
    | Column _ | Reduce _ | Window _ | Count -> true
    | _ -> false)
;;

let joined parts =
  P.Call
    (pl "concat_str", [ P.Positional (P.List parts); P.Keyword ("separator", P.Str "") ])
;;

type part =
  { text : P.expr
  ; before : P.expr
  ; after : P.expr option
  ; fields : (int * P.expr) list
  }

type parts =
  | Row of P.expr
  | Segments of P.expr

(* Each segment ends with one match. Its neighbours are the characters that a
   word boundary can read. *)
let in_matches ~span ~every x (r : Replacement.t) inside =
  let str e name args = P.meth (P.Attribute (e, "str")) name (positional args) in
  let before = "(?<_before>(?s:.*?))" in
  let part text ~within ~before ~after ~last =
    let groups =
      str within "extract_groups" [ P.Str (Replacement.around r Rust ~before ~after) ]
    in
    let field name =
      P.meth (P.Attribute (groups, "struct")) "field" (positional [ P.Str name ])
    in
    { text
    ; before = field "_before"
    ; after = Option.map field last
    ; fields =
        List.map (fun ((id : C.id), name) -> id.stamp, field name) (Replacement.fields r)
    }
  in
  let row () =
    Row
      (inside
         (part x ~within:x ~before ~after:"(?<_after>(?s:.*))" ~last:(Some "_after")))
  in
  let segments within one =
    let pattern =
      Printf.sprintf "(?s:.*?)(?:%s)|(?s:.+)" (Regex.lower Rust (Replacement.pattern r))
    in
    let element = P.Call (pl "element", []) in
    let value =
      inside
        (part
           element
           ~within:(within element)
           ~before:(one ^ before)
           ~after:one
           ~last:None)
    in
    Segments
      (P.Attribute
         ( P.meth
             (P.Attribute (str x "extract_all" [ P.Str pattern ], "list"))
             "eval"
             (positional [ value ])
         , "list" ))
  in
  let neighbours element =
    let edge by side =
      P.meth
        (str (P.meth element "shift" (positional [ by ])) side [ P.Int "1" ])
        "fill_null"
        (positional [ P.Str "\n" ])
    in
    joined [ edge (P.Int "1") "tail"; element; edge (P.Unary (Negate, P.Int "1")) "head" ]
  in
  if not every
  then row ()
  else (
    match Regex.surroundings (Replacement.pattern r) with
    | One_match -> row ()
    | Ignored -> segments Fun.id ""
    | Neighbours -> segments neighbours "(?s:.)"
    | Whole_text ->
      Diagnostic.fail
        ~span
        Dialect_capability
        (Printf.sprintf
           "Polars cannot replace every match of %s with a computed value, because ^ or \
            $ is in only some of its branches. Give each branch the same anchor, or \
            build the replacement from {d.name} fields alone"
           (Regex.source (Replacement.pattern r))))
;;

let rec expression ?(fields = []) ~checked ~scalar (e : C.expr) : P.expr =
  let go = expression ~fields ~checked ~scalar in
  if not (columnar ~fields e)
  then P.Call (pl "lit", [ P.Positional (scalar e); P.Keyword ("dtype", dtype e.typ) ])
  else (
    match e.node with
    | Column n -> col n
    | Variable id -> List.assoc id.stamp fields
    | If (c, a, b) -> choose (go c) (go a) (go b)
    | Coalesce (a, b) -> P.Call (pl "coalesce", positional [ go a; go b ])
    | Builtin (Parse (Primitive_text kind, invalid), [ s ]) ->
      let text = go s in
      (match invalid with
       | Is_missing -> parse_primitive kind text
       | Fails when checked -> parse_primitive kind text
       | Fails -> read_primitive kind text)
    | Builtin (Parse (Stored_value [], _), _) ->
      P.Call (pl "lit", [ P.Positional P.Null; P.Keyword ("dtype", dtype e.typ) ])
    | Builtin (Parse (Stored_value mapping, invalid), [ x ]) ->
      let total = invalid = Fails && not checked in
      let levels = Host.stored e.span mapping in
      if Host.stored_as_named levels
      then
        P.meth
          (go x)
          "cast"
          (P.Positional (dtype e.typ)
           :: (if total then [] else [ P.Keyword ("strict", P.Bool false) ]))
      else (
        let level (tag, value) =
          let typ = T.single (T.scalar x.typ) in
          scalar (C.solved e.span typ (Constant value)), P.Str tag
        in
        P.meth
          (go x)
          "replace_strict"
          ([ P.Positional (P.Dict (List.map level levels)) ]
           @ (if total then [] else [ P.Keyword ("default", P.Null) ])
           @ [ P.Keyword ("return_dtype", dtype e.typ) ]))
    | Builtin (Parse (Date_text, Fails), [ s; { node = Constant (Picture p); _ } ]) ->
      let text = go s
      and format = P.Str (Date_format.strftime p) in
      if checked then parse_date text format else parse_date_strictly text format
    | Builtin (Parse (Date_text, Is_missing), [ s; { node = Constant (Picture p); _ } ])
      -> parse_date (go s) (P.Str (Date_format.strftime p))
    | Absolute_path _ -> P.Call (pl "lit", [ P.Positional (scalar e) ])
    | Builtin (Round_digits, [ x; digits ]) ->
      if columnar ~fields digits
      then
        Diagnostic.fail
          ~span:digits.span
          Dialect_capability
          "Polars rounds a whole column to one number of digits";
      builtin Round_digits [ go x; scalar digits ]
    | Builtin (row, args) ->
      (match Host.replacement row args with
       | Some (x, every, r) -> replaced ~checked ~scalar ~span:e.span ~every (go x) r
       | None -> builtin row (List.map go (Host.patterns Rust row args)))
    | Invoke (f, _, args) -> filled (List.map go args) (Function.native f).polars
    | Foreign ("polars", "sqrt", [ x ]) -> P.meth (go x) "sqrt" []
    | Convert x when T.levels e.typ <> None ->
      P.meth (go x) "cast" [ P.Positional (dtype e.typ) ]
    | Convert x when checked && T.scalar x.typ = Float && T.scalar e.typ = Int ->
      P.meth
        (go x)
        "cast"
        [ P.Positional (pl "Int64"); P.Keyword ("strict", P.Bool false) ]
    | Convert x when T.scalar e.typ = Int -> cast (go x) "Int64"
    | Convert x -> cast (go x) "Float64"
    | Nominal x -> go x
    | Count -> length
    | Each ([ (id, ({ node = Sequence _; _ } as range)) ], { node = Convert x; _ })
      when x.node = Variable id -> cast (go range) "Float64"
    | Sequence (first, last) ->
      P.Call (pl "int_range", positional [ go first; P.Binary (Add, go last, P.Int "1") ])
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
    | Binary (((Add | Sub) as op), a, b) when T.scalar a.typ = Date ->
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
      (match op, T.scalar b.typ with
       | Add, Period -> offset ""
       | Sub, Period -> offset "-"
       | Sub, Date ->
         cast
           (P.meth (P.Attribute (P.Binary (Subtract, go a, go b), "dt")) "total_days" [])
           "Int64"
       | _ -> P.Binary (operator op, go a, go b))
    | Binary (op, a, b) -> P.Binary (operator op, go a, go b)
    | Require x -> go x
    | Member (x, { node = List items; _ }) ->
      P.meth (go x) "is_in" [ P.Positional (P.List (List.map scalar items)) ]
    | Text pieces ->
      let part = function
        | C.Fixed s -> P.Call (pl "lit", [ P.Positional (P.Str s) ])
        | Shown (x, format) ->
          let v = go x in
          (match format, T.scalar x.typ with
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
       | Ranking { ties; input; decision } ->
         let x = go input in
         let method_, kind =
           match ties with
           | Average_ties -> "average", "Float64"
           | Min_ties -> "min", "Int64"
           | Max_ties -> "max", "Int64"
           | Dense_ties -> "dense", "Int64"
         in
         let ranked = cast (P.meth x "rank" [ P.Positional (P.Str method_) ]) kind in
         if C.decided decision = Keep && T.is_optional input.typ
         then choose (P.Binary (Equal, P.meth x "null_count" [], P.Int "0")) ranked P.Null
         else ranked
       | Running { average; input; decision } ->
         let x = go input in
         let x = if order = [] then x else sorted x in
         let total = P.meth x "cum_sum" [] in
         let value =
           if average
           then
             P.meth
               (P.Binary (Divide, total, P.meth x "cum_count" []))
               "clip"
               (positional [ P.meth x "cum_min" []; P.meth x "cum_max" [] ])
           else total
         in
         let value =
           if C.decided decision = Keep && T.is_optional input.typ
           then
             choose
               (P.Unary (Invert, P.meth (P.meth x "is_null" []) "cum_max" []))
               value
               P.Null
           else value
         in
         if order = [] then value else P.meth value "gather" [ P.Positional (places ()) ]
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
    | Reduce (r, decision, x) -> reduce (Dialect.reduction ~checked r decision x) (go x)
    | Rowwise { values; body } ->
      (match Dialect.rowwise values body with
       | Expression x -> go x
       | Reduction (r, decision, item) ->
         let whole (x : C.expr) =
           match r, x.node with
           | Defined { exact = Within_range; _ }, Convert inner
             when T.scalar inner.typ = Int -> Some inner
           | _ -> None
         in
         let numbers = List.filter_map whole values in
         let exact = List.compare_lengths numbers values = 0 in
         reduce_row
           ~exact
           (Dialect.reduction ~checked r decision item)
           (List.map go (if exact then numbers else values)))
    | Let (id, v, body) -> go (C.substitute id v body)
    | Call { inline = body; _ } -> go body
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

and replaced ~checked ~scalar ~span ~every x (r : Replacement.t) =
  match Replacement.pieces r with
  | Some pieces ->
    let written = function
      | Replacement.Fixed s -> String.concat "$$" (String.split_on_char '$' s)
      | Group name when name = Regex.whole_match -> "${0}"
      | Group name -> "${" ^ name ^ "}"
    in
    P.meth
      (P.Attribute (x, "str"))
      (if every then "replace_all" else "replace")
      (positional
         [ P.Str (Replacement.capture r Rust)
         ; P.Str (String.concat "" (List.map written pieces))
         ])
  | None ->
    let changed { text; before; after; fields } =
      let body = expression ~fields ~checked ~scalar (Replacement.body r) in
      P.Call
        ( pl "coalesce"
        , positional [ joined ((before :: [ body ]) @ Option.to_list after); text ] )
    in
    (match in_matches ~span ~every x r changed with
     | Row changed -> changed
     | Segments segments -> P.meth segments "join" (positional [ P.Str "" ]))

and reduce ({ reduction = r; drop_missing; _ } as plan : Dialect.reduction) source =
  let drop a = if drop_missing then P.meth source "drop_nulls" [] else a in
  let least = P.meth source "min" []
  and greatest = P.meth source "max" [] in
  let exactly (exact : Definition.exact) aggregate =
    match exact with
    | Within_range -> P.meth (aggregate source) "clip" (positional [ least; greatest ])
    | From_least -> aggregate (P.Binary (Subtract, source, least))
    | As_given -> aggregate source
  in
  let value =
    match (r : Prelude.reduction) with
    | Fold Add ->
      choose
        (P.Binary (Greater, P.meth source "count" [], P.Int "0"))
        (P.meth source "sum" [])
        P.Null
    | Defined { exact; polars = { aggregate; options; _ }; _ } ->
      exactly exact (fun x ->
        P.meth
          x
          aggregate
          (List.map (fun (name, n) -> P.Keyword (name, P.Int (string_of_int n))) options))
    | Fold Multiply ->
      choose
        (P.Binary (Greater, P.meth source "count" [], P.Int "0"))
        (P.meth source "product" [])
        P.Null
    | Fold Least -> least
    | Fold Greatest -> greatest
    | Fold ((Either | Both) as f) ->
      P.meth
        source
        (Prelude.reduction_name (Fold f))
        (if drop_missing then [] else [ P.Keyword ("ignore_nulls", P.Bool false) ])
    | Count -> length
    | Distinct -> cast (P.meth (drop source) "n_unique" []) "Int64"
    | First | Last -> P.meth (drop source) (if r = First then "first" else "last") []
  in
  if plan.missing_if_any
  then choose (P.Binary (Equal, P.meth source "null_count" [], P.Int "0")) value P.Null
  else value

and reduce_row
      ~exact
      ({ reduction = r; input; policy; _ } as plan : Dialect.reduction)
      values
  =
  let optional = T.is_optional input.typ in
  let native name options = P.Call (pl name, positional values @ options) in
  let across name = native (name ^ "_horizontal") in
  let keeping = [ P.Keyword ("ignore_nulls", P.Bool false) ] in
  let keeps = optional && policy = Keep in
  let first_present values = P.Call (pl "coalesce", positional values) in
  let unless_absent value =
    if optional
    then choose (P.meth (first_present values) "is_not_null" []) value P.Null
    else value
  in
  let unless_missing value =
    if keeps
    then
      choose
        (P.Call
           ( pl "all_horizontal"
           , positional (List.map (fun x -> P.meth x "is_not_null" []) values) ))
        value
        P.Null
    else value
  in
  let filled fallback =
    if optional && plan.drop_missing
    then
      List.map (fun x -> P.meth x "fill_null" [ P.Positional (P.Bool fallback) ]) values
    else values
  in
  match r with
  | Fold Add when keeps -> across "sum" keeping
  | Fold Add -> unless_absent (across "sum" [])
  | Defined { exact = range; polars = { across_rows = Some name; _ }; _ } ->
    let value = native name (if keeps then keeping else []) in
    (match range with
     | Within_range when not exact ->
       P.meth value "clip" (positional [ across "min" []; across "max" [] ])
     | Within_range | From_least | As_given -> value)
  | Fold Least -> unless_missing (across "min" [])
  | Fold Greatest -> unless_missing (across "max" [])
  | Fold Either -> P.Call (pl "any_horizontal", positional (filled false))
  | Fold Both -> P.Call (pl "all_horizontal", positional (filled true))
  | First when not plan.drop_missing -> List.hd values
  | Last when not plan.drop_missing -> List.hd (List.rev values)
  | First -> first_present values
  | Last -> first_present (List.rev values)
  | Fold Multiply | Defined _ | Distinct | Count ->
    let items = P.Call (pl "concat_list", positional values) in
    let value = reduce plan (P.Call (pl "element", [])) in
    P.meth
      (P.Attribute
         (P.meth (P.Attribute (items, "list")) "eval" [ P.Positional value ], "list"))
      "first"
      []
;;

(* One condition a session verifies, as a frame-wide flag, and what a failure raises. *)
let vector_window (e : C.expr) (input : C.expr) values =
  let column = C.remake ~typ:(T.beside e.typ input.typ) input (Column "x") in
  let window = C.map (fun _ -> column) (C.retype (T.beside e.typ e.typ) e) in
  let frame =
    P.Call
      ( pl "DataFrame"
      , [ P.Positional (P.Dict [ P.Str "x", values ])
        ; P.Keyword ("schema", P.Dict [ P.Str "x", dtype input.typ ])
        ] )
  in
  let result = expression ~checked:false ~scalar:(fun _ -> assert false) window in
  P.Chain
    ( frame
    , [ P.link "select" [ P.Positional result ]
      ; P.link "to_series" []
      ; P.link "to_list" []
      ] )
;;

let conjunction = function
  | [] -> None
  | first :: rest -> Some (List.fold_left (fun a b -> P.Binary (P.Both, a, b)) first rest)
;;

let rec failure : Checks.condition -> P.expr = function
  | Int_range _ | Int_sum _ -> P.Name "rp_overflow"
  | Finite _ -> P.Name "rp_not_finite"
  | Date_range _ -> P.Name "rp_date_range_error"
  | Whole_range _ -> P.Name "rp_beyond_int"
  | Parsed { expected; _ } ->
    P.Lambda ([], P.call "rp_unparsed" [ P.Str (Prelude.expected expected) ])
  | Condition_present _ -> P.Name "rp_condition_missing"
  | Values_present _ -> P.Name "rp_value_missing"
  | In_domain o ->
    P.Lambda ([], P.call "rp_outside_domain" [ P.Str (Fact.violation_text o) ])
  | In_match { inside; _ } -> failure inside.condition
;;

let rec broken ?(fields = []) ~scalar (condition : Checks.condition) =
  let go = expression ~fields ~checked:true ~scalar in
  let on x name = P.meth x name [] in
  let beyond x = P.Binary (Greater, x, int_max) in
  let outside_int x =
    P.Unary (Invert, P.meth x "is_between" (positional [ int_min; int_max ]))
  in
  match condition with
  | Int_range { node = Binary (op, a, b); _ } ->
    outside_int (P.Binary (operator op, wide (go a), go b))
  | Int_range x -> outside_int (go x)
  | Int_sum x -> beyond (on (on (wide (go x)) "abs") "sum")
  | Finite x ->
    let x = go x in
    P.Binary (Either, on x "is_infinite", on x "is_nan")
  | Date_range x ->
    P.Unary
      ( Invert
      , P.meth
          (P.meth (P.Attribute (go x, "dt")) "year" [])
          "is_between"
          (positional [ P.Int "1"; P.Int "9999" ]) )
  | Whole_range x -> outside_int (go x)
  | Parsed { text; value; expected = _ } ->
    P.Binary (Both, on (go text) "is_not_null", on (go value) "is_null")
  | Condition_present x -> on (go x) "is_null"
  | Values_present x -> on (go x) "is_null"
  | In_domain o -> go (Fact.violation o)
  | In_match { call; inside } ->
    let x, every, r =
      match call.node with
      | Builtin (row, args) -> Option.get (Host.replacement row args)
      | _ -> invalid_arg "Polars.broken: a match belongs to a replacement"
    in
    let fails { fields; _ } =
      let go = expression ~fields ~checked:true ~scalar in
      let flag = broken ~fields ~scalar inside.condition in
      Option.get (conjunction (List.map go inside.rows @ [ flag ]))
    in
    let flag =
      match in_matches ~span:call.span ~every (go x) r fails with
      | Row flag -> flag
      | Segments flags -> on flags "any"
    in
    P.meth flag "fill_null" (positional [ P.Bool false ])
;;

let flag ~scalar (c : Checks.t) =
  let go = expression ~checked:true ~scalar in
  let broken = broken ~scalar c.condition in
  let any = function
    | None -> []
    | Some x -> [ P.meth x "any" [] ]
  in
  let flags =
    List.concat_map (fun rows -> any (conjunction (List.map go rows))) c.groups
    @ any (conjunction (List.map go c.rows @ [ broken ]))
  in
  Option.get (conjunction flags), failure c.condition
;;

(* The table a step combines with itself. *)
let rows = "rp_rows"

let after e links =
  match e with
  | P.Chain (base, earlier) -> P.Chain (base, earlier @ links)
  | e -> P.Chain (e, links)
;;

let combinations ~checked ~scalar (grid : C.grid) =
  let unique = P.link "unique" [ P.Keyword ("maintain_order", P.Bool true) ] in
  let read names =
    P.Chain
      ( P.Name rows
      , (P.link "select" [ P.Positional (P.names (grid.within @ names)) ]
         :: (if grid.present then [ P.link "drop_nulls" [] ] else []))
        @ [ unique ] )
  in
  let supplied name holds values =
    if C.reads_rows values
    then (
      let go = expression ~checked ~scalar in
      let result =
        match C.computed_domain values with
        | Some (Domain_range (first, last)) ->
          P.Call
            (pl "int_ranges", positional [ go first; P.Binary (Add, go last, P.Int "1") ])
        | Some (Domain_items items) ->
          P.Call (pl "concat_list", positional (List.map go items))
        | None -> invalid_arg "A computed domain is a range or list"
      in
      let result =
        if grid.within = []
        then choose (P.Binary (Greater, length, P.Int "0")) result P.Null
        else result
      in
      let expressions = [ P.Positional (alias name result) ] in
      let aggregate =
        if grid.within = []
        then [ P.link "select" expressions ]
        else
          [ P.link
              "group_by"
              [ P.Positional (P.names grid.within)
              ; P.Keyword ("maintain_order", P.Bool true)
              ]
          ; P.link "agg" expressions
          ]
      in
      P.Chain
        ( P.Name rows
        , aggregate
          @ [ P.link
                "explode"
                [ P.Positional (P.Str name); P.Keyword ("empty_as_null", P.Bool false) ]
            ; P.link "drop_nulls" [ P.Positional (P.Str name) ]
            ; P.link "with_columns" [ P.Positional (cast_to (col name) (dtype holds)) ]
            ; unique
            ] ))
    else
      P.Chain
        ( P.Call
            ( pl "LazyFrame"
            , [ P.Positional (P.Dict [ P.Str name, scalar values ])
              ; P.Keyword ("schema", P.Dict [ P.Str name, dtype holds ])
              ] )
        , [ unique ] )
  in
  let join (domain : C.domain) =
    match domain with
    | Observed names when grid.within <> [] ->
      P.link
        "join"
        [ P.Positional (read names)
        ; P.Keyword ("on", P.names grid.within)
        ; P.Keyword ("nulls_equal", P.Bool true)
        ]
    | Observed names ->
      P.link "join" [ P.Positional (read names); P.Keyword ("how", P.Str "cross") ]
    | Supplied { name; holds; values } when grid.within <> [] && C.reads_rows values ->
      P.link
        "join"
        [ P.Positional (supplied name holds values)
        ; P.Keyword ("on", P.names grid.within)
        ; P.Keyword ("nulls_equal", P.Bool true)
        ]
    | Supplied { name; holds; values } ->
      P.link
        "join"
        [ P.Positional (supplied name holds values); P.Keyword ("how", P.Str "cross") ]
  in
  match grid.domains with
  | Observed names :: rest -> after (read names) (List.map join rest)
  | Supplied { name; holds; values } :: rest when grid.within = [] ->
    after (supplied name holds values) (List.map join rest)
  | domains -> after (read []) (List.map join domains)
;;

let drawn = ".drawn"

let step ~checked ~scalar span : C.step -> P.link list =
  let go = expression ~checked ~scalar in
  let at name args = P.link ~span name args in
  function
  | Filter x -> [ at "filter" [ P.Positional (go x) ] ]
  | Mutate { name; value; _ } when C.is_column name value -> []
  | Mutate { name; value; by } ->
    let v = go value in
    let v = if by = [] then v else P.meth v "over" [ P.Positional (P.names by) ] in
    [ at "with_columns" [ P.Positional (alias name v) ] ]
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
    if by = []
    then [ at "select" [ P.Positional aggregates ] ]
    else
      [ at
          "group_by"
          [ P.Positional (P.names by); P.Keyword ("maintain_order", P.Bool true) ]
      ; P.link "agg" [ P.Positional aggregates ]
      ]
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
  | Sample { n; seed; by } ->
    let draw = P.Call (pl "int_range", [ P.Positional length ]) in
    let chosen =
      match by with
      | [] -> P.Binary (Less, col drawn, scalar n)
      | _ ->
        let place = P.meth (col drawn) "rank" [ P.Positional (P.Str "ordinal") ] in
        P.Binary (Less_equal, P.meth place "over" [ P.Positional (P.names by) ], scalar n)
    in
    [ at "sort" [ P.Positional (P.Call (pl "all", [])) ]
    ; at
        "with_columns"
        [ P.Positional
            (alias drawn (P.meth draw "shuffle" [ P.Keyword ("seed", scalar seed) ]))
        ]
    ; at "filter" [ P.Positional chosen ]
    ; at "drop" [ P.Positional (P.Str drawn) ]
    ]
  | Take n -> [ at "head" [ P.Positional (P.Int (string_of_int n)) ] ]
  | Distinct _ -> [ at "unique" [ P.Keyword ("maintain_order", P.Bool true) ] ]
  | Validate _ -> []
  | Assert_key _ | Assert_present _ | Assert_total _ | Assert_cutoff _ ->
    invalid_arg "the session checks an assertion and never pipes it"
  | Pivot_longer { ids; columns; names_to; values_to; _ } ->
    [ at
        "unpivot"
        [ P.Positional (P.names columns)
        ; P.Keyword ("index", P.names ids)
        ; P.Keyword ("variable_name", P.Str names_to)
        ; P.Keyword ("value_name", P.Str values_to)
        ]
    ]
  | Expand grid ->
    [ at "pipe" [ P.Positional (P.Lambda ([ rows ], combinations ~checked ~scalar grid)) ]
    ]
  | Complete { grid; fill; everywhere } ->
    let columns = P.names (C.grid_columns grid) in
    let absent =
      after
        (combinations ~checked ~scalar grid)
        [ P.link
            "join"
            [ P.Positional (P.Name rows)
            ; P.Keyword ("on", columns)
            ; P.Keyword ("how", P.Str "anti")
            ; P.Keyword ("nulls_equal", P.Bool true)
            ]
        ]
    in
    let fill = List.filter (fun (_, (x : C.expr)) -> x.node <> Absent) fill in
    let filled cells =
      if cells = [] then [] else [ P.link "with_columns" [ P.Positional (P.List cells) ] ]
    in
    let fresh = if everywhere then [] else List.map (fun (n, x) -> alias n (go x)) fill
    and stale =
      if everywhere
      then
        List.map
          (fun (n, x) ->
             P.meth
               (P.Call (pl "col", [ P.Positional (P.Str n) ]))
               "fill_null"
               [ P.Positional (go x) ])
          fill
      else []
    in
    let whole =
      P.Call
        ( pl "concat"
        , [ P.Positional (P.List [ P.Name rows; after absent (filled fresh) ])
          ; P.Keyword ("how", P.Str "diagonal_relaxed")
          ] )
    in
    at "pipe" [ P.Positional (P.Lambda ([ rows ], whole)) ] :: filled stale
  | Pivot_wider { ids; names_from; values_from; levels; fill; discovered = _ } ->
    (* Polars gives an empty table one row when a pivot has no index. *)
    let whole = ".row" in
    let pivoted =
      at
        "pivot"
        [ P.Positional (P.Str names_from)
        ; P.Keyword ("on_columns", P.names levels)
        ; P.Keyword ("index", P.names (if ids = [] then [ whole ] else ids))
        ; P.Keyword ("values", P.Str values_from)
        ]
    in
    let column name = P.Call (pl "col", [ P.Positional name ]) in
    let around links =
      if ids <> []
      then links
      else
        (at
           "with_columns"
           [ P.Positional (alias whole (P.Call (pl "lit", [ P.Positional (P.Int "0") ])))
           ]
         :: links)
        @ [ at "drop" [ P.Positional (P.Str whole) ] ]
    in
    around
      (match fill with
       | None -> [ pivoted ]
       | Some { cell; beside_missing = false } ->
         [ pivoted
         ; at
             "with_columns"
             [ P.Positional
                 (P.meth (column (P.names levels)) "fill_null" [ P.Positional (go cell) ])
             ]
         ]
       | Some { cell; beside_missing = true } ->
         (* A cell holding None is a present struct, so only absent cells are null. *)
         let opened level =
           let c = column (P.Str level) in
           P.meth
             (P.meth
                (P.Call (pl "when", [ P.Positional (P.meth c "is_null" []) ]))
                "then"
                [ P.Positional (go cell) ])
             "otherwise"
             [ P.Positional
                 (P.meth
                    (P.Attribute (c, "struct"))
                    "field"
                    [ P.Positional (P.Str values_from) ])
             ]
           |> fun e -> P.Positional (alias level e)
         in
         [ at
             "with_columns"
             [ P.Positional
                 (alias
                    values_from
                    (P.Call (pl "struct", [ P.Positional (P.Str values_from) ])))
             ]
         ; pivoted
         ; at "with_columns" (List.map opened levels)
         ])
;;

let file (f : Ground.t C.file) ~path =
  let scan =
    match f.format with
    | Parquet ->
      P.Chain
        ( P.Call (pl "scan_parquet", [ P.Positional path ])
        , [ P.link "select" [ P.Positional (P.names (List.map fst f.columns)) ]
          ; P.link
              "cast"
              [ P.Positional
                  (P.Dict (List.map (fun (n, t) -> P.Str n, dtype t) f.columns))
              ]
          ] )
    | format ->
      P.Call
        ( pl "scan_csv"
        , [ P.Positional path ]
          @ (if format = Input.Tsv then [ P.Keyword ("separator", P.Str "\t") ] else [])
          @ [ P.Keyword
                ( "schema_overrides"
                , P.Dict (List.map (fun (n, t) -> P.Str n, dtype t) f.columns) )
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

let staged ~checked ~scalar (s : C.stage) =
  let apply () =
    frame_function (fun frame -> chain frame (step ~checked ~scalar s.at s.step))
  in
  let stops e = not (columnar e) in
  let verified ~by = function
    | [] -> P.call "rp_unchecked" [ apply () ]
    | conditions ->
      let flags =
        List.map
          (fun c ->
             let condition, failure = flag ~scalar c in
             P.Tuple [ condition; failure ])
          conditions
      in
      P.call "rp_checked" [ apply (); P.names by; P.List flags ]
  in
  let computed ?(by = []) ?(each_row = true) expressions =
    verified ~by (List.concat_map (Checks.conditions ~each_row ~stops) expressions)
  in
  match s.step with
  | Filter x -> computed [ x ]
  | Mutate { value; by; _ } -> computed ~by [ value ]
  | Summarize { measures; by } -> computed ~by ~each_row:false (List.map snd measures)
  | Arrange keys -> computed (List.map fst keys)
  | Validate checks ->
    let check (check, x) =
      P.Tuple [ P.Str (Validation.to_json check); expression ~checked ~scalar x ]
    in
    P.call
      "rp_validate"
      [ computed (List.map snd checks); P.List (List.map check checks) ]
  | Assert_key columns -> P.call "rp_assert_key" [ P.names columns ]
  | Assert_present columns -> P.call "rp_assert_present" [ P.names columns ]
  | Assert_total columns -> P.call "rp_assert_total" [ P.names columns ]
  | Assert_cutoff { place; count; columns } ->
    P.call
      "rp_assert_cutoff"
      [ P.Str place; P.Int (string_of_int count); P.names columns ]
  | Pivot_wider { ids; names_from; levels; _ } ->
    P.call "rp_pivot_keys" [ apply (); P.names ids; P.Str names_from; P.names levels ]
  | Select _ | Rename _ | Take _ | Sample _ | Distinct _ | Pivot_longer _ -> computed []
  | Expand grid | Complete { grid; _ } ->
    verified ~by:grid.within (Checks.domain_conditions ~stops grid)
;;

let rec render ~checked ~scalar ~name ~path (t : C.table) =
  let base =
    match t.source with
    | Read f | Load { file = f; _ } -> file f ~path:(path f.location)
    | Bound id -> P.Name (name id)
    | Join { left; right; on; kind; covered; relationship } ->
      let joined l r =
        let fields =
          C.names left
          @
          match kind with
          | Semi | Anti -> []
          | _ -> List.filter (fun n -> not (List.mem n on)) (C.names right)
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
                 ; P.Keyword
                     ( "on"
                     , match on with
                       | [ key ] -> P.Str key
                       | keys -> P.names keys )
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
          ; P.names on
          ; (if covered then P.Str (C.join_name kind) else P.Null)
          ; Option.fold
              ~none:P.Null
              ~some:(fun r -> P.Str (C.relationship_name r))
              relationship
          ; P.Lambda
              ([ "rp_left"; "rp_right" ], joined (P.Name "rp_left") (P.Name "rp_right"))
          ]
      else joined l r
    | Rows columns ->
      let cells (c : C.literal_column) =
        P.Str c.column, P.List (List.map scalar c.cells)
      in
      let kind (c : C.literal_column) = P.Str c.column, dtype c.holds in
      P.Call
        ( pl "LazyFrame"
        , [ P.Positional (P.Dict (List.map cells columns))
          ; P.Keyword ("schema", P.Dict (List.map kind columns))
          ] )
    | Bind_rows tables ->
      let bound frames =
        P.Call
          ( pl "concat"
          , [ P.Positional (P.List frames); P.Keyword ("how", P.Str "diagonal_relaxed") ]
          )
      in
      let frames = List.map (render ~checked ~scalar ~name ~path) tables in
      if checked then P.call "rp_bound" [ P.List frames ] else bound frames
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
