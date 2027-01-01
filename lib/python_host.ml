module C = Program
module T = Ground
module P = Python_syntax

let reserved =
  [ "and"
  ; "as"
  ; "assert"
  ; "break"
  ; "class"
  ; "continue"
  ; "def"
  ; "del"
  ; "elif"
  ; "else"
  ; "except"
  ; "False"
  ; "finally"
  ; "for"
  ; "from"
  ; "global"
  ; "if"
  ; "import"
  ; "in"
  ; "is"
  ; "lambda"
  ; "None"
  ; "nonlocal"
  ; "not"
  ; "or"
  ; "pass"
  ; "raise"
  ; "return"
  ; "True"
  ; "try"
  ; "while"
  ; "with"
  ; "yield"
  ; "pl"
  ; "calendar"
  ; "datetime"
  ; "functools"
  ; "io"
  ; "itertools"
  ; "json"
  ; "math"
  ; "os"
  ; "pathlib"
  ; "re"
  ; "statistics"
  ; "sys"
  ]
  @ String.split_on_char
      ' '
      "ArithmeticError AssertionError AttributeError BaseException BaseExceptionGroup \
       BlockingIOError BrokenPipeError BufferError BytesWarning ChildProcessError \
       ConnectionAbortedError ConnectionError ConnectionRefusedError \
       ConnectionResetError DeprecationWarning EOFError Ellipsis EncodingWarning \
       EnvironmentError Exception ExceptionGroup FileExistsError FileNotFoundError \
       FloatingPointError FutureWarning GeneratorExit IOError ImportError ImportWarning \
       IndentationError IndexError InterruptedError IsADirectoryError KeyError \
       KeyboardInterrupt LookupError MemoryError ModuleNotFoundError NameError \
       NotADirectoryError NotImplemented NotImplementedError OSError OverflowError \
       PendingDeprecationWarning PermissionError ProcessLookupError \
       PythonFinalizationError RecursionError ReferenceError ResourceWarning \
       RuntimeError RuntimeWarning StopAsyncIteration StopIteration SyntaxError \
       SyntaxWarning SystemError SystemExit TabError TimeoutError TypeError \
       UnboundLocalError UnicodeDecodeError UnicodeEncodeError UnicodeError \
       UnicodeTranslateError UnicodeWarning UserWarning ValueError Warning WindowsError \
       ZeroDivisionError abs aiter all anext any ascii bin bool breakpoint bytearray \
       bytes callable chr classmethod compile complex copyright credits delattr dict dir \
       divmod enumerate eval exec exit filter float format frozenset getattr globals \
       hasattr hash help hex id input int isinstance issubclass iter len license list \
       locals map max memoryview min next object oct open ord pow print property quit \
       range repr reversed round set setattr slice sorted staticmethod str sum super \
       tuple type vars zip"
;;

let names ?digits root = Host.names ?digits root reserved

let under_root location =
  let rec join base = function
    | ".." :: rest -> join (P.Attribute (base, "parent")) rest
    | [] | [ "" ] -> base
    | parts -> P.Binary (Divide, base, P.Str (String.concat "/" parts))
  in
  join (P.Name "rp_root") (String.split_on_char '/' location)
;;

let file_path names location =
  match Host.file names location with
  | Fixed s -> P.Str s
  | Under_root s -> under_root s
;;

let absolute names location =
  match Host.file names location with
  | Fixed s -> P.Str s
  | Under_root s -> P.meth (under_root s) "as_posix" []
;;

let level_names levels = List.map (fun level -> P.Str level) levels

let position levels v =
  let looked_up = P.meth (P.List (level_names levels)) "index" [ P.Positional v ] in
  match P.unlocated v with
  | P.Str tag ->
    List.find_index (String.equal tag) levels
    |> Option.fold ~none:looked_up ~some:(fun i -> P.Int (string_of_int i))
  | _ -> looked_up
;;

let positions levels values =
  let numbered = List.mapi (fun i level -> P.Str level, P.Int (string_of_int i)) levels in
  P.call "list" [ P.call "map" [ P.Attribute (P.Dict numbered, "get"); values ] ]
;;

let level_at levels position =
  let named = List.mapi (fun i level -> P.Int (string_of_int i), P.Str level) levels in
  P.meth (P.Dict named) "get" [ P.Positional position ]
;;

let math name a = P.Call (P.Attribute (P.Name "math", name), [ P.Positional a ])
let as_float e = P.call "float" [ e ]
let is_none e = P.Binary (Is, e, P.Null)

let concatenated pieces =
  let rec joined = function
    | P.Str a :: P.Str b :: rest -> joined (P.Str (a ^ b) :: rest)
    | piece :: rest -> piece :: joined rest
    | [] -> []
  in
  match joined pieces with
  | [] -> P.Str ""
  | first :: rest ->
    List.fold_left (fun text piece -> P.Binary (Add, text, piece)) first rest
;;

let separated first last pieces =
  let rec commas = function
    | piece :: (_ :: _ as rest) -> piece @ (P.Str ", " :: commas rest)
    | [ piece ] -> piece
    | [] -> []
  in
  (P.Str first :: commas pieces) @ [ P.Str last ]
;;

let rec pieces digits (shape : Host.display) v =
  let around first text last = [ P.Str first; text; P.Str last ] in
  match shape with
  | Integer -> [ P.call "str" [ v ] ]
  | Floating -> [ P.call "rp_float" [ v; digits ] ]
  | Quoted -> [ P.call "rp_quote" [ v ] ]
  | Boolean -> [ P.If (v, P.Str "TRUE", P.Str "FALSE") ]
  | Date -> around "d\"" (P.meth v "isoformat" []) "\""
  | Time -> around "t\"" (P.meth v "isoformat" []) "\""
  | Regex -> around "r\"" v "\""
  | Duration -> around "days(" (P.call "str" [ P.Attribute (v, "days") ]) ")"
  | Period -> around "months(" (P.call "str" [ v ]) ")"
  | Enumerated -> [ v ]
  | Wrapped (name, value) -> (P.Str (name ^ "(") :: pieces digits value v) @ [ P.Str ")" ]
  | Function -> [ P.Str "<function>" ]
  | Dynamic | Option Dynamic -> [ P.call "rp_dynamic" [ v; digits ] ]
  | Option inner ->
    [ P.If (is_none v, P.Str "None", concatenated (pieces digits inner v)) ]
  | List element ->
    around
      "["
      (P.meth
         (P.Str ", ")
         "join"
         [ P.Positional
             (P.call
                "map"
                [ P.Lambda ([ "item" ], written digits element (P.Name "item")); v ])
         ])
      "]"
  | Tuple elements ->
    separated
      "("
      ")"
      (List.mapi
         (fun i element ->
            pieces digits element (P.Subscript (v, P.Int (string_of_int i))))
         elements)
  | Record fields ->
    separated
      "{"
      "}"
      (List.map
         (fun (name, field) ->
            P.Str (name ^ " = ") :: pieces digits field (P.Subscript (v, P.Str name)))
         fields)

and written digits shape v =
  match shape, P.unlocated v with
  | (Host.Option _ | Tuple _ | Record _), P.Name _ -> concatenated (pieces digits shape v)
  | (Option _ | Tuple _ | Record _), _ ->
    P.Call
      ( P.Lambda ([ "value" ], concatenated (pieces digits shape (P.Name "value")))
      , [ P.Positional v ] )
  | _ -> concatenated (pieces digits shape v)
;;

let pl name = P.Attribute (P.Name "pl", name)

let literal e =
  match P.unlocated e with
  | P.Int s -> int_of_string_opt s
  | P.Unary (Negate, e) ->
    (match P.unlocated e with
     | P.Int s -> Option.map Int.neg (int_of_string_opt s)
     | _ -> None)
  | _ -> None
;;

let rec whole_months e =
  match P.unlocated e with
  | P.Binary (Multiply, years, months) ->
    (match whole_months years, whole_months months with
     | Some years, Some months -> Some (years * months)
     | _ -> None)
  | P.Unary (Negate, e) -> Option.map Int.neg (whole_months e)
  | _ -> literal e
;;

let scalar_date ~checked e =
  if checked
  then P.call "rp_scalar_date" [ e ]
  else P.meth (P.Call (pl "select", [ P.Positional e ])) "item" []
;;

let add_days ~checked date days =
  let sum a b = P.Binary (P.Add, a, b) in
  if checked
  then
    P.call
      "rp_dated"
      [ P.Lambda ([ "rp_date"; "rp_days" ], sum (P.Name "rp_date") (P.Name "rp_days"))
      ; date
      ; days
      ]
  else sum date days
;;

let add_months ~checked date months =
  if checked
  then P.call "rp_dated" [ P.Name "rp_add_months"; date; months ]
  else (
    let text =
      match whole_months months with
      | Some n -> P.Str (string_of_int n ^ "mo")
      | None -> P.Binary (P.Add, P.call "str" [ months ], P.Str "mo")
    in
    let date = P.Call (pl "lit", [ P.Positional date ]) in
    scalar_date
      ~checked
      (P.meth (P.Attribute (date, "dt")) "offset_by" [ P.Positional text ]))
;;

let rec hashable (t : T.t) =
  T.vector_element t = None
  &&
  match t.base with
  | Record _ | Variant _ | Table _ -> false
  | Nested inner -> hashable inner
  | Tuple parts -> List.for_all hashable parts
  | Newtype { holds; _ } -> hashable (T.single holds)
  | _ -> true
;;

let distinct ~element values =
  if hashable element
  then P.Call (P.Attribute (P.Name "dict", "fromkeys"), [ P.Positional values ])
  else (
    let kept = P.Name "kept"
    and value = P.Name "value" in
    let step =
      P.If (P.Binary (In, value, kept), kept, P.Binary (Add, kept, P.List [ value ]))
    in
    P.Call
      ( P.Attribute (P.Name "functools", "reduce")
      , [ P.Positional (P.Lambda ([ "kept"; "value" ], step))
        ; P.Positional values
        ; P.Positional (P.List [])
        ] ))
;;

let vector_reduction (plan : Dialect.reduction) input =
  let typ = plan.input.typ in
  let element = Option.value (T.vector_element typ) ~default:typ in
  let optional = T.is_optional element in
  let reduce xs =
    let values = P.Name "rp_values" in
    let kept =
      if plan.drop_missing && optional
      then
        P.call
          "list"
          [ P.call
              "filter"
              [ P.Lambda ([ "v" ], P.Binary (Is_not, P.Name "v", P.Null)); xs ]
          ]
      else xs
    in
    let bound = P.Walrus ("rp_values", kept) in
    let with_values fewest result =
      let enough =
        if fewest = 1
        then bound
        else P.Binary (Greater, P.call "len" [ bound ], P.Int (string_of_int (fewest - 1)))
      in
      P.If (enough, result, P.Null)
    in
    let nonempty = with_values 1 in
    let statistics f =
      as_float (P.Call (P.Attribute (P.Name "statistics", f), [ P.Positional values ]))
    in
    let extreme f =
      let order =
        T.levels typ
        |> Option.map (fun levels ->
          P.Keyword ("key", P.Attribute (P.List (level_names levels), "index")))
        |> Option.to_list
      in
      P.Call (P.Name f, (P.Positional kept :: order) @ [ P.Keyword ("default", P.Null) ])
    in
    match plan.reduction with
    | Fold Add -> nonempty (P.call "sum" [ values ])
    | Defined { exact; python = { statistic; fewest_values }; _ } ->
      let value = statistics statistic in
      with_values
        fewest_values
        (match exact with
         | Within_range ->
           P.call
             "min"
             [ P.call "max" [ value; P.call "min" [ values ] ]; P.call "max" [ values ] ]
         | From_least | As_given -> value)
    | Fold Multiply ->
      nonempty
        (as_float (P.Call (P.Attribute (P.Name "math", "prod"), [ P.Positional values ])))
    | Fold Least -> extreme "min"
    | Fold Greatest -> extreme "max"
    | Fold ((Either | Both) as f) when plan.drop_missing || not optional ->
      P.call (Prelude.reduction_name (Fold f)) [ kept ]
    | Fold ((Either | Both) as f) ->
      let decisive = P.Bool (f = Either) in
      P.If
        ( P.Binary (In, decisive, bound)
        , decisive
        , P.If (P.Binary (In, P.Null, values), P.Null, P.Bool (f = Both)) )
    | Distinct -> P.call "len" [ distinct ~element kept ]
    | First -> nonempty (P.Subscript (values, P.Int "0"))
    | Last -> nonempty (P.Subscript (values, P.Int "-1"))
    | Count -> P.call "len" [ kept ]
  in
  if plan.missing_if_any
  then
    P.If
      ( P.Binary (In, P.Null, P.Walrus ("rp_input", input))
      , P.Null
      , reduce (P.Name "rp_input") )
  else reduce input
;;

let days n =
  P.Call (P.Attribute (P.Name "datetime", "timedelta"), [ P.Keyword ("days", n) ])
;;

let sign e =
  let of_text s =
    match float_of_string_opt s with
    | Some f when f > 0. -> 1
    | Some f when f < 0. -> -1
    | _ -> 0
  in
  match P.unlocated e with
  | P.Int s | P.Float s -> of_text s
  | P.Unary (Negate, e) ->
    (match P.unlocated e with
     | P.Int s | P.Float s -> -of_text s
     | _ -> 0)
  | _ -> 0
;;

let offset e k =
  match literal e with
  | Some n -> P.Int (string_of_int (n + k))
  | None when k > 0 -> P.Binary (Add, e, P.Int (string_of_int k))
  | None when k < 0 -> P.Binary (Subtract, e, P.Int (string_of_int (-k)))
  | None -> e
;;

let range first last step =
  P.call "list" [ P.call "range" ([ first; last ] @ Option.to_list step) ]
;;

let primitive (kind : Primitive_text.kind) text =
  let s = P.Name "s" in
  let reads pattern =
    P.Call
      ( P.Attribute (P.Name "re", "fullmatch")
      , [ P.Positional (P.Str pattern); P.Positional s ] )
  in
  let read name pattern bounded =
    let value = P.call name [ s ] in
    P.Call
      ( P.Lambda
          ([ "s" ], P.If (P.Binary (And, reads pattern, bounded value), value, P.Null))
      , [ P.Positional text ] )
  in
  match kind with
  | Int ->
    read "int" Primitive_text.integer_pattern (fun v ->
      P.Binary (Less_equal, P.call "abs" [ v ], P.Int (Integer.to_string Integer.max)))
  | Float -> read "float" Primitive_text.decimal_pattern (fun v -> math "isfinite" v)
  | Bool ->
    P.meth
      (P.Dict [ P.Str "TRUE", P.Bool true; P.Str "FALSE", P.Bool false ])
      "get"
      [ P.Positional text ]
;;

let builtin ?(integers = false) ~checked (row : Prelude.row) args =
  match row, args with
  | Floor, [ a ] -> as_float (math "floor" a)
  | Round_digits, [ a; d ] -> as_float (P.call "round" [ a; d ])
  | Pmin, [ a; b ] -> P.call "min" [ a; b ]
  | Pmax, [ a; b ] -> P.call "max" [ a; b ]
  | Present, [ a ] -> P.Binary (Is_not, a, P.Null)
  | Absent, [ a ] -> is_none a
  | Detect, [ a; b ] ->
    P.Binary
      ( Is_not
      , P.Call (P.Attribute (P.Name "re", "search"), [ P.Positional b; P.Positional a ])
      , P.Null )
  | Sorted, [ a ] ->
    P.Call
      ( P.Name "sorted"
      , [ P.Positional a
        ; P.Keyword
            ( "key"
            , P.Lambda ([ "v" ], P.Tuple [ P.Binary (Is, P.Name "v", P.Null); P.Name "v" ])
            )
        ] )
  | Map_each, [ a; f ] -> P.call "list" [ P.call "map" [ f; a ] ]
  | Retain, [ a; f ] -> P.call "list" [ P.call "filter" [ f; a ] ]
  | Accumulate, [ a; init; f ] ->
    P.Call
      ( P.Attribute (P.Name "functools", "reduce")
      , [ P.Positional f; P.Positional a; P.Positional init ] )
  | Sequence, [ a; b; s ] ->
    (match integers, literal s with
     | true, Some step when step > 0 -> range a (offset b 1) (Some s)
     | true, Some step when step < 0 -> range a (offset b (-1)) (Some s)
     | _, _ when sign s <> 0 || not checked ->
       let continues =
         P.Lambda
           ( [ "rp_value" ]
           , match sign s with
             | 0 ->
               P.If
                 ( P.Binary (Greater, s, P.Int "0")
                 , P.Binary (Less_equal, P.Name "rp_value", b)
                 , P.Binary (Greater_equal, P.Name "rp_value", b) )
             | k ->
               P.Binary
                 ((if k > 0 then Less_equal else Greater_equal), P.Name "rp_value", b) )
       in
       P.call
         "list"
         [ P.Call
             ( P.Attribute (P.Name "itertools", "takewhile")
             , [ P.Positional continues
               ; P.Positional
                   (P.call
                      "map"
                      [ P.Lambda
                          ( [ "rp_index" ]
                          , P.Binary (Add, a, P.Binary (Multiply, P.Name "rp_index", s))
                          )
                      ; P.Call (P.Attribute (P.Name "itertools", "count"), [])
                      ])
               ] )
         ]
     | _ -> P.call "rp_seq" [ a; b; s ])
  | Floor_year, [ a ] ->
    P.meth a "replace" [ P.Keyword ("month", P.Int "1"); P.Keyword ("day", P.Int "1") ]
  | Floor_month, [ a ] -> P.meth a "replace" [ P.Keyword ("day", P.Int "1") ]
  | Floor_week, [ a ] -> P.Binary (Subtract, a, days (P.meth a "weekday" []))
  | Days, [ n ] -> days n
  | Months, [ n ] -> n
  | Parse (Primitive_text kind, Fails), [ s ] when not checked ->
    (match kind with
     | Int -> P.call "int" [ s ]
     | Float -> P.call "float" [ s ]
     | Bool -> P.Binary (Equal, s, P.Str "TRUE"))
  | Parse (Primitive_text kind, invalid), [ s ] ->
    let parsed = primitive kind s in
    if invalid = Fails
    then P.call "rp_parsed" [ parsed; P.Str (Primitive_text.expected kind) ]
    else parsed
  | Parse (Date_text, Fails), [ s; f ] when not checked ->
    P.meth
      (P.meth
         (P.Attribute (P.Name "datetime", "datetime"))
         "strptime"
         [ P.Positional s; P.Positional f ])
      "date"
      []
  | Parse (Date_text, invalid), [ s; f ] ->
    let parsed =
      scalar_date
        ~checked
        (Polars.parse_date
           (P.Call (pl "lit", [ P.Positional s; P.Keyword ("dtype", pl "String") ]))
           f)
    in
    if invalid = Fails
    then P.call "rp_parsed" [ parsed; P.Str (Prelude.expected Date_text) ]
    else parsed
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
  | Approx -> invalid_arg "~= lowers to math.isclose"
  | And -> And
  | Or -> Or
;;

let in_domain names (e : C.expr) go =
  let broken : Fact.domain -> P.operator = function
    | Nonzero -> Equal
    | Nonnegative -> Less
    | Positive -> Less_equal
  in
  let domain_of = Host.unproven_domain names e in
  fun x ->
    match domain_of x with
    | None -> go x
    | Some (domain, violation) ->
      P.call
        "rp_domain"
        [ go x
        ; P.Lambda ([ "rp_x" ], P.Binary (broken domain, P.Name "rp_x", P.Int "0"))
        ; P.Str violation
        ]
;;

let format_date value picture =
  let template =
    List.map
      (function
        | Date_format.Field Year -> "{0.year:04d}"
        | Field Month -> "{0.month:02d}"
        | Field Day -> "{0.day:02d}"
        | Literal (("{" | "}") as brace) -> brace ^ brace
        | Literal text -> text)
      (Date_format.pieces picture)
    |> String.concat ""
  in
  P.meth (P.Str template) "format" [ P.Positional value ]
;;

let constant : C.constant -> P.expr = function
  | Int i | Number i -> P.Int (Integer.to_string i)
  | Float f -> P.Float (P.float f)
  | Text s | Path s -> P.Str s
  | Regex r -> P.Str (Regex.source r)
  | Picture p -> P.Str (Date_format.strftime p)
  | Bool b -> P.Bool b
  | Date d ->
    let y, m, day = Calendar.ymd d in
    P.Call
      ( P.Attribute (P.Name "datetime", "date")
      , List.map (fun n -> P.Positional (P.Int (string_of_int n))) [ y; m; day ] )
  | Time t ->
    P.Call
      ( P.Attribute (P.Name "datetime", "time")
      , List.map
          (fun n -> P.Positional (P.Int (string_of_int n)))
          Time_of_day.[ hour t; minute t; second t ] )
;;

let conjunction = function
  | [] -> None
  | t :: rest -> Some (List.fold_left (fun a b -> P.Binary (And, a, b)) t rest)
;;

let rec value names (e : C.expr) = P.Located (e.span, node names e)

and node names (e : C.expr) : P.expr =
  let go = value names in
  let name id = P.Name (Host.name names id) in
  let integer = T.scalar e.typ = Int in
  match e.node with
  | Constant c -> constant c
  | Absent -> P.Null
  | Variable { stamp = 0; name } ->
    let lambda params body =
      let ps = List.mapi (fun i _ -> "x" ^ string_of_int (i + 1)) params in
      P.Lambda (ps, body (List.map (fun p -> P.Name p) ps))
    in
    (match Prelude.find name, e.typ.base with
     | Some (Row row), Arrow (params, _) ->
       lambda params (builtin ~checked:(Host.checked names) row)
     | Some (Library f), Arrow (params, _) ->
       lambda params (fun args -> Polars.filled args (Function.native f).python)
     | _ -> P.Name name)
  | Variable id -> name id
  | Absolute_path location -> absolute names location
  | Builtin (Sorted, [ x ]) when T.levels x.typ <> None ->
    let order = level_names (Option.get (T.levels x.typ)) @ [ P.Null ] in
    P.Call
      ( P.Name "sorted"
      , [ P.Positional (go x); P.Keyword ("key", P.Attribute (P.List order, "index")) ] )
  | Builtin (Parse ((Stored_value mapping as expected), invalid), [ x ]) ->
    let levels = Host.stored e.span mapping in
    let named =
      P.Dict (List.map (fun (tag, value) -> constant value, P.Str tag) levels)
    in
    let found () = P.meth named "get" [ P.Positional (go x) ] in
    (match invalid with
     | Is_missing -> found ()
     | Fails when Host.checked names ->
       P.call "rp_parsed" [ found (); P.Str (Prelude.expected expected) ]
     | Fails when Host.stored_as_named levels -> go x
     | Fails -> P.Subscript (named, go x))
  | Builtin ((Replace _ as row), args) ->
    let x, every, r = Option.get (Host.replacement row args) in
    let replacement =
      match Replacement.pieces r with
      | Some pieces ->
        let written = function
          | Replacement.Fixed s -> String.concat {|\\|} (String.split_on_char '\\' s)
          | Group name when name = Regex.whole_match -> {|\g<0>|}
          | Group name -> Printf.sprintf {|\g<%s>|} name
        in
        P.Str (String.concat "" (List.map written pieces))
      | None ->
        let found = "rp_found" in
        let field ((id : C.id), name) =
          Host.name names id, P.Subscript (P.Name found, P.Str name)
        in
        let parameters, values = List.split (List.map field (Replacement.fields r)) in
        let body = go (Replacement.body r) in
        P.Lambda
          ( [ found ]
          , if parameters = []
            then body
            else P.Call (P.Lambda (parameters, body), Polars.positional values) )
    in
    P.Call
      ( P.Attribute (P.Name "re", "sub")
      , Polars.positional [ P.Str (Replacement.capture r Python); replacement; go x ]
        @ if every then [] else [ P.Keyword ("count", P.Int "1") ] )
  | Builtin (row, args) ->
    builtin
      ~checked:(Host.checked names)
      ~integers:(List.for_all (fun (a : C.expr) -> T.scalar a.typ = Int) args)
      row
      (List.map (in_domain names e go) (Host.patterns Python row args))
  | Invoke (f, _, [ x ])
    when Function.hashes_in_python f
         && not (Option.fold (T.vector_element x.typ) ~none:true ~some:hashable) ->
    distinct ~element:(Option.get (T.vector_element x.typ)) (go x)
  | Invoke (f, _, args) ->
    Polars.filled (List.map (in_domain names e go) args) (Function.native f).python
  | Unary (Not, x) -> P.Unary (Not, go x)
  | Unary (Negate, x) -> P.Unary (Negate, go x)
  | Binary (Approx, a, b) ->
    P.Call
      ( P.Attribute (P.Name "math", "isclose")
      , [ P.Positional (go a)
        ; P.Positional (go b)
        ; P.Keyword ("rel_tol", P.Float "1.4901161193847656e-08")
        ; P.Keyword ("abs_tol", P.Float "0.0")
        ] )
  | Binary (((And | Or) as op), a, b) when T.is_optional a.typ || T.is_optional b.typ ->
    P.Call
      ( P.Name (if op = And then "min" else "max")
      , [ P.Positional (go a)
        ; P.Positional (go b)
        ; P.Keyword
            ("key", P.Attribute (P.Tuple [ P.Bool false; P.Null; P.Bool true ], "index"))
        ] )
  | Binary (((Add | Sub) as op), a, b)
    when List.mem (T.scalar a.typ) [ T.Date; T.Duration; T.Period ] ->
    let checked = Host.checked names in
    (match op, T.scalar a.typ, T.scalar b.typ with
     | Add, Date, Period -> add_months ~checked (go a) (go b)
     | Sub, Date, Period -> add_months ~checked (go a) (P.Unary (Negate, go b))
     | Add, Date, Duration -> add_days ~checked (go a) (go b)
     | Sub, Date, Duration when checked ->
       add_days ~checked (go a) (P.Unary (Negate, go b))
     | Sub, Date, Date -> P.Attribute (P.Binary (Subtract, go a, go b), "days")
     | _ -> P.Binary (operator op, go a, go b))
  | Binary (((Add | Sub | Mul) as op), a, b) ->
    let v = P.Binary (operator op, go a, go b) in
    if not (Host.checked names)
    then v
    else if integer
    then P.call "rp_int" [ v ]
    else P.call "rp_real" [ v ]
  | Binary (Power, a, b) when Host.unproven names e <> [] ->
    as_float
      (P.call "rp_power" [ go a; go b; P.Str (Fact.violation_text (Fact.Power (a, b))) ])
  | Binary (Power, a, b) -> as_float (P.Binary (Power, go a, go b))
  | Binary (((Less | Less_equal | Greater | Greater_equal) as op), a, b)
    when T.levels a.typ <> None ->
    let position = position (Option.get (T.levels a.typ)) in
    P.Binary (operator op, position (go a), position (go b))
  | Binary (op, a, b) -> P.Binary (operator op, go a, in_domain names e go b)
  | Convert { node = Invoke (f, Some _, args); _ }
    when integer && (not (Host.checked names)) && Function.whole_in_python f <> None ->
    Polars.filled (List.map go args) (Option.get (Function.whole_in_python f))
  | Convert { node = Builtin (Floor, [ x ]); _ } when integer && not (Host.checked names)
    -> math "floor" (go x)
  | Convert x when integer ->
    P.call
      (if Host.checked names && T.scalar x.typ = Float then "rp_whole" else "int")
      [ go x ]
  | Convert x when T.levels e.typ <> None -> go x
  | Convert x -> as_float (go x)
  | Nominal x -> go x
  | Lift (bound, body) ->
    Host.bind names bound;
    let tests =
      List.map (fun (id, x) -> is_none (P.Walrus (Host.name names id, go x))) bound
    in
    P.If
      ( List.fold_left (fun a b -> P.Binary (Or, a, b)) (List.hd tests) (List.tl tests)
      , P.Null
      , go body )
  | Each (bound, body) ->
    let f = P.Lambda (List.map (fun (id, _) -> Host.name names id) bound, go body) in
    let vectors = List.map (fun (_, x) -> go x) bound in
    if Host.checked names
    then P.call "rp_each" (f :: vectors)
    else P.call "list" [ P.call "map" (f :: vectors) ]
  | If (c, a, b) -> P.If (go c, go a, go b)
  | Coalesce (a, b) ->
    P.If (is_none (P.Walrus ("rp_fallback", go a)), go b, P.Name "rp_fallback")
  | Require x -> go x
  | Match (subject, arms) -> match_ names subject arms
  | Lambda (ids, body) ->
    (match C.called ids body with
     | Some helper when not (Host.needs_inline names body) ->
       go (C.remake e (Variable helper))
     | _ -> P.Lambda (List.map (Host.name names) ids, go body))
  | Apply (f, args) -> P.Call (go f, List.map (fun a -> P.Positional (go a)) args)
  | Call { inline = body; _ } when Host.needs_inline names body -> go body
  | Call { helper; args; _ } ->
    P.Call
      (go (C.remake e (Variable helper)), List.map (fun a -> P.Positional (go a)) args)
  | Construct (tag, []) when T.levels e.typ <> None -> P.Str tag
  | Construct (tag, args) ->
    let shapes =
      `List (List.map (fun (a : C.expr) -> Host.descriptor (Host.display a.typ)) args)
    in
    let values = P.Tuple (P.Str tag :: List.map go args) in
    if Host.prints_natively names
    then values
    else P.call "rp_variant" [ values; P.Str (Yojson.Basic.to_string shapes) ]
  | Let (id, v, body) ->
    Host.bind names [ id, v ];
    P.Call (P.Lambda ([ Host.name names id ], go body), [ P.Positional (go v) ])
  | Tuple xs -> P.Tuple (List.map go xs)
  | List xs -> P.List (List.map go xs)
  | Sequence (a, b) -> range (go a) (offset (go b) 1) None
  | Element (x, i) when Host.checked names ->
    P.call "rp_element" [ go x; Option.fold ~none:P.Null ~some:go i ]
  | Element (x, i) ->
    P.Subscript
      (go x, Option.fold ~none:(P.Int "-1") ~some:(fun i -> offset (go i) (-1)) i)
  | Slice (x, a, b) when Host.checked names ->
    P.call
      "rp_slice"
      [ go x; Option.fold ~none:P.Null ~some:go a; Option.fold ~none:P.Null ~some:go b ]
  | Slice (x, a, b) ->
    P.Slice
      ( go x
      , Option.bind a (fun a ->
          match literal (go a) with
          | Some 1 -> None
          | _ -> Some (offset (go a) (-1)))
      , Option.map go b )
  | Record fields -> P.Dict (List.map (fun (n, x) -> P.Str n, go x) fields)
  | Field (x, n) -> P.Subscript (go x, P.Str n)
  | Member (x, set) -> P.Binary (In, go x, go set)
  | Text pieces ->
    let part = function
      | C.Fixed s -> P.Str s
      | Shown (x, Some (Date_picture p)) -> format_date (go x) p
      | Shown (x, Some (Number_format spec)) -> P.call "format" [ go x; P.Str spec ]
      | Shown (x, None) ->
        (match T.scalar x.typ with
         | String | Path | Regex -> go x
         | Int -> P.call "str" [ go x ]
         | Float -> P.call "repr" [ go x ]
         | Bool -> P.If (go x, P.Str "TRUE", P.Str "FALSE")
         | Date | Time -> P.meth (go x) "isoformat" []
         | _ -> P.call "rp_dynamic" [ go x ])
    in
    (match List.map part (Host.inserted_text pieces) with
     | [] -> P.Str ""
     | first :: rest -> List.fold_left (fun a b -> P.Binary (Add, a, b)) first rest)
  | Embedded (Transform (Table t)) -> table names t
  | Embedded (Transform (Lookup t)) ->
    P.call "next" [ P.call "iter" [ P.meth (collected names t) "to_dicts" [] ]; P.Null ]
  | Embedded (Transform (Pull t)) ->
    P.meth (P.meth (collected names t) "to_series" []) "to_list" []
  | Foreign (m, f, _) ->
    Diagnostic.fail
      ~span:e.span
      Dialect_capability
      (m ^ "." ^ f ^ " needs the Polars table context")
  | Window (Shift { positions; input; default }, []) when C.shape e = Scalar ->
    let fill =
      P.Binary
        ( Multiply
        , P.List [ Option.fold ~none:P.Null ~some:go default ]
        , P.Int (string_of_int (abs positions)) )
    in
    if positions = 0
    then go input
    else if positions > 0
    then
      P.Slice
        (P.Binary (Add, fill, go input), None, Some (P.Int (string_of_int (-positions))))
    else
      P.Slice
        (P.Binary (Add, go input, fill), Some (P.Int (string_of_int (-positions))), None)
  | Window (((Ranking { input; decision; _ } | Running { input; decision; _ }) as w), [])
    when C.shape e = Scalar ->
    let input, values =
      match T.levels input.typ with
      | Some levels ->
        let base = T.Int in
        C.retype { input.typ with base } input, positions levels (go input)
      | None -> input, go input
    in
    let values =
      if Host.checked names
      then (
        match w with
        | Running _ ->
          P.call
            "rp_prefix_input"
            [ values
            ; P.Str (Host.policy_name names (C.decided decision))
            ; P.Bool (Host.integer input)
            ]
        | Ranking _ when C.decided decision = Fail ->
          P.call "rp_present_vector" [ values ]
        | _ -> values)
      else values
    in
    Polars.vector_window e input values
  | Reduce ((Fold (Least | Greatest) as r), C.Decided policy, x)
    when Host.checked names && C.shape x = Scalar && T.levels x.typ <> None ->
    let levels = Option.get (T.levels x.typ) in
    let base = T.Int in
    let ranked = C.retype { x.typ with base } x in
    level_at
      levels
      (P.call
         "rp_vreduce"
         [ P.Str (Host.reduction_kind names r ranked)
         ; P.Str (Host.policy_name names policy)
         ; positions levels (go x)
         ])
  | Reduce (r, decision, x) when C.shape x = Scalar && not (Host.checked names) ->
    vector_reduction (Dialect.reduction ~checked:false r decision x) (go x)
  | Reduce (r, C.Decided policy, x) when C.shape x = Scalar ->
    P.call
      "rp_vreduce"
      [ P.Str (Host.reduction_kind names r x)
      ; P.Str (Host.policy_name names policy)
      ; go x
      ]
  | Column _ | Reduce _ | Rowwise _ | Window _ | Count ->
    Diagnostic.fail ~span:e.span Column_required "A column expression needs a table verb"

and table names t =
  Polars.table
    ~checked:(Host.checked names)
    ~scalar:(value names)
    ~name:(Host.name names)
    ~path:(file_path names)
    t

and match_ names subject arms =
  let go = value names in
  let rec pattern path : C.pattern -> P.expr list * (C.id * P.expr) list = function
    | Wildcard -> [], []
    | Bind id -> [], [ id, path ]
    | Named (id, p) ->
      let tests, bound = pattern path p in
      tests, (id, path) :: bound
    | Missing -> [ is_none path ], []
    | Present p ->
      let tests, bound = pattern path p in
      P.Binary (Is_not, path, P.Null) :: tests, bound
    | Equals c -> [ P.Binary (Equal, path, constant c) ], []
    | Level tag -> [ P.Binary (Equal, path, P.Str tag) ], []
    | Between (low, high) ->
      ( Option.to_list
          (Option.map
             (fun (l, closed) ->
                P.Binary ((if closed then Less_equal else Less), constant l, path))
             low)
        @ Option.to_list
            (Option.map
               (fun (h, closed) ->
                  P.Binary ((if closed then Less_equal else Less), path, constant h))
               high)
      , [] )
    | Tag (tag, ps) ->
      let tests, bound = elements path 1 ps in
      ( P.call
          "isinstance"
          [ path; P.Name (if Host.prints_natively names then "tuple" else "rp_variant") ]
        :: P.Binary (Equal, P.Subscript (path, P.Int "0"), P.Str tag)
        :: tests
      , bound )
    | Unwrapped p -> pattern path p
    | Elements ps -> elements path 0 ps
    | Fields fields ->
      [], List.map (fun (n, id) -> id, P.Subscript (path, P.Str n)) fields
    | Either alternatives ->
      let each = List.map (pattern path) alternatives in
      let bound = snd (List.hd each) in
      (match List.map (fun (tests, _) -> conjunction tests) each with
       | tests when List.mem None tests -> [], bound
       | first :: rest ->
         ( [ List.fold_left
               (fun a b -> P.Binary (Or, a, Option.get b))
               (Option.get first)
               rest
           ]
         , bound )
       | [] -> [], bound)
  and elements path offset ps =
    let tests, bound =
      List.mapi
        (fun i p -> pattern (P.Subscript (path, P.Int (string_of_int (i + offset)))) p)
        ps
      |> List.split
    in
    List.concat tests, List.concat bound
  in
  let branch (arm : C.arm) rest =
    let tests, bound = pattern (P.Name "rp_subject") arm.pattern in
    let bind body =
      match bound with
      | [] -> body
      | _ ->
        P.Call
          ( P.Lambda (List.map (fun (id, _) -> Host.name names id) bound, body)
          , List.map (fun (_, path) -> P.Positional path) bound )
    in
    let tests = tests @ Option.to_list (Option.map (fun g -> bind (go g)) arm.guard) in
    let body = bind (go arm.body) in
    match conjunction tests with
    | None -> body
    | Some test -> P.If (test, body, rest)
  in
  P.Call
    ( P.Lambda ([ "rp_subject" ], List.fold_right branch arms P.Null)
    , [ P.Positional (go subject) ] )

and collected names (t : C.table) =
  match table names t with
  | frame when Host.checked names -> P.call "rp_collect" [ frame ]
  | P.Chain (base, links) -> P.Chain (base, links @ [ P.link "collect" [] ])
  | e -> P.Chain (e, [ P.link "collect" [] ])
;;

let statement names : C.item -> P.statement option = function
  | Define (id, e) -> Some (P.Assign (Host.name names id, value names e))
  | Variant _ -> None
  | Show { node = Embedded (Transform (Table t)); _ } ->
    Some (P.Expression (P.call "print" [ collected names t ]))
  | Show e when Host.prints_natively names ->
    Some (P.Expression (P.call "print" [ value names e ]))
  | Show e ->
    let v = value names e in
    Some
      (P.Expression
         (P.call
            "print"
            [ (match
                 Host.printed_constant ~digits:(Host.digits names) e, Host.display e.typ
               with
               | Some text, _ -> P.Str text
               | None, shape ->
                 written (P.Int (string_of_int (Host.digits names))) shape v)
            ]))
  | Write ({ node = Embedded (Transform (Table t)); _ }, path) ->
    Some
      (P.Expression
         (let write = P.link "write_parquet" [ P.Positional (file_path names path) ] in
          match collected names t with
          | P.Chain (base, links) -> P.Chain (base, links @ [ write ])
          | e -> P.Chain (e, [ write ])))
  | Write _ -> None
;;

let statements names items = List.filter_map (statement names) items

let root_search test fallback =
  Printf.sprintf
    "rp_root = next(\n\
    \    (\n\
    \        directory\n\
    \        for directory in [pathlib.Path.cwd(), *pathlib.Path.cwd().parents]\n\
    \        if %s\n\
    \    ),\n\
    \    %s,\n\
     )\n"
    test
    fallback
;;

let project_root =
  P.Verbatim
    (root_search "(directory / \"rupam.toml\").exists()" "None"
     ^ "if rp_root is None:\n\
       \    raise FileNotFoundError(\n\
       \        \"No rupam.toml in the working directory or any folder above it: \"\n\
       \        \"run this script from inside its project\"\n\
       \    )\n")
;;

let here_root =
  P.Verbatim
    (root_search
       (Printf.sprintf
          "any(directory.glob(\"*%s\"))\n\
          \        or any((directory / marker).exists() for marker in [%s])"
          Location.here_suffix
          (String.concat ", " (List.map (Printf.sprintf "%S") Location.here_markers)))
       "pathlib.Path.cwd()")
;;

let session_streams =
  {|
for stream in (sys.stdout, sys.stderr):
    if isinstance(stream, io.TextIOWrapper):
        stream.reconfigure(encoding="utf-8")
|}
;;

let script_output =
  P.Verbatim
    {|if isinstance(sys.stdout, io.TextIOWrapper):
    sys.stdout.reconfigure(encoding="utf-8")
|}
;;

let helpers = lazy (Preamble.helpers (Adapters.python ^ Adapters.polars))

let script ?(printing = Host.Native) root items =
  let names = Host.printing printing (names root) in
  let body = statements names items in
  let body =
    match Host.uses_root names, Host.root names with
    | true, Project -> project_root :: body
    | true, Here -> here_root :: body
    | _ -> body
  in
  let shows = function
    | C.Show _ -> true
    | Define _ | Variant _ | Write _ -> false
  in
  let body = if List.exists shows items then script_output :: body else body in
  P.program (P.Verbatim (Preamble.used (Lazy.force helpers) (P.used_names body)) :: body)
;;

let result names (t : C.table) ~path =
  P.Expression (P.call "print" [ P.call "rp_result" [ table names t; P.Str path ] ])
;;
