module C = Program
module T = Ground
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
let missing_text = R.call "as.character" [ R.Na ]
let clock seconds = R.qualified "hms" "as_hms" [ R.Positional seconds ]

let constant : C.constant -> R.expr = function
  | Int i | Number i -> integer i
  | Float f -> R.Number (R.number f)
  | Text s | Path s -> R.String s
  | Regex r -> R.String (Regex.source r)
  | Picture p -> R.String (Date_format.strftime p)
  | Bool b -> R.Logical b
  | Date d -> R.call "as.Date" [ R.String (Calendar.to_iso d) ]
  | Time t -> clock (R.Number (string_of_int t))
;;

let missing typ =
  match T.scalar typ with
  | Int | Float -> R.Na_real
  | String | Path | Regex -> missing_text
  | Date -> R.call "as.Date" [ missing_text ]
  | Time -> clock R.Na_real
  | _ -> R.Na
;;

let empty typ =
  match T.scalar typ with
  | Int | Float -> R.call "numeric" []
  | String | Path | Regex -> R.call "character" []
  | Date -> R.call "as.Date" [ R.call "character" [] ]
  | Time -> clock (R.call "numeric" [])
  | _ -> R.call "logical" []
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
  | Approx -> invalid_arg "~= lowers through approximately"
  | And -> Both
  | Or -> Either
;;

let approximately a b =
  R.Binary
    ( Less_equal
    , R.call "abs" [ R.Binary (Subtract, a, b) ]
    , R.Binary
        ( Multiply
        , R.call "sqrt" [ R.Dollar (R.Name ".Machine", "double.eps") ]
        , R.call "pmax" [ R.call "abs" [ a ]; R.call "abs" [ b ] ] ) )
;;

let lubridate f args = R.qualified "lubridate" f (List.map (fun a -> R.Positional a) args)

let weekday a =
  R.qualified "lubridate" "wday" [ R.Positional a; R.Named ("week_start", R.Number "1") ]
;;

let format_spec =
  Re.compile
    (Re.Perl.re {|^(?:(.)?([<>^=]))?([-+ ])?(0)?([0-9]+)?(,)?(?:\.([0-9]+))?([dfeg%])$|})
;;

let padded value width =
  R.qualified
    "stringr"
    "str_pad"
    [ R.Positional value
    ; R.Positional (R.Number (string_of_int width))
    ; R.Named ("pad", R.String "0")
    ]
;;

let date_text value = padded (R.call "as.character" [ value ]) 10

let format_date value picture =
  List.map
    (function
      | Date_format.Field Year -> padded (lubridate "year" [ value ]) 4
      | Field Month -> padded (lubridate "month" [ value ]) 2
      | Field Day -> padded (lubridate "day" [ value ]) 2
      | Literal text -> R.String text)
    (Date_format.pieces picture)
;;

let format_number v spec =
  let fallback () = R.call "rp_format_number" [ v; R.String spec ] in
  match Re.exec_opt format_spec spec with
  | None -> fallback ()
  | Some g ->
    let part i = Re.Group.get_opt g i in
    let fill = part 1
    and align = part 2
    and sign = part 3
    and zero = Option.is_some (part 4)
    and width = part 5
    and grouping = Option.is_some (part 6)
    and precision = Option.value (part 7) ~default:"6"
    and kind = Option.get (part 8) in
    let left = align = Some "<" in
    let plain_fill = fill = None || fill = Some " " in
    let supported =
      plain_fill
      && (align = None || align = Some ">" || left)
      && (not (zero && (left || align <> None || grouping)))
      && (not (grouping && (kind = "e" || kind = "g")))
      && not (kind = "%" && width <> None)
    in
    let padded =
      (not zero) && align <> Some "=" && not (grouping && (kind = "e" || kind = "g"))
    in
    if (not supported) && not padded
    then fallback ()
    else (
      let pad_to, width = if supported then None, width else width, None in
      let flag =
        String.concat
          ""
          ((if left then [ "-" ] else [])
           @ (if zero then [ "0" ] else [])
           @ Option.to_list (Option.map (fun s -> if s = "-" then "" else s) sign))
      in
      let digits =
        match kind with
        | "d" -> []
        | "g" ->
          [ R.Named ("digits", R.Number (string_of_int (max 1 (int_of_string precision))))
          ]
        | _ -> [ R.Named ("digits", R.Number precision) ]
      in
      let formatted value format =
        R.Call
          ( R.Name "formatC"
          , [ R.Positional value; R.Named ("format", R.String format) ]
            @ digits
            @ Option.to_list (Option.map (fun w -> R.Named ("width", R.Number w)) width)
            @ (if flag = "" then [] else [ R.Named ("flag", R.String flag) ])
            @ if grouping then [ R.Named ("big.mark", R.String ",") ] else [] )
      in
      let body =
        match kind with
        | "%" ->
          R.call
            "paste0"
            [ formatted (R.Binary (Multiply, v, R.Number "100")) "f"; R.String "%" ]
        | kind -> formatted v kind
      in
      match pad_to with
      | None -> body
      | Some w ->
        R.qualified
          "stringr"
          "str_pad"
          [ R.Positional body
          ; R.Positional (R.Number w)
          ; R.Named
              ( "side"
              , R.String
                  (match align with
                   | Some "<" -> "right"
                   | Some "^" -> "both"
                   | _ -> "left") )
          ; R.Named ("pad", R.String (Option.value fill ~default:" "))
          ])
;;

let rec filled args : Host_code.t -> R.expr =
  let native ({ from; name } : Host_code.name) =
    match from with
    | None -> R.Name name
    | Some from -> R.Namespaced (from, name)
  in
  let given : Host_code.argument -> R.argument = function
    | Positional x -> R.Positional (filled args x)
    | Named (n, x) -> R.Named (n, filled args x)
  in
  function
  | Argument i -> List.nth args i
  | Matching ({ argument; refusal; _ } as matching) ->
    (match R.unlocated (List.nth args argument) with
     | R.String s -> R.String (Host_code.regex matching s)
     | _ -> Diagnostic.fail Dialect_capability refusal)
  | Text s -> R.String s
  | Whole i -> R.Number (string_of_int i)
  | Name n -> native n
  | Call (f, given_args) -> R.Call (native f, List.map given given_args)
  | Method (x, name, given_args) ->
    R.Call (R.Dollar (filled args x, name), List.map given given_args)
  | Attribute (x, name) -> R.Dollar (filled args x, name)
  | Operation (op, a, b) ->
    let op : R.operator =
      match op with
      | Greater -> Greater
      | Greater_equal -> Greater_equal
      | Less -> Less
      | Subtract -> Subtract
    in
    R.Binary (op, filled args a, filled args b)
  | Applied (parameter, body, x) ->
    R.Call (R.Function ([ parameter ], filled args body), [ R.Positional (filled args x) ])
;;

let parse_date s picture =
  R.Call
    ( R.Name "as.Date"
    , [ R.Positional
          (if_else
             (R.call "grepl" [ R.String (Date_format.pattern picture); s ])
             s
             missing_text)
      ; R.Named ("format", R.String (Date_format.strftime picture))
      ] )
;;

let read_primitive (kind : Primitive_text.kind) text =
  match kind with
  | Int | Float -> double text
  | Bool -> R.Binary (Equal, text, R.String "TRUE")
;;

let parse_primitive ~inline (kind : Primitive_text.kind) text =
  let keep accepted value =
    if inline
    then if_else (accepted value) value R.Na
    else (
      let parsed = R.Name "parsed" in
      R.Call
        ( R.Function ([ "parsed" ], if_else (accepted parsed) parsed R.Na)
        , [ R.Positional value ] ))
  in
  let matching pattern =
    double
      (if_else
         (R.call "grepl" [ R.String ("^" ^ pattern ^ "$"); text ])
         text
         missing_text)
  in
  match kind with
  | Int ->
    keep
      (fun v ->
         R.Binary
           (Less_equal, R.call "abs" [ v ], R.Number (Integer.to_string Integer.max)))
      (matching Primitive_text.integer_pattern)
  | Float ->
    keep (fun v -> R.call "is.finite" [ v ]) (matching Primitive_text.decimal_pattern)
  | Bool ->
    let is value = R.Binary (Equal, text, R.String value) in
    if_else (R.Binary (Either, is "TRUE", is "FALSE")) (is "TRUE") R.Na
;;

let dates (row : Prelude.row) args =
  match row, args with
  | Floor_year, [ a ] ->
    Some (lubridate "make_date" [ lubridate "year" [ a ]; R.Number "1"; R.Number "1" ])
  | Floor_month, [ a ] ->
    Some
      (lubridate
         "make_date"
         [ lubridate "year" [ a ]; lubridate "month" [ a ]; R.Number "1" ])
  | Floor_week, [ a ] ->
    Some
      (R.Binary
         (Subtract, a, lubridate "ddays" [ R.Binary (Subtract, weekday a, R.Number "1") ]))
  | (Days | Months), [ n ] -> Some (R.call "as.integer" [ n ])
  | _ -> None
;;

let add_months a n =
  R.qualified
    "lubridate"
    "add_with_rollback"
    [ R.Positional a
    ; R.Positional (R.qualified "lubridate" "period" [ R.Named ("month", n) ])
    ]
;;

let add_days a n = R.Binary (Add, a, n)

let date_arithmetic ~add_months ~add_days (op : Syntax.binary) ta tb a b =
  match op, T.scalar ta, T.scalar tb with
  | Add, Date, Period -> Some (add_months a b)
  | Sub, Date, Period -> Some (add_months a (R.Negate b))
  | Add, Date, Duration -> Some (add_days a b)
  | Sub, Date, Duration -> Some (add_days a (R.Negate b))
  | Sub, Date, Date -> Some (R.Binary (Subtract, double a, double b))
  | _ -> None
;;

let scalars (row : Prelude.row) args =
  match dates row args with
  | Some e -> Some e
  | None ->
    (match row, args with
     | Round_digits, [ x; d ] -> Some (R.call "round" [ x; R.call "as.integer" [ d ] ])
     | _ when Prelude.arithmetic row -> Some (R.call (Prelude.row_name row) args)
     | Detect, _ ->
       Some
         (R.qualified
            "stringr"
            (Prelude.row_name row)
            (List.map (fun a -> R.Positional a) args))
     | _ -> None)
;;

let builtin (row : Prelude.row) args =
  match scalars row args, row, args with
  | Some e, _, _ -> e
  | None, Pmin, [ a; b ] -> R.call "pmin" [ a; b ]
  | None, Pmax, [ a; b ] -> R.call "pmax" [ a; b ]
  | None, Present, [ x ] -> R.Not (R.call "is.na" [ x ])
  | None, Absent, [ x ] -> R.call "is.na" [ x ]
  | None, _, _ -> invalid_arg "Wrong arguments to a builtin"
;;

let file_path names location =
  match Host.file names location, Host.root names with
  | Fixed s, _ -> R.String s
  | Under_root s, Project when s <> ".." && not (String.starts_with ~prefix:"../" s) ->
    R.qualified "here" "here" (if s = "" then [] else [ R.Positional (R.String s) ])
  | Under_root s, root ->
    let base =
      match root with
      | Project -> R.qualified "here" "here" []
      | Here | Resolved _ -> R.Name "rp_root"
    in
    let rec join base = function
      | ".." :: rest -> join (R.qualified "base" "dirname" [ R.Positional base ]) rest
      | [] | [ "" ] -> base
      | parts -> R.call "file.path" [ base; R.String (String.concat "/" parts) ]
    in
    join base (String.split_on_char '/' s)
;;

let integer_columns (t : C.table) =
  List.filter_map (fun (n, typ) -> if T.scalar typ = Int then Some n else None) t.schema
;;

let any_of x = R.Call (R.Name "any", [ R.Positional x; R.Named ("na.rm", R.Logical true) ])
let beyond_int v = R.Binary (Greater, v, R.Number (Integer.to_string Integer.max))
let by_columns by = if by = [] then [] else [ R.Named (".by", all_of by) ]
let summarise arguments = R.Call (R.Name "summarise", arguments)

type column =
  { name : string
  ; levels : T.scale option
  ; values : R.expr
  }

type domain =
  | Observed of string list
  | Observed_levels of string
  | Supplied of column
  | Computed of string * R.expr

type grid =
  { within : string list
  ; domains : domain list
  ; present : bool
  ; masks : bool
  }

type filling =
  { filled : string
  ; among : T.scale option
  ; masked : R.expr
  ; plain : R.expr
  }

let extracted x pattern group =
  R.qualified
    "stringr"
    "str_extract"
    [ R.Positional x
    ; R.Positional (R.String pattern)
    ; R.Named ("group", R.Number (string_of_int group))
    ]
;;

let all_matches x (r : Replacement.t) =
  R.qualified
    "stringr"
    "str_match_all"
    [ R.Positional x; R.Positional (R.String (Replacement.capture r Icu)) ]
;;

let between_matches x r =
  R.qualified
    "stringr"
    "str_split"
    [ R.Positional x; R.Positional (R.String (Regex.lower Icu (Replacement.pattern r))) ]
;;

let pasted ?collapse parts =
  R.qualified
    "stringr"
    "str_c"
    (List.map (fun part -> R.Positional part) parts
     @ Option.to_list (Option.map (fun s -> R.Named ("collapse", R.String s)) collapse))
;;

let group_number r name =
  1 + Option.get (List.find_index (String.equal name) (Replacement.captured r))
;;

let around_match r = Replacement.around r Icu ~before:"((?s:.*?))" ~after:"((?s:.*))"
let after_match r = List.length (Replacement.captured r) + 2

(* stringr reads one digit after a backslash as a group. *)
let replacement_text ~dialect r =
  let written backslash = function
    | Replacement.Fixed s -> String.concat backslash (String.split_on_char '\\' s)
    | Group name when name = Regex.whole_match -> {|\\0|}
    | Group name -> Printf.sprintf {|\\%d|} (group_number r name)
  in
  let escapes = function
    | Replacement.Fixed s -> String.contains s '\\'
    | Group _ -> false
  in
  match Replacement.pieces r with
  | Some pieces
    when List.length (Replacement.captured r) <= 9
         && not (dialect = Regex.Rust && List.exists escapes pieces) ->
    Some (String.concat "" (List.map (written {|\\\\|}) pieces))
  | _ -> None
;;

let replaced_text ~dialect ~every x r text =
  R.qualified
    "stringr"
    (if every then "str_replace_all" else "str_replace")
    (List.map
       (fun x -> R.Positional x)
       [ x; R.String (Replacement.capture r dialect); R.String text ])
;;

module type TABLES = sig
  val adapters : string
  val inline_helpers : bool
  val dialect : Regex.dialect
  val integer_text : R.expr -> R.expr
  val float_text : R.expr -> R.expr
  val read : Ground.t C.file -> path:R.expr -> R.expr
  val write : R.expr -> path:R.expr -> ints:string list -> R.expr
  val choose : R.expr -> R.expr -> R.expr -> R.expr
  val distinct : R.expr -> drop_missing:bool -> R.expr
  val product : R.expr -> R.expr
  val range : R.expr -> R.expr -> R.expr
  val places : R.expr
  val time_extreme : R.expr -> R.expr
  val across_row : Dialect.reduction -> R.expr list -> R.expr
  val replaces_in_polars : bool
  val rows_keep_missing : Prelude.reduction -> bool
  val exactly : Definition.exact -> (R.expr -> R.expr) -> R.expr -> R.expr
  val captured_date : R.expr -> R.expr
  val choose_dates : scalar:bool -> R.expr -> R.expr -> R.expr -> R.expr
  val orders_text : bool
  val named : ordered:bool -> total:bool -> (string * R.expr) list -> R.expr -> R.expr
  val leveled : T.scale -> R.expr -> R.expr
  val settle : (string * T.scale) list -> R.expr -> R.expr
  val add_months : R.expr -> R.expr -> R.expr
  val add_days : R.expr -> R.expr -> R.expr

  val computed
    :  R.expr
    -> by:string list
    -> string
    -> T.t
    -> C.expr
    -> (C.expr -> R.expr)
    -> R.expr

  val summarise : R.expr -> by:string list -> R.argument list -> R.expr

  val join
    :  R.expr
    -> R.expr
    -> on:string list
    -> kind:C.join_kind
    -> relationship:C.relationship option
    -> columns:string list
    -> R.expr

  val rows : column list -> R.expr
  val bind_rows : R.expr list -> R.expr
  val builtin : Prelude.row -> R.expr list -> R.expr option
  val template : Function.native -> Host_code.t
  val order_by : (string * C.direction) list -> R.expr
  val order_name : (string * C.direction) list -> string option
  val nests_ordered_windows : bool
  val sample : R.expr -> by:string list -> n:R.expr -> seed:R.expr -> R.expr
  val drop : R.expr -> string list -> R.expr
  val with_orders : R.expr -> (string * C.direction) list list -> R.expr

  val running
    :  R.expr
    -> name:string
    -> column:string
    -> order:string
    -> by:string list
    -> average:bool
    -> keeps:bool
    -> R.expr

  val expand : R.expr -> grid -> R.expr

  val complete
    :  R.expr
    -> grid
    -> fill:filling list
    -> everywhere:bool
    -> columns:string list
    -> R.expr

  val pivot_wider
    :  R.expr
    -> ids:string list
    -> key:string
    -> value:string
    -> levels:string list
    -> fill:(R.expr * bool) option
    -> R.expr
end

type checking =
  | Unchecked
  | Wrapped

let wrapped checking helper arguments v =
  match checking with
  | Unchecked -> v
  | Wrapped -> R.call helper arguments
;;

let int_range checking v = wrapped checking "rp_int" [ v ] v
let whole_range checking v = wrapped checking "rp_whole" [ v ] v
let date_range checking v = wrapped checking "rp_date" [ v ] v

let parsed checking parsed text v =
  wrapped checking "rp_parsed" [ text; v; R.String (Prelude.expected parsed) ] v
;;

let primitive
      ~inline
      ~session
      checking
      (kind : Primitive_text.kind)
      (invalid : Prelude.invalid)
      text
  =
  match invalid, checking with
  | Is_missing, _ -> parse_primitive ~inline kind text
  | Fails, Unchecked when not session -> read_primitive kind text
  | Fails, Unchecked -> parse_primitive ~inline kind text
  | Fails, Wrapped ->
    parsed checking (Primitive_text kind) text (parse_primitive ~inline kind text)
;;

let alone checked = if checked then Wrapped else Unchecked
let parsed_value ~checked = parsed (alone checked)
let primitive_value ~checked = primitive ~inline:false ~session:false (alone checked)
let present checking v = wrapped checking "rp_present" [ v ] v
let complete checking v = wrapped checking "rp_complete" [ v ] v

let n_distinct x ~drop_missing =
  R.qualified
    "dplyr"
    "n_distinct"
    [ R.Positional x; R.Named ("na.rm", R.Logical drop_missing) ]
;;

let product x =
  R.Call (R.Name "prod", [ R.Positional x; R.Named ("na.rm", R.Logical true) ])
;;

let over_present x f = R.Call (f, [ R.Positional x; R.Named ("na.rm", R.Logical true) ])
let natively (_ : Definition.exact) aggregate x = aggregate x

let reduction
      ?(choose = if_else)
      ?(distinct = n_distinct)
      ?(product = product)
      ?(time_extreme = clock)
      ?(exactly = natively)
      ?(missing_when_empty = false)
      checking
      ({ reduction = r; input; drop_missing; _ } as plan : Dialect.reduction)
      source
  =
  let x = if plan.require_present then complete checking source else source in
  let exact_with aggregate exact = exactly exact (fun x -> over_present x aggregate) x in
  let present = over_present x in
  let missing =
    match (r : Prelude.reduction) with
    | Defined _ | Distinct | Count -> R.Na_real
    | Fold _ | First | Last -> missing input.typ
  in
  let unless_empty value =
    if missing_when_empty
    then value
    else choose (R.call "all" [ R.call "is.na" [ x ] ]) missing value
  in
  let value =
    match r with
    | Defined { exact; r = { package; name; without_values; _ }; _ } ->
      let value =
        exact_with
          (match package with
           | None -> R.Name name
           | Some package -> R.Namespaced (package, name))
          exact
      in
      (match without_values with
       | Not_a_number -> unless_empty value
       | Missing -> value)
    | Fold Add when Host.integer input ->
      unless_empty
        (match checking with
         | Wrapped -> R.call "rp_int_sum" [ x ]
         | Unchecked -> present (R.Name "sum"))
    | Fold Add -> unless_empty (present (R.Name "sum"))
    | Fold Multiply -> unless_empty (product x)
    | Fold ((Least | Greatest) as extreme) ->
      let value = present (R.Name (if extreme = Least then "min" else "max")) in
      unless_empty
        (match T.scalar input.typ with
         | Time -> time_extreme value
         | Bool -> R.call "as.logical" [ value ]
         | _ -> value)
    | Fold ((Either | Both) as f) ->
      let name = Prelude.reduction_name (Fold f) in
      if drop_missing then present (R.Name name) else R.call name [ x ]
    | Distinct -> double (distinct x ~drop_missing)
    | First | Last ->
      R.qualified
        "dplyr"
        (if r = First then "first" else "last")
        [ R.Positional x; R.Named ("na_rm", R.Logical drop_missing) ]
    | Count -> double (R.qualified "dplyr" "n" [])
  in
  if plan.missing_if_any then choose (R.call "anyNA" [ source ]) missing value else value
;;

let vector_reduction ~checked r policy x value =
  reduction
    ~choose:(fun c a b -> R.If (c, a, b))
    (alone checked)
    (Dialect.reduction ~checked r (C.Decided policy) x)
    value
;;

let ranking ?(vector = false) (ties : C.ties) (input : C.expr) decision x =
  let ranked name =
    if vector then R.qualified "dplyr" name [ R.Positional x ] else R.call name [ x ]
  in
  let rank =
    match ties with
    | Min_ties -> ranked "min_rank"
    | Dense_ties -> ranked "dense_rank"
    | Average_ties | Max_ties ->
      (* Base R would order text by the locale. *)
      let ordered = if T.scalar input.typ = String then ranked "min_rank" else x in
      R.Call
        ( R.Name "rank"
        , [ R.Positional ordered
          ; R.Named ("na.last", R.String "keep")
          ; R.Named
              ("ties.method", R.String (if ties = Max_ties then "max" else "average"))
          ] )
  in
  let rank = double rank in
  if C.decided decision = Keep && T.is_optional input.typ
  then (
    let missing = R.call "is.na" [ x ] in
    if_else (R.Binary (Either, missing, R.call "any" [ missing ])) R.Na_real rank)
  else rank
;;

let running ?(vector = false) ~average ~skips x =
  let missing = R.call "is.na" [ x ] in
  let filled value =
    if skips
    then R.qualified "dplyr" "coalesce" [ R.Positional x; R.Positional value ]
    else x
  in
  let total = R.call "cumsum" [ filled (R.Number "0") ] in
  let value =
    if not average
    then total
    else (
      let infinite = R.Number "Inf" in
      let count =
        if skips
        then R.call "cumsum" [ R.call "as.numeric" [ R.Not missing ] ]
        else if vector
        then R.call "seq_along" [ x ]
        else R.call "row_number" []
      in
      R.call
        "pmin"
        [ R.call
            "pmax"
            [ R.Binary (Divide, total, count); R.call "cummin" [ filled infinite ] ]
        ; R.call "cummax" [ filled (R.Negate infinite) ]
        ])
  in
  if skips then if_else missing R.Na_real value else value
;;

let order_columns =
  List.map (fun ((x : C.expr), direction) ->
    match x.node with
    | Column n -> n, direction
    | _ -> invalid_arg "The checker allows only columns in order_by")
;;

let native_order = function
  | [ ((x : C.expr), C.Ascending) ] -> not (T.is_optional x.typ)
  | _ -> false
;;

let rows_name = "rp_rows"

module Make (Tables : TABLES) = struct
  let ordering = function
    | [ ((x : C.expr), _) ] as order when native_order order ->
      (match x.node with
       | Column n -> R.Column n
       | _ -> invalid_arg "The checker allows only columns in order_by")
    | order -> Tables.order_by (order_columns order)
  ;;

  let orders exprs =
    let found = ref [] in
    List.iter
      (fun e ->
         ignore
           (C.exists
              (fun e ->
                 (match e.node with
                  | Window ((Position | Shift _ | Running _), (_ :: _ as order))
                    when not (native_order order) ->
                    let order = order_columns order in
                    if not (List.mem order !found) then found := order :: !found
                  | _ -> ());
                 false)
              e))
      exprs;
    List.rev !found
  ;;

  let rec leveled_already names (e : C.expr) =
    match e.node with
    | Column _ -> true
    | Builtin (Parse (Stored_value (_ :: _), _), _) -> not Tables.orders_text
    | If (_, a, b) | Coalesce (a, b) -> leveled_already names a && leveled_already names b
    | Require x | Window (Shift { input = x; _ }, _) -> leveled_already names x
    | Reduce (((First | Last) as r), decision, x) when C.shape x = Columnar ->
      let plan = Dialect.reduction ~checked:(Host.checked names) r decision x in
      leveled_already names x && not plan.missing_if_any
    | Reduce ((Fold (Least | Greatest) as r), decision, x) when C.shape x = Columnar ->
      let plan = Dialect.reduction ~checked:(Host.checked names) r decision x in
      native_extreme names plan && not plan.missing_if_any
    | _ -> false

  and native_extreme names (plan : Dialect.reduction) =
    match plan.reduction with
    | Fold (Least | Greatest) ->
      Tables.orders_text
      && T.levels plan.input.typ <> None
      && leveled_already names plan.input
    | _ -> false
  ;;

  let unsettled names (e : C.expr) =
    match T.scale e.typ with
    | Some levels when not (leveled_already names e) -> Some levels
    | _ -> None
  ;;

  let position { T.names; _ } value =
    let case i name =
      R.Positional
        (R.Binary
           ( Tilde
           , R.Binary (Equal, value, R.String name)
           , R.Number (string_of_int (i + 1)) ))
    in
    let index name = List.find_index (String.equal name) names in
    match R.unlocated value with
    | R.String name when index name <> None ->
      R.Number (string_of_int (Option.get (index name) + 1))
    | _ -> R.qualified "dplyr" "case_when" (List.mapi case names)
  ;;

  let leveled (typ : T.t) value =
    Option.fold (T.scale typ) ~none:value ~some:(fun levels ->
      Tables.leveled levels value)
  ;;

  let relists name (e : C.expr) =
    match e.node with
    | Convert x -> T.levels e.typ <> None && C.is_column name x
    | _ -> false
  ;;

  let is_sequence (e : C.expr) =
    match e.node with
    | Sequence _ -> true
    | _ -> false
  ;;

  let polars_value names (e : C.expr) : Python_syntax.expr =
    match e.node with
    | Constant (Text s) -> Str s
    | Constant (Int i) -> Int (Integer.to_string i)
    | Constant (Float x) -> Float (Python_syntax.float x)
    | Constant (Bool b) -> Bool b
    | Variable id -> Name (Host.name names id)
    | _ ->
      Diagnostic.fail
        ~span:e.span
        Dialect_capability
        "r-tidypolars cannot compute this value inside a match. Compute it before the \
         verb and use its name"
  ;;

  let read_groups names r =
    C.rewrite (fun (e : C.expr) ->
      match e.node with
      | Variable id
        when List.exists
               (fun ((field : C.id), _) -> field.stamp = id.stamp)
               (Replacement.fields r) -> C.remake e (Column (Host.name names id))
      | _ -> e)
  ;;

  let over_groups names r value (e : C.expr) write =
    let fields = Replacement.fields r in
    let parameter (id, _) = Host.name names id in
    let body = write (read_groups names r e) in
    if fields = []
    then body
    else
      R.Call
        ( R.Function (List.map parameter fields, body)
        , List.map (fun (_, group) -> R.Positional (value (group_number r group))) fields
        )
  ;;

  let found = R.Name "rp_found"
  let rows_found = R.call "nrow" [ found ]
  let found_group i = R.Matrix_column (found, i + 1)

  let replaced ~every names x r write =
    let body = Replacement.body r in
    let around = around_match r in
    if not every
    then
      R.qualified
        "dplyr"
        "coalesce"
        [ R.Positional
            (pasted
               [ extracted x around 1
               ; over_groups names r (fun i -> extracted x around (i + 1)) body write
               ; extracted x around (after_match r)
               ])
        ; R.Positional x
        ]
    else (
      let between = R.Name "rp_between" in
      let changed = over_groups names r found_group body write in
      let changed =
        if Replacement.fields r = []
        then R.call "rep" [ changed; rows_found ]
        else changed
      in
      let joined = pasted ~collapse:"" [ between; R.call "c" [ changed; R.String "" ] ] in
      let none = R.Binary (Equal, rows_found, R.Number "0") in
      R.call
        "as.character"
        [ R.call
            "mapply"
            [ R.Function ([ "rp_between"; "rp_found" ], R.If (none, between, joined))
            ; between_matches x r
            ; all_matches x r
            ]
        ])
  ;;

  let rec expression checking names (e : C.expr) : R.expr =
    match unsettled names e with
    | Some levels -> Tables.leveled levels (written checking names e)
    | None -> lowered ~branch:(expression checking names) checking names e

  and written checking names e =
    match unsettled names e with
    | Some _ -> lowered ~branch:(written checking names) checking names e
    | None -> expression checking names e

  and lowered ~branch checking names (e : C.expr) : R.expr =
    let go = expression checking names in
    let written = written checking names in
    match e.node with
    | Column n -> R.Column n
    | Variable { stamp = 0; name } -> R.Name name
    | Variable id ->
      let value = R.Dollar (R.Name ".env", Host.name names id) in
      if e.typ.shape = Some Scalar && List.mem (T.scalar e.typ) [ T.Date; T.Time ]
      then Tables.captured_date value
      else value
    | Constant c -> constant c
    | Absent -> missing e.typ
    | If (c, a, b)
      when List.mem (T.scalar e.typ) [ T.Date; T.Time ] || T.levels e.typ <> None ->
      Tables.choose_dates ~scalar:(C.shape c = Scalar) (go c) (branch a) (branch b)
    | If (c, a, b) when C.shape c = Scalar -> Tables.choose (go c) (go a) (go b)
    | If (c, a, b) -> if_else (go c) (go a) (go b)
    | Coalesce (a, b) ->
      R.qualified "dplyr" "coalesce" [ R.Positional (branch a); R.Positional (branch b) ]
    | Absolute_path location -> file_path names location
    | Builtin (Parse (Date_text, invalid), [ s; { node = Constant (Picture p); _ } ]) ->
      let text = go s in
      let day = parse_date text p in
      date_range
        checking
        (match invalid with
         | Fails -> parsed checking Date_text text day
         | Is_missing -> day)
    | Builtin (Parse (Stored_value [], _), _) -> missing_text
    | Builtin (Parse (Stored_value mapping, invalid), [ x ]) ->
      Tables.named
        ~ordered:(Option.fold (T.scale e.typ) ~none:false ~some:(fun s -> s.T.ordered))
        ~total:(invalid = Fails && not (Host.checked names))
        (List.map (fun (tag, value) -> tag, constant value) (Host.stored e.span mapping))
        (go x)
    | Builtin (Parse (Primitive_text kind, invalid), [ s ]) ->
      primitive
        ~inline:Tables.inline_helpers
        ~session:(Host.checked names)
        checking
        kind
        invalid
        (go s)
    | Builtin ((Replace _ as row), args) ->
      let x, every, r = Option.get (Host.replacement row args) in
      (match replacement_text ~dialect:Tables.dialect r with
       | Some text -> replaced_text ~dialect:Tables.dialect ~every (go x) r text
       | None when Tables.replaces_in_polars ->
         let scalar = polars_value names in
         let checked = Host.checked names in
         let x = Polars.expression ~checked ~scalar x in
         Replacement.computed r
         |> Polars.replaced ~checked ~scalar ~span:e.span ~every x
         |> Polars_in_r.expr ~span:e.span
       | None ->
         replaced ~every names (go x) r (fun body -> expression checking names body))
    | Builtin (row, args) ->
      let args = List.map written (Host.patterns Tables.dialect row args) in
      Option.value (Tables.builtin row args) ~default:(builtin row args)
    | Convert x when T.levels e.typ <> None ->
      if Tables.orders_text then R.call "as.character" [ go x ] else go x
    | Invoke (f, _, args) ->
      filled (List.map written args) (Tables.template (Function.native f))
    | Convert x ->
      (match T.scalar x.typ, T.scalar e.typ with
       | Bool, _ -> double (go x)
       | Float, Int -> whole_range checking (go x)
       | _ -> go x)
    | Nominal x -> go x
    | Unary (Not, x) -> R.Not (go x)
    | Unary (Negate, x) -> R.Negate (go x)
    | Binary (Approx, a, b) -> approximately (go a) (go b)
    | Binary (((Add | Sub | Mul) as op), a, b) when Host.integer a && Host.integer b ->
      int_range checking (R.Binary (operator op, go a, go b))
    | Binary (op, a, b) when T.levels a.typ <> None ->
      let side =
        match op, unsettled names a, unsettled names b with
        | (Less | Less_equal | Greater | Greater_equal), Some levels, Some _ ->
          if Tables.orders_text then fun x -> position levels (written x) else go
        | _ -> written
      in
      R.Binary (operator op, side a, side b)
    | Binary (op, a, b) ->
      (match
         date_arithmetic
           ~add_months:Tables.add_months
           ~add_days:Tables.add_days
           op
           a.typ
           b.typ
           (go a)
           (go b)
       with
       | Some v when T.scalar e.typ = Date -> date_range checking v
       | Some v -> v
       | None -> R.Binary (operator op, go a, go b))
    | Require x -> present checking (branch x)
    | Count -> double (R.qualified "dplyr" "n" [])
    | Each ([ (id, ({ node = Sequence _; _ } as range)) ], { node = Convert x; _ })
      when x.node = Variable id -> go range
    | Sequence ({ node = Constant (Int first); _ }, { node = Count; _ })
      when first = Integer.one -> Tables.places
    | Sequence (first, last) -> Tables.range (go first) (go last)
    | Reduce (r, C.Decided policy, x)
      when C.shape x = Scalar && not (C.exists is_sequence x) ->
      vector_reduction ~checked:(Host.checked names) r policy x (go x)
    | Window (Rank, order) ->
      let x, direction = List.hd order in
      let rank = R.call "min_rank" [ go x ] in
      let rank =
        if direction = C.Descending
        then R.call "min_rank" [ R.Negate (R.call "as.integer" [ rank ]) ]
        else rank
      in
      double
        (if T.is_optional x.typ
         then
           R.qualified
             "dplyr"
             "coalesce"
             [ R.Positional rank
             ; R.Positional
                 (R.Binary
                    (Add, R.call "sum" [ R.Not (R.call "is.na" [ go x ]) ], R.Number "1"))
             ]
         else rank)
    | Window (Ranking { ties; input; decision }, _) ->
      ranking ties input decision (go input)
    | Window (Running { average; input; decision }, order) ->
      let x = go input in
      let apply =
        running ~average ~skips:(T.is_optional input.typ && C.decided decision <> Keep)
      in
      if order = []
      then apply x
      else
        R.qualified
          "dplyr"
          "with_order"
          [ R.Positional (ordering order)
          ; R.Positional (R.Function ([ "x" ], apply (R.Name "x")))
          ; R.Positional x
          ]
    | Window (Position, order) ->
      double (R.call "row_number" (if order = [] then [] else [ ordering order ]))
    | Window (Shift { positions; input; default }, order) ->
      R.Call
        ( R.Name (if positions < 0 then "lead" else "lag")
        , [ R.Positional (branch input)
          ; R.Named ("n", R.Number (string_of_int (abs positions)))
          ]
          @ Option.to_list (Option.map (fun d -> R.Named ("default", branch d)) default)
          @ if order = [] then [] else [ R.Named ("order_by", ordering order) ] )
    | Reduce (r, decision, x) ->
      let plan = Dialect.reduction ~checked:(Host.checked names) r decision x in
      reduction
        ~choose:
          (match T.scalar plan.input.typ with
           | Date | Time -> Tables.choose_dates ~scalar:true
           | _ when T.levels plan.input.typ <> None -> Tables.choose_dates ~scalar:true
           | _ -> Tables.choose)
        ~distinct:Tables.distinct
        ~product:Tables.product
        ~time_extreme:Tables.time_extreme
        ~exactly:Tables.exactly
        ~missing_when_empty:(native_extreme names plan)
        checking
        plan
        (expression checking names plan.input)
    | Rowwise { values; body } ->
      (match Dialect.rowwise values body with
       | Expression x -> go x
       | Reduction (r, decision, item) ->
         reduce_row
           checking
           (Dialect.reduction ~checked:(Host.checked names) r decision item)
           (List.map go values))
    | Let (id, v, body) -> R.Block ([ Host.name names id, go v ], branch body)
    | Lift (bound, body) -> branch (Dialect.lifted bound body)
    | Member (x, { node = List items; _ }) ->
      let x = written x in
      if_else
        (R.call "is.na" [ x ])
        R.Na
        (R.Binary (In_set, x, R.call "c" (List.map written items)))
    | Construct (tag, []) -> R.String tag
    | Text pieces -> text checking names pieces
    | Apply (f, args) ->
      let callee =
        match f.node with
        | Variable id -> R.Name (Host.name names id)
        | _ -> go f
      in
      R.Call (callee, List.map (fun a -> R.Positional (go a)) args)
    | Call { inline = body; _ } when Tables.inline_helpers -> branch (C.unnamed body)
    | Call { inline = body; _ } when Host.needs_inline names body -> branch body
    | Call { helper; args; _ } ->
      R.Call
        (R.Name (Host.name names helper), List.map (fun a -> R.Positional (go a)) args)
    | Foreign (m, f, _) ->
      Diagnostic.fail
        ~span:e.span
        Dialect_capability
        ("R target cannot execute the Python capability " ^ m ^ "." ^ f)
    | Member _
    | Each _
    | Element _
    | Slice _
    | Match _
    | Lambda _
    | Construct _
    | Tuple _
    | List _
    | Record _
    | Field _
    | Embedded _ ->
      Diagnostic.fail
        ~span:e.span
        Unsupported_feature
        "This expression has no dplyr lowering"

  and reduce_row checking ({ reduction = r; input; policy; _ } as plan) values =
    let optional = T.is_optional input.typ in
    let values =
      if optional && plan.require_present
      then List.map (complete checking) values
      else values
    in
    let is_missing x = R.call "is.na" [ x ] in
    let first_present values =
      R.qualified "dplyr" "coalesce" (List.map (fun x -> R.Positional x) values)
    in
    let joined op = function
      | first :: rest -> List.fold_left (fun a b -> R.Binary (op, a, b)) first rest
      | [] -> invalid_arg "A row has at least one value"
    in
    let filled fallback =
      if optional && plan.drop_missing
      then List.map (fun x -> first_present [ x; R.Logical fallback ]) values
      else values
    in
    let absent = missing in
    let known value =
      let nothing =
        if policy = Keep
        then joined Either (List.map is_missing values)
        else is_missing (first_present values)
      in
      let empty =
        match r with
        | Defined _ | Distinct | Count -> R.Na_real
        | Fold _ | First | Last -> absent input.typ
      in
      if (not optional) || (policy = Keep && Tables.rows_keep_missing r)
      then value
      else (
        match T.scalar input.typ with
        | Date | Time -> Tables.choose_dates ~scalar:false nothing empty value
        | _ -> if_else nothing empty value)
    in
    match r with
    | Fold Either -> joined Either (filled false)
    | Fold Both -> joined Both (filled true)
    | First when not plan.drop_missing -> List.hd values
    | Last when not plan.drop_missing -> List.hd (List.rev values)
    | First -> first_present values
    | Last -> first_present (List.rev values)
    | Fold Add when Host.integer input ->
      int_range checking (known (Tables.across_row plan values))
    | Distinct -> double (Tables.across_row plan values)
    | _ -> known (Tables.across_row plan values)

  and text checking names pieces =
    let go = written checking names in
    let shown =
      List.filter_map
        (function
          | C.Shown (x, _) when T.is_optional x.typ -> Some (go x)
          | _ -> None)
        pieces
    in
    let part = function
      | C.Fixed s -> R.String s
      | Shown (x, format) ->
        let v = go x in
        (match format, T.scalar x.typ with
         | Some (Date_picture p), _ -> R.call "paste0" (format_date v p)
         | Some (Number_format spec), _ -> format_number v (Host.number_format x spec)
         | None, (String | Path | Regex) -> v
         | None, Date -> date_text v
         | None, Int -> Tables.integer_text v
         | None, Float -> Tables.float_text v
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
        missing_text
        joined
  ;;

  let deferred_counts measures =
    List.filter_map
      (fun (name, (x : C.expr)) ->
         match x.node with
         | Count | Reduce (Count, Decided (Skip | Fail), _) -> Some name
         | _ -> None)
      measures
  ;;

  let domains names ~scalar (g : C.grid) =
    let shadowed =
      C.exists (fun e ->
        match e.node with
        | Variable id -> List.mem_assoc (Host.name names id) g.among
        | _ -> false)
    in
    { within = g.within
    ; present = g.present
    ; masks = List.exists shadowed (C.grid_expressions g)
    ; domains =
        List.map
          (function
            | C.Observed [ name ] when T.levels (List.assoc name g.among) <> None ->
              Observed_levels name
            | Observed names -> Observed names
            | Supplied { name; values; holds } when C.reads_rows values ->
              let render x =
                if C.reads_rows x
                then expression Unchecked names x
                else leveled x.typ (scalar x)
              in
              let computed =
                Tables.computed (R.Name rows_name) ~by:g.within name holds values render
              in
              Computed (name, R.pipe computed (R.call "distinct" []))
            | Supplied { name; values; holds } ->
              Supplied { name; levels = T.scale holds; values = scalar values })
          g.domains
    }
  ;;

  let step checking names : C.step -> R.expr = function
    | Filter x -> R.call "filter" [ expression checking names x ]
    | Mutate { name; value = v; by } ->
      R.Call
        (R.Name "mutate", R.Named (name, expression checking names v) :: by_columns by)
    | Select columns -> R.call "select" [ all_of columns ]
    | Rename changes ->
      R.Call
        ( R.Name "rename"
        , List.map (fun (fresh, old) -> R.Named (fresh, R.Column old)) changes )
    | Summarize _ -> invalid_arg "A summary lowers through Tables.summarise"
    | Arrange keys ->
      R.call
        "arrange"
        (List.map
           (fun (x, d) ->
              let x = expression checking names x in
              if d = C.Descending then R.call "desc" [ x ] else x)
           keys)
    | Take n -> R.Call (R.Name "slice_head", [ R.Named ("n", R.Number (string_of_int n)) ])
    | Distinct _ -> R.call "distinct" []
    | Assert_key _ | Assert_present _ | Assert_total _ | Assert_cutoff _ | Validate _ ->
      invalid_arg "the session checks an assertion and never pipes it"
    | Pivot_longer { columns; names_to; values_to; _ } ->
      R.qualified
        "tidyr"
        "pivot_longer"
        [ R.Positional (all_of columns)
        ; R.Named ("names_to", R.String names_to)
        ; R.Named ("values_to", R.String values_to)
        ]
    | Sample _ -> invalid_arg "A sample lowers through Tables.sample"
    | Pivot_wider _ -> invalid_arg "A pivot lowers through Tables.pivot_wider"
    | Expand _ | Complete _ -> invalid_arg "Combinations lower through combined"
  ;;

  let check frame failure = R.call "list" [ frame; R.Function ([], failure) ]

  let flagged input ?(by = []) condition failure =
    let grouped =
      if by = []
      then input
      else R.pipe input (R.call "group_by" (List.map (fun n -> R.Column n) by))
    in
    let rec flag name = if List.mem name by then flag (name ^ "_") else name in
    check (R.pipe grouped (summarise [ R.Named (flag "c", condition) ])) failure
  ;;

  let repeated input columns failure =
    let rec counter name = if List.mem name columns then counter (name ^ "_") else name in
    let rows = counter "n" in
    check
      (R.pipe
         (R.pipe
            input
            (summarise (R.Named (rows, R.qualified "dplyr" "n" []) :: by_columns columns)))
         (summarise
            [ R.Named ("c", any_of (R.Binary (Greater, R.Name rows, R.Number "1"))) ]))
      failure
  ;;

  let grouping : C.step -> string list = function
    | Mutate { by; _ } | Summarize { by; _ } | Sample { by; _ } -> by
    | Filter _
    | Select _
    | Rename _
    | Arrange _
    | Take _
    | Distinct _
    | Assert_key _
    | Assert_present _
    | Assert_total _
    | Assert_cutoff _
    | Pivot_longer _
    | Validate _
    | Pivot_wider _ -> []
    | Expand grid | Complete { grid; _ } -> grid.within
  ;;

  let absent input columns failure =
    flagged
      input
      (List.fold_left
         (fun a c -> R.Binary (Either, a, R.call "is.na" [ R.Column c ]))
         (R.call "is.na" [ R.Column (List.hd columns) ])
         (List.tl columns)
       |> any_of)
      failure
  ;;

  let table_checks names input : C.step -> R.expr list = function
    | Validate checks ->
      let count i (_, x) =
        let x = expression Unchecked names x in
        let total name x =
          R.Named
            ( Printf.sprintf ".%s%d" name i
            , R.Call (R.Name "sum", [ R.Positional x; R.Named ("na.rm", R.Logical true) ])
            )
        in
        [ total "passed" x
        ; total "failed" (R.Not x)
        ; total "unknown" (R.call "is.na" [ x ])
        ]
      in
      [ R.call
          "rp_validate"
          [ R.pipe input (summarise (List.concat (List.mapi count checks)))
          ; R.strings (List.map (fun (check, _) -> Validation.to_json check) checks)
          ]
      ]
    | Assert_key columns ->
      let keys = R.strings columns in
      [ absent input columns (R.call "rp_key_missing" [ keys ])
      ; repeated input columns (R.call "rp_key_repeated" [ keys ])
      ]
    | Assert_present columns ->
      [ absent input columns (R.call "rp_missing_key" [ R.strings columns ]) ]
    | Assert_cutoff { place; count; columns } ->
      let edge =
        R.pipe
          input
          (R.call
             "filter"
             [ R.Binary
                 ( In_set
                 , R.Name place
                 , R.call
                     "c"
                     [ R.Number (string_of_int count)
                     ; R.Number (string_of_int (count + 1))
                     ] )
             ])
      in
      [ repeated edge columns (R.call "rp_cutoff_tied" [ R.strings columns ]) ]
    | Assert_total columns ->
      [ repeated input columns (R.call "rp_order_tied" [ R.strings columns ]) ]
    | Pivot_wider { ids; names_from; levels; _ } ->
      let key = R.Column names_from in
      [ flagged
          input
          (any_of
             (R.Binary
                ( Either
                , R.call "is.na" [ key ]
                , R.Not (R.Binary (In_set, key, R.strings levels)) )))
          (R.call "rp_unexpected_key" [])
      ; repeated input (ids @ [ names_from ]) (R.call "rp_duplicate_cell" [])
      ]
    | Filter _
    | Mutate _
    | Select _
    | Rename _
    | Summarize _
    | Arrange _
    | Take _
    | Sample _
    | Distinct _
    | Pivot_longer _
    | Expand _
    | Complete _ -> []
  ;;

  let step_expressions : C.step -> C.expr list = function
    | Filter x | Mutate { value = x; _ } -> [ x ]
    | Summarize { measures; _ } -> List.map snd measures
    | Arrange keys -> List.map fst keys
    | Sample { n; seed; _ } -> [ n; seed ]
    | Select _
    | Rename _
    | Take _
    | Distinct _
    | Assert_key _
    | Assert_present _
    | Assert_total _
    | Assert_cutoff _
    | Pivot_longer _
    | Pivot_wider _ -> []
    | Validate checks -> List.map snd checks
    | Expand _ -> []
    | Complete { fill; _ } -> List.map snd fill
  ;;

  (* One condition a session verifies, as a flag for each group, and what a failure
     raises. *)
  let conjunction = function
    | [] -> None
    | first :: rest ->
      Some (List.fold_left (fun a b -> R.Binary (R.Both, a, b)) first rest)
  ;;

  let rec broken names (condition : Checks.condition) =
    let go = expression Unchecked names in
    let missing x = R.call "is.na" [ x ] in
    let bound text = R.call "as.Date" [ R.String text ] in
    let failing ?(arguments = []) broken name = broken, R.call name arguments in
    match condition with
    | Int_range x -> failing (beyond_int (R.call "abs" [ go x ])) "rp_overflow"
    | Whole_range x -> failing (beyond_int (R.call "abs" [ go x ])) "rp_beyond_int"
    | Int_sum x ->
      failing
        (beyond_int
           (R.Call
              ( R.Name "sum"
              , [ R.Positional (R.call "abs" [ go x ])
                ; R.Named ("na.rm", R.Logical true)
                ] )))
        "rp_overflow"
    | Finite x ->
      let x = go x in
      failing
        (R.Binary (Either, R.call "is.infinite" [ x ], R.call "is.nan" [ x ]))
        "rp_not_finite"
    | Date_range x ->
      let x = go x in
      failing
        (R.Binary
           ( Either
           , R.Binary (Less, x, bound "0001-01-01")
           , R.Binary (Greater, x, bound "9999-12-31") ))
        "rp_date_range"
    | Parsed { text; value; expected } ->
      failing
        ~arguments:[ R.String (Prelude.expected expected) ]
        (R.Binary (Both, R.Not (missing (go text)), missing (go value)))
        "rp_unparsed"
    | Condition_present x -> failing (missing (go x)) "rp_missing"
    | Values_present x -> failing (missing (go x)) "rp_missing_value"
    | In_domain o ->
      failing
        ~arguments:[ R.String (Fact.violation_text o) ]
        (go (Fact.violation o))
        "rp_outside_domain"
    | In_match { call; inside } ->
      let x, every, r =
        match call.node with
        | Builtin (row, args) -> Option.get (Host.replacement row args)
        | _ -> invalid_arg "Dplyr.broken: a match belongs to a replacement"
      in
      let failure = snd (broken names inside.condition) in
      if Tables.replaces_in_polars
      then
        ( Polars.broken ~scalar:(polars_value names) condition
          |> Polars_in_r.expr ~span:call.span
        , failure )
      else (
        let fails value =
          let write _ =
            let c = Checks.map (read_groups names r) inside in
            let flag = fst (broken names c.condition) in
            Option.get (conjunction (List.map go c.rows @ [ flag ]))
          in
          over_groups names r value (Replacement.body r) write
        in
        let x = go x in
        let flag =
          if every
          then
            R.call
              "as.logical"
              [ R.call
                  "lapply"
                  [ all_matches x r
                  ; R.Function ([ "rp_found" ], any_of (fails found_group))
                  ]
              ]
          else (
            let around = around_match r in
            fails (fun i -> extracted x around (i + 1)))
        in
        flag, failure)
  ;;

  let flag names (c : Checks.t) =
    let go = expression Unchecked names in
    let broken, failure = broken names c.condition in
    let any rows = Option.to_list (Option.map any_of (conjunction rows)) in
    let flags =
      List.concat_map (fun rows -> any (List.map go rows)) c.groups
      @ any (List.map go c.rows @ [ broken ])
    in
    Option.get (conjunction flags), failure
  ;;

  type separator =
    { stored : C.expr -> C.expr
    ; rank : C.expr -> C.expr
    ; ranked : C.expr -> C.expr
    ; separate : C.expr -> C.expr
    ; windows : unit -> (string * C.expr) list
    }

  let separator names =
    let windows = ref [] in
    let store e =
      let name = Printf.sprintf ".window%d" (List.length !windows + 1) in
      windows := (name, e) :: !windows;
      C.remake e (Column name)
    in
    (* An ordered running total reads a column in Polars, not an expression. *)
    let stored (e : C.expr) =
      match e.node with
      | Window (Running { input = { node = Column _; _ }; _ }, _ :: _) -> e
      | Window (Running r, (_ :: _ as order)) ->
        C.remake
          e
          (Window
             ( Running
                 { average = r.average; input = store r.input; decision = r.decision }
             , order ))
      | _ -> e
    in
    let rec separate (e : C.expr) =
      match e.node with
      | Window ((Shift _ | Position | Running _), _ :: _) ->
        let e = stored (C.map (C.rewrite separate) e) in
        store e
      | _ -> e
    in
    let ranked (x : C.expr) =
      if C.shape x = Columnar && unsettled names x <> None
      then store (C.rewrite separate x)
      else x
    in
    let rec rank (e : C.expr) =
      let e =
        match e.node with
        | Call { inline; _ } when C.orders_enums inline -> C.unnamed inline
        | Lift (bound, body) when C.orders_enums body -> Dialect.lifted bound body
        | _ -> e
      in
      match e.node with
      | Reduce (r, decision, x) when C.shape x = Columnar ->
        let x = rank x in
        let x =
          match r with
          | Fold (Least | Greatest) -> ranked x
          | _ -> x
        in
        C.remake e (Reduce (r, decision, x))
      | Binary (((Less | Less_equal | Greater | Greater_equal) as op), a, b)
        when T.levels a.typ <> None ->
        let a = rank a
        and b = rank b in
        let a, b =
          if unsettled names a = None || unsettled names b = None
          then a, b
          else if C.shape a = Columnar
          then ranked a, b
          else a, ranked b
        in
        C.remake e (Binary (op, a, b))
      | Window (Rank, keys) ->
        let key (x, direction) = ranked (rank x), direction in
        C.remake e (Window (Rank, List.map key keys))
      | Window (Ranking r, order) ->
        let input = ranked (rank r.input) in
        C.remake
          e
          (Window (Ranking { ties = r.ties; input; decision = r.decision }, order))
      | _ -> C.map rank e
    in
    { stored
    ; rank
    ; ranked
    ; separate = C.rewrite separate
    ; windows = (fun () -> List.rev !windows)
    }
  ;;

  let separated names (s : C.stage) =
    let { stored; rank; ranked; separate; windows } = separator names in
    let inside (e : C.expr) =
      match e.node with
      | Window _ -> stored (C.map separate e)
      | _ -> separate e
    in
    let step : C.step =
      match s.step with
      | Mutate m -> Mutate { m with value = rank m.value }
      | Filter x -> Filter (rank x)
      | Arrange keys -> Arrange (List.map (fun (x, d) -> ranked (rank x), d) keys)
      | Validate checks -> Validate (List.map (fun (c, x) -> c, rank x) checks)
      | Summarize m ->
        Summarize { m with measures = List.map (fun (n, x) -> n, rank x) m.measures }
      | step -> step
    in
    let step : C.step =
      match step with
      | Mutate m -> Mutate { m with value = inside m.value }
      | Filter x -> Filter (separate x)
      | Arrange keys -> Arrange (List.map (fun (x, d) -> separate x, d) keys)
      | Validate checks -> Validate (List.map (fun (c, x) -> c, separate x) checks)
      | Summarize m ->
        Summarize { m with measures = List.map (fun (n, x) -> n, separate x) m.measures }
      | step -> step
    in
    windows (), { s with step }
  ;;

  let single_stage ~scalar names input (s : C.stage) =
    let orders = orders (step_expressions s.step) in
    let input = if orders = [] then input else Tables.with_orders input orders in
    let restored output =
      match s.step, List.filter_map Tables.order_name orders with
      | Summarize _, _ | _, [] -> output
      | _, added -> Tables.drop output added
    in
    let located e = R.Located (s.at, e) in
    let settled columns table =
      match
        List.filter_map
          (fun (name, value) ->
             Option.map (fun levels -> name, levels) (unsettled names value))
          columns
      with
      | [] -> table
      | columns -> Tables.settle columns table
    in
    let output =
      match s.step with
      | Assert_key _ | Assert_present _ | Assert_total _ | Assert_cutoff _ | Validate _ ->
        input
      | Pivot_wider
          { ids; names_from; values_from; levels; fill = filling; discovered = _ } ->
        let fill =
          Option.map
            (fun (f : C.fill) -> leveled f.cell.typ (scalar f.cell), f.beside_missing)
            filling
        in
        located
          (Tables.pivot_wider input ~ids ~key:names_from ~value:values_from ~levels ~fill)
        |> settled
             (Option.fold filling ~none:[] ~some:(fun (f : C.fill) ->
                List.map (fun level -> level, f.cell) levels))
      | Mutate { name; value; _ } when C.is_column name value -> input
      | Mutate
          { name
          ; value =
              { node =
                  Window
                    ( Running
                        { average; input = { node = Column column; _ } as x; decision }
                    , (_ :: _ as order) )
              ; _
              }
          ; by
          }
        when not Tables.nests_ordered_windows ->
        let order =
          match ordering order with
          | R.Column order -> order
          | _ -> invalid_arg "An order is a column in Polars"
        in
        let keeps = T.is_optional x.typ && C.decided decision = Keep in
        located (Tables.running input ~name ~column ~order ~by ~average ~keeps)
      | Expand grid -> located (Tables.expand input (domains names ~scalar grid))
      | Complete { grid; fill; everywhere } ->
        let fill =
          List.filter_map
            (fun (n, (x : C.expr)) ->
               if x.node = Absent
               then None
               else
                 Some
                   { filled = n
                   ; among = T.scale x.typ
                   ; masked = expression Unchecked names x
                   ; plain = leveled x.typ (scalar x)
                   })
            fill
        in
        located
          (Tables.complete
             input
             (domains names ~scalar grid)
             ~fill
             ~everywhere
             ~columns:(List.map fst grid.among))
      | Summarize { by; measures } ->
        let deferred = deferred_counts measures in
        let measure (n, x) =
          R.Named
            ( n
            , if List.mem n deferred
              then R.qualified "dplyr" "n" []
              else expression Unchecked names x )
        in
        let summarised =
          located (Tables.summarise input ~by (List.map measure measures))
          |> settled measures
        in
        (match deferred with
         | [] -> summarised
         | counts ->
           R.pipe
             summarised
             (located
                (R.Call
                   ( R.Name "mutate"
                   , List.map (fun n -> R.Named (n, double (R.Column n))) counts ))))
      | Mutate { name; value; _ }
        when R.unlocated (expression Unchecked names value) = R.Column name
             || (Tables.orders_text && relists name value) ->
        input |> settled [ name, value ]
      | Mutate { name; value; _ } ->
        R.pipe input (located (step Unchecked names s.step)) |> settled [ name, value ]
      | Sample { n; seed; by } ->
        located (Tables.sample input ~by ~n:(scalar n) ~seed:(scalar seed))
      | kind -> R.pipe input (located (step Unchecked names kind))
    in
    let tables = if Host.checked names then table_checks names input s.step else [] in
    restored output, tables
  ;;

  let with_windows ~scalar names input (s : C.stage) windows =
    List.fold_left
      (fun input (name, value) ->
         let step = C.Mutate { name; value; by = grouping s.step } in
         fst (single_stage ~scalar names input { s with step }))
      input
      windows
  ;;

  let conditions (s : C.stage) =
    let stops _ = false in
    let domains =
      match s.step with
      | Expand grid | Complete { grid; _ } -> Checks.domain_conditions ~stops grid
      | _ -> []
    in
    let each_row =
      match s.step with
      | Summarize _ -> false
      | _ -> true
    in
    List.concat_map (Checks.conditions ~each_row ~stops) (step_expressions s.step)
    @ domains
  ;;

  let verified ~scalar names input (s : C.stage) c =
    let windows, c =
      if Tables.nests_ordered_windows
      then [], c
      else (
        let { rank; separate; windows; _ } = separator names in
        let c = Checks.map (fun e -> separate (rank e)) c in
        windows (), c)
    in
    let condition, failure = flag names c in
    flagged
      (with_windows ~scalar names input s windows)
      ~by:(grouping s.step)
      condition
      failure
  ;;

  let stage ~scalar names input (s : C.stage) =
    let checks =
      if Host.checked names
      then List.map (verified ~scalar names input s) (conditions s)
      else []
    in
    if Tables.nests_ordered_windows
    then (
      let output, found = single_stage ~scalar names input s in
      output, checks @ found)
    else (
      let windows, step = separated names s in
      let input = with_windows ~scalar names input s windows in
      let output, found = single_stage ~scalar names input step in
      let output =
        match windows, s.step with
        | [], _ | _, Summarize _ -> output
        | _ -> Tables.drop output (List.map fst windows)
      in
      output, checks @ found)
  ;;

  let rec render ~scalar names (t : C.table) =
    let gathering = Host.checked names in
    let base, checks, sources =
      match t.source with
      | Read f | Load { file = f; _ } ->
        Tables.read f ~path:(file_path names f.location), [], []
      | Bound id ->
        let name = R.Name (Host.name names id) in
        name, [], if gathering then [ name ] else []
      | Join { left; right; on; kind; relationship; covered } ->
        let left_table, left_checks, left_sources = render ~scalar names left
        and right_table, right_checks, right_sources = render ~scalar names right in
        let unmatched rows other =
          check
            (R.pipe
               (R.qualified
                  "dplyr"
                  "anti_join"
                  [ R.Positional rows
                  ; R.Positional other
                  ; R.Named ("by", R.strings on)
                  ; R.Named ("na_matches", R.String "never")
                  ])
               (summarise
                  [ R.Named
                      ("c", R.Binary (Greater, R.qualified "dplyr" "n" [], R.Number "0"))
                  ]))
            (R.call
               "rp_unmatched"
               [ R.String (String.concat ", " on); R.String (C.join_name kind) ])
        in
        let coverage =
          if covered && gathering
          then (
            match kind with
            | Left -> [ unmatched left_table right_table ]
            | Right -> [ unmatched right_table left_table ]
            | _ -> [ unmatched left_table right_table; unmatched right_table left_table ])
          else []
        in
        let cardinality =
          match relationship with
          | Some r when gathering ->
            let repeated_matches rows other =
              repeated
                (R.qualified
                   "dplyr"
                   "semi_join"
                   [ R.Positional rows
                   ; R.Positional other
                   ; R.Named ("by", R.strings on)
                   ; R.Named ("na_matches", R.String "never")
                   ])
                on
                (R.call
                   "rp_repeated_matches"
                   [ R.String (String.concat ", " on); R.String (C.relationship_name r) ])
            in
            (match r with
             | One_to_one ->
               [ repeated_matches right_table left_table
               ; repeated_matches left_table right_table
               ]
             | Many_to_one -> [ repeated_matches right_table left_table ]
             | One_to_many -> [ repeated_matches left_table right_table ]
             | Many_to_many -> [])
          | Some _ | None -> []
        in
        let columns =
          C.names left
          @
          match kind with
          | Semi | Anti -> []
          | _ -> List.filter (fun n -> not (List.mem n on)) (C.names right)
        in
        ( Tables.join left_table right_table ~on ~kind ~relationship ~columns
        , left_checks @ right_checks @ coverage @ cardinality
        , left_sources @ right_sources )
      | Rows columns ->
        let column (c : C.literal_column) =
          { name = c.column
          ; levels = T.scale c.holds
          ; values =
              (match c.cells with
               | [] -> empty c.holds
               | cells -> R.call "c" (List.map scalar cells))
          }
        in
        Tables.rows (List.map column columns), [], []
      | Bind_rows tables ->
        let rendered = List.map (render ~scalar names) tables in
        ( Tables.bind_rows (List.map (fun (table, _, _) -> table) rendered)
        , List.concat_map (fun (_, checks, _) -> checks) rendered
        , List.concat_map (fun (_, _, sources) -> sources) rendered )
    in
    let output, checks =
      List.fold_left
        (fun (input, checks) s ->
           let output, found = stage ~scalar names input s in
           output, checks @ found)
        (base, checks)
        (C.stages t)
    in
    output, checks, sources
  ;;

  let table ~scalar names t =
    match render ~scalar names (Dialect.table ~checked:(Host.checked names) t) with
    | output, [], [] -> output
    | output, checks, sources ->
      R.call "rp_checks" [ output; R.call "list" checks; R.call "list" sources ]
  ;;

  let tibble ~scalar names t =
    let table = table ~scalar names t in
    R.call
      "as_tibble"
      [ (if Host.checked names then R.call "rp_collect" [ table; R.strings [] ] else table)
      ]
  ;;

  let write ~scalar names t ~path =
    let ints = integer_columns t in
    let path = file_path names path in
    if Host.checked names
    then R.call "rp_write" [ table ~scalar names t; path; R.strings ints ]
    else Tables.write (table ~scalar names t) ~path ~ints
  ;;
end

let read_time text =
  clock
    (R.qualified
       "lubridate"
       "fast_strptime"
       [ R.Positional text
       ; R.Positional (R.strings [ "%H:%M:%OS"; "%H:%M" ])
       ; R.Named ("lt", R.Logical false)
       ])
;;

let arrow_type t =
  R.qualified
    "arrow"
    (match T.scalar t with
     | Int -> "int64"
     | Float -> "float64"
     | Bool -> "boolean"
     | Date -> "date32"
     | Time | _ -> "utf8")
    []
;;

(* Combinations written as joins, for a table named [rows]. *)
let missing_matches = R.Named ("na_matches", R.String "na")

let combinations ~rows (grid : grid) =
  let read names =
    let selected =
      R.pipe (R.Name rows_name) (R.call "select" [ all_of (grid.within @ names) ])
    in
    let present =
      if grid.present
      then R.pipe selected (R.qualified "tidyr" "drop_na" [])
      else selected
    in
    R.pipe present (R.call "distinct" [])
  in
  let supplied column = R.pipe (rows [ column ]) (R.call "distinct" []) in
  let cross other = R.Call (R.Name "cross_join", [ R.Positional other ]) in
  let combine input other =
    if grid.within = []
    then R.pipe input (cross other)
    else
      R.pipe
        input
        (R.Call
           ( R.Name "inner_join"
           , [ R.Positional other
             ; R.Named ("by", R.strings grid.within)
             ; missing_matches
             ; R.Named ("relationship", R.String "many-to-many")
             ] ))
  in
  let join input = function
    | Observed names -> combine input (read names)
    | Observed_levels name -> combine input (read [ name ])
    | Computed (_, other) -> combine input other
    | Supplied column -> R.pipe input (cross (supplied column))
  in
  match grid.domains with
  | Computed (_, other) :: rest when grid.within = [] -> List.fold_left join other rest
  | Observed names :: rest -> List.fold_left join (read names) rest
  | Observed_levels name :: rest -> List.fold_left join (read [ name ]) rest
  | Supplied column :: rest when grid.within = [] ->
    List.fold_left join (supplied column) rest
  | domains -> List.fold_left join (read []) domains
;;

let grid_names (grid : grid) =
  grid.within
  @ List.concat_map
      (function
        | Observed names -> names
        | Observed_levels name -> [ name ]
        | Supplied { name; _ } | Computed (name, _) -> [ name ])
      grid.domains
;;

let of_rows input body = R.pipe input (R.Call (R.Function ([ rows_name ], body), []))
let expand ~rows input grid = of_rows input (combinations ~rows grid)

let complete ~rows ~bind_rows ~settle input grid ~fill ~everywhere =
  let filling cell fill input =
    match fill with
    | [] -> input
    | _ ->
      R.pipe
        input
        (R.Call (R.Name "mutate", List.map (fun f -> R.Named (f.filled, cell f)) fill))
      |> settle
           (List.filter_map
              (fun f -> Option.map (fun levels -> f.filled, levels) f.among)
              fill)
  in
  let absent =
    R.pipe
      (combinations ~rows grid)
      (R.Call
         ( R.Name "anti_join"
         , [ R.Positional (R.Name rows_name)
           ; R.Named ("by", R.strings (grid_names grid))
           ; missing_matches
           ] ))
  in
  let fresh = if everywhere then absent else filling (fun f -> f.masked) fill absent in
  of_rows input (bind_rows [ R.Name rows_name; fresh ])
  |> filling
       (fun f -> R.call "coalesce" [ R.Column f.filled; f.masked ])
       (if everywhere then fill else [])
;;

module Tibbles = struct
  let order_by order =
    let place =
      R.Call
        ( R.Name "order"
        , List.map (fun (n, _) -> R.Positional (R.Column n)) order
          @ [ R.Named
                ( "decreasing"
                , R.call "c" (List.map (fun (_, d) -> R.Logical (d = C.Descending)) order)
                )
            ; R.Named ("method", R.String "radix")
            ] )
    in
    R.call "order" [ place ]
  ;;

  let with_orders input _ = input

  let running _ ~name:_ ~column:_ ~order:_ ~by:_ ~average:_ ~keeps:_ =
    invalid_arg "dplyr orders a running total itself"
  ;;

  let order_name _ = None
  let nests_ordered_windows = true

  let sample input ~by ~n ~seed =
    let sorted =
      R.pipe
        input
        (R.call
           "arrange"
           [ R.qualified
               "dplyr"
               "across"
               [ R.Positional (R.qualified "dplyr" "everything" []) ]
           ])
    in
    let within = if by = [] then [] else [ R.Named ("by", all_of by) ] in
    let drawn =
      R.pipe sorted (R.qualified "dplyr" "slice_sample" (R.Named ("n", n) :: within))
    in
    R.qualified "withr" "with_seed" [ R.Positional seed; R.Positional drawn ]
  ;;

  let drop table names = R.pipe table (R.call "select" [ R.Negate (all_of names) ])
  let adapters = Adapters.dplyr
  let inline_helpers = false
  let dialect = Regex.Icu
  let integer_text = integer_text
  let float_text v = R.call "rp_float" [ v ]

  let read (f : Ground.t C.file) ~path =
    let path = R.Positional path in
    let scan =
      match f.format with
      | Parquet ->
        R.qualified
          "arrow"
          "read_parquet"
          [ path
          ; R.Named
              ("col_select", R.call "c" (List.map (fun (n, _) -> R.Column n) f.columns))
          ; R.Named ("as_data_frame", R.Logical false)
          ]
      | Csv | Tsv ->
        R.qualified
          "arrow"
          (if f.format = Tsv then "read_tsv_arrow" else "read_csv_arrow")
          [ path
          ; R.Named
              ( "schema"
              , R.qualified
                  "arrow"
                  "schema"
                  (List.map (fun (n, t) -> R.Named (n, arrow_type t)) f.columns) )
          ; R.Named ("skip", R.Number "1")
          ; R.Named ("na", R.String "")
          ; R.Named ("skip_empty_rows", R.Logical false)
          ; R.Named ("as_data_frame", R.Logical false)
          ]
    in
    let conversion (n, t) =
      let column = R.Column n in
      match T.scalar t with
      | Int -> Some (R.Named (n, double column))
      | Float -> Some (R.Named (n, if_else (R.call "is.nan" [ column ]) R.Na column))
      | String when f.format = Parquet ->
        Some (R.Named (n, R.call "as.character" [ column ]))
      | _ -> None
    in
    let converted =
      match List.filter_map conversion f.columns with
      | [] -> scan
      | conversions -> R.pipe scan (R.Call (R.Name "mutate", conversions))
    in
    let collected = R.pipe converted (R.call "collect" []) in
    let times =
      if f.format = Parquet
      then []
      else List.filter (fun (_, t) -> T.scalar t = T.Time) f.columns
    in
    if times = []
    then collected
    else
      R.pipe
        collected
        (R.Call
           ( R.Name "mutate"
           , List.map (fun (n, _) -> R.Named (n, read_time (R.Column n))) times ))
  ;;

  let write table ~path ~ints =
    let written =
      match ints with
      | [] -> table
      | _ ->
        R.pipe
          (R.pipe table (R.qualified "arrow" "arrow_table" []))
          (R.Call
             ( R.Name "mutate"
             , List.map
                 (fun n ->
                    R.Named
                      (n, R.call "cast" [ R.Column n; R.qualified "arrow" "int64" [] ]))
                 ints ))
    in
    R.pipe written (R.qualified "arrow" "write_parquet" [ R.Positional path ])
  ;;

  let replaces_in_polars = false
  let choose c a b = R.If (c, a, b)
  let product = product
  let range = R_range.range
  let places = range (R.Number "1") (R.qualified "dplyr" "n" [])
  let time_extreme = clock

  let rows_keep_missing : Prelude.reduction -> bool = function
    | Fold (Add | Least | Greatest) | Defined { r = { across_rows = Some _; _ }; _ } ->
      true
    | _ -> false
  ;;

  let across_row ({ reduction = r; input; policy; _ } as plan : Dialect.reduction) values =
    let columns = R.call "cbind" values in
    let dropping =
      if T.is_optional input.typ && policy <> Keep
      then [ R.Named ("na.rm", R.Logical true) ]
      else []
    in
    let over name x = R.Call (R.Name name, R.Positional x :: dropping) in
    let extreme name =
      let value =
        R.Call (R.Name name, List.map (fun x -> R.Positional x) values @ dropping)
      in
      match T.scalar input.typ with
      | Time -> clock value
      | _ -> value
    in
    match r with
    | Fold Add -> over "rowSums" columns
    | Defined { exact = Within_range; r = { across_rows = Some name; _ }; _ }
      when not (Host.integer input) ->
      let raised = R.call "pmax" [ over name columns; extreme "pmin" ] in
      R.call "pmin" [ raised; extreme "pmax" ]
    | Defined { r = { across_rows = Some name; _ }; _ } -> over name columns
    | Fold Least -> extreme "pmin"
    | Fold Greatest -> extreme "pmax"
    | _ ->
      let value = reduction ~choose Unchecked plan (R.Name "x") in
      R.call "apply" [ columns; R.Number "1"; R.Function ([ "x" ], value) ]
  ;;

  let exactly = natively
  let captured_date = Fun.id

  let distinct x ~drop_missing =
    let values = if drop_missing then R.Index (x, R.Not (R.call "is.na" [ x ])) else x in
    R.call "length" [ R.call "unique" [ values ] ]
  ;;

  let choose_dates ~scalar c a b = if scalar then choose c a b else if_else c a b
  let orders_text = false

  let named ~ordered ~total:_ levels x =
    let names = R.strings (List.map fst levels)
    and stored = R.call "c" (List.map snd levels) in
    R.Call
      ( R.Name "factor"
      , [ R.Positional x; R.Named ("levels", stored) ]
        @ (if stored = names then [] else [ R.Named ("labels", names) ])
        @ if ordered then [ R.Named ("ordered", R.Logical true) ] else [] )
  ;;

  let leveled { T.names; ordered } value =
    R.Call
      ( R.Name "factor"
      , [ R.Positional value; R.Named ("levels", R.strings names) ]
        @ if ordered then [ R.Named ("ordered", R.Logical true) ] else [] )
  ;;

  let settle _ table = table

  let held { levels; values; _ } =
    Option.fold levels ~none:values ~some:(fun levels -> leveled levels values)
  ;;

  let builtin _ _ = None
  let template (native : Function.native) = native.r
  let add_months = add_months
  let add_days = add_days
  let summarise input ~by measures = R.pipe input (summarise (measures @ by_columns by))

  let computed input ~by name holds values render =
    let result =
      match C.computed_domain values with
      | Some (Domain_range (first, last)) ->
        let first = render first
        and last = render last in
        R.If
          ( R.Binary (Less_equal, first, last)
          , double (R.Binary (Range, first, last))
          , R.call "numeric" [] )
      | Some (Domain_items items) -> R.call "c" (List.map render items)
      | None -> invalid_arg "A computed domain is a range or list"
    in
    let result =
      if by <> []
      then result
      else
        R.If
          ( R.Binary (Greater, R.qualified "dplyr" "n" [], R.Number "0")
          , result
          , R.Index
              ( Option.fold (T.scale holds) ~none:Fun.id ~some:leveled (missing holds)
              , R.Number "0" ) )
    in
    R.pipe input (R.qualified "dplyr" "reframe" (R.Named (name, result) :: by_columns by))
  ;;

  let join left right ~on ~kind ~relationship ~columns:_ =
    R.Call
      ( R.Name (C.join_name kind ^ "_join")
      , [ R.Positional left
        ; R.Positional right
        ; R.Named ("by", R.strings on)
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
  ;;

  let rows columns =
    let cells = List.map (fun c -> R.Named (c.name, held c)) columns in
    R.qualified "dplyr" "as_tibble" [ R.Positional (R.Call (R.Name "list", cells)) ]
  ;;

  let bind_rows tables =
    R.qualified "dplyr" "bind_rows" (List.map (fun t -> R.Positional t) tables)
  ;;

  (* tidyr takes a domain's name for its own argument, and R matches [data] from any
     prefix. *)
  let taken (grid : grid) =
    let argument name =
      String.starts_with ~prefix:name "data"
      || List.mem name [ "fill"; "explicit"; ".name_repair" ]
    in
    List.exists
      (function
        | Observed [ name ] -> grid.present && argument name
        | Observed _ | Observed_levels _ -> false
        | Computed _ -> true
        | Supplied { name; _ } -> argument name)
      grid.domains
  ;;

  (* tidyr evaluates a domain among the table's columns. *)
  let native verb input (grid : grid) options =
    let holds name = R.Not (R.call "is.na" [ R.Column name ]) in
    let nesting names =
      let nested =
        R.qualified
          "tidyr"
          "nesting"
          (List.map (fun n -> R.Positional (R.Column n)) names)
      in
      R.Positional
        (if grid.present
         then R.qualified "tidyr" "drop_na" [ R.Positional nested ]
         else nested)
    in
    let domain = function
      | Observed [ name ] when grid.present ->
        R.Named (name, R.Index (R.Column name, holds name))
      | Observed [ name ] -> R.Positional (R.Column name)
      | Observed names -> nesting names
      | Observed_levels name -> nesting [ name ]
      | Supplied column -> R.Named (column.name, held column)
      | Computed _ -> assert false
    in
    let combined input =
      R.pipe input (R.qualified "tidyr" verb (List.map domain grid.domains @ options))
    in
    if grid.within = []
    then combined input
    else
      R.pipe
        (combined
           (R.pipe input (R.call "group_by" (List.map (fun n -> R.Column n) grid.within))))
        (R.call "ungroup" [])
  ;;

  let expand input (grid : grid) =
    if grid.masks || taken grid
    then expand ~rows input grid
    else
      native
        "expand"
        (if grid.present && grid.within <> []
         then
           R.pipe
             input
             (R.qualified
                "tidyr"
                "drop_na"
                (List.map (fun n -> R.Positional (R.Column n)) grid.within))
         else input)
        grid
        []
  ;;

  let complete input (grid : grid) ~fill ~everywhere ~columns =
    if grid.masks || taken grid || (grid.present && grid.within <> [])
    then complete ~rows ~bind_rows ~settle input grid ~fill ~everywhere
    else (
      let fill =
        match fill with
        | [] -> []
        | _ ->
          [ R.Named
              ( "fill"
              , R.Call
                  (R.Name "list", List.map (fun f -> R.Named (f.filled, f.plain)) fill) )
          ; R.Named ("explicit", R.Logical everywhere)
          ]
      in
      R.pipe (native "complete" input grid fill) (R.call "select" [ all_of columns ]))
  ;;

  let pivot_wider input ~ids ~key ~value ~levels ~fill =
    R.pipe
      (R.pipe
         input
         (R.Call
            ( R.Name "mutate"
            , [ R.Named
                  ( key
                  , R.Call
                      ( R.Name "factor"
                      , [ R.Positional (R.Column key)
                        ; R.Named ("levels", R.strings levels)
                        ] ) )
              ] )))
      (R.qualified
         "tidyr"
         "pivot_wider"
         ([ R.Named ("id_cols", all_of ids)
          ; R.Named ("names_from", all_of [ key ])
          ; R.Named ("values_from", all_of [ value ])
          ; R.Named ("names_expand", R.Logical true)
          ]
          @ Option.to_list
              (Option.map (fun (cell, _) -> R.Named ("values_fill", cell)) fill)))
  ;;
end

let pl name = R.Dollar (R.Namespaced ("polars", "pl"), name)
let meth e name arguments = R.Call (R.Dollar (e, name), arguments)

let descending order =
  R.call "c" (List.map (fun (_, d) -> R.Logical (d = C.Descending)) order)
;;

let polars_enum levels = R.Call (pl "Enum", [ R.Positional (R.strings levels) ])

let polars_type t =
  match T.scalar t with
  | _ when T.levels t <> None -> polars_enum (Option.get (T.levels t))
  | Int | Float -> pl "Float64"
  | Bool -> pl "Boolean"
  | Date -> pl "Date"
  | Time -> pl "Time"
  | _ -> pl "String"
;;

module Tidypolars = struct
  let order_column order =
    ".order_"
    ^ String.concat
        "_"
        (List.map (fun (n, d) -> if d = C.Descending then "desc_" ^ n else n) order)
  ;;

  let order_by order = R.Column (order_column order)
  let order_name order = Some (order_column order)
  let nests_ordered_windows = false

  let sample input ~by ~n ~seed =
    let named name arguments = R.Call (pl name, arguments) in
    let drawn = ".drawn" in
    let column = named "col" [ R.Positional (R.String drawn) ] in
    let places = named "int_range" [ R.Positional (named "len" []) ] in
    let chosen =
      match by with
      | [] -> R.Binary (Less, column, n)
      | _ ->
        let place = meth column "rank" [ R.Positional (R.String "ordinal") ] in
        let within = List.map (fun name -> R.Positional (R.String name)) by in
        R.Binary (Less_equal, meth place "over" within, n)
    in
    let sorted =
      meth
        (R.qualified "polars" "as_polars_lf" [ R.Positional input ])
        "sort"
        [ R.Positional (named "all" []) ]
    in
    let shuffled = meth places "shuffle" [ R.Named ("seed", seed) ] in
    let placed = meth sorted "with_columns" [ R.Named (drawn, shuffled) ] in
    meth
      (meth placed "filter" [ R.Positional chosen ])
      "drop"
      [ R.Positional (R.String drawn) ]
  ;;

  let frame e = R.qualified "polars" "as_polars_lf" [ R.Positional e ]

  let drop table names =
    meth (frame table) "drop" (List.map (fun n -> R.Positional (R.String n)) names)
  ;;

  let with_orders input orders =
    let place order =
      let rows = R.Call (pl "int_range", [ R.Positional (R.Call (pl "len", [])) ]) in
      let sorted =
        meth
          rows
          "sort_by"
          (List.map (fun (n, _) -> R.Positional (R.String n)) order
           @ [ R.Named ("descending", descending order)
             ; R.Named ("nulls_last", R.Logical true)
             ])
      in
      R.Named (order_column order, meth sorted "arg_sort" [])
    in
    meth (frame input) "with_columns" (List.map place orders)
  ;;

  let running input ~name ~column ~order ~by ~average ~keeps =
    let x = R.Call (pl "col", [ R.Positional (R.String column) ]) in
    let total = meth x "cum_sum" [] in
    let value =
      if average
      then
        meth
          (R.Binary (Divide, total, meth x "cum_count" []))
          "clip"
          [ R.Positional (meth x "cum_min" []); R.Positional (meth x "cum_max" []) ]
      else total
    in
    let value =
      if keeps
      then
        meth
          (meth
             (R.Call
                (pl "when", [ R.Positional (meth (meth x "is_null" []) "cum_max" []) ]))
             "then"
             [ R.Positional R.Na ])
          "otherwise"
          [ R.Positional value ]
      else value
    in
    let placed =
      meth
        value
        "over"
        ((match by with
          | [] -> [ R.Positional (R.Call (pl "lit", [ R.Positional (R.Number "1") ])) ]
          | _ -> List.map (fun n -> R.Positional (R.String n)) by)
         @ [ R.Named ("order_by", R.String order) ])
    in
    meth (frame input) "with_columns" [ R.Named (name, placed) ]
  ;;

  let replaces_in_polars = true
  let adapters = Adapters.dplyr ^ Adapters.tidypolars
  let inline_helpers = true
  let dialect = Regex.Rust

  let rewritten f text (pattern, replacement) =
    R.qualified
      "stringr"
      f
      (R.Positional text
       :: List.map
            (fun s -> R.Positional (R.String s))
            (pattern :: Option.to_list replacement))
  ;;

  let integer_text v =
    rewritten "str_remove" (R.call "as.character" [ v ]) ({|\.0$|}, None)
  ;;

  let float_text v =
    List.fold_left
      (rewritten "str_replace")
      (R.call "as.character" [ v ])
      [ {|e-(\d)$|}, Some "e-0${1}"
      ; {|^(-?)0\.0000(\d)$|}, Some "${1}${2}e-05"
      ; {|^(-?)0\.0000(\d)(\d+)$|}, Some "${1}${2}.${3}e-05"
      ]
  ;;

  let read (f : Ground.t C.file) ~path =
    let schema = List.map (fun (n, t) -> R.Named (n, polars_type t)) f.columns in
    let scan =
      match f.format with
      | Parquet ->
        meth
          (meth
             (R.Call (pl "scan_parquet", [ R.Positional path ]))
             "select"
             [ R.Positional (R.strings (List.map fst f.columns)) ])
          "cast"
          schema
      | Csv | Tsv ->
        R.Call
          ( pl "scan_csv"
          , [ R.Positional path
            ; R.Named ("schema", R.Call (R.Name "list", schema))
            ; R.Named ("has_header", R.Logical false)
            ; R.Named ("skip_rows", R.Number "1L")
            ]
            @ (if f.format = Tsv then [ R.Named ("separator", R.String "\t") ] else [])
            @ [ R.Named ("null_values", R.String "") ] )
    in
    if List.exists (fun (_, t) -> List.mem (T.scalar t) [ T.Int; Float ]) f.columns
    then
      meth
        scan
        "with_columns"
        [ R.Positional
            (meth
               (R.Call (R.Dollar (R.Namespaced ("polars", "cs"), "float"), []))
               "fill_nan"
               [ R.Positional R.Na ])
        ]
    else scan
  ;;

  let write table ~path ~ints =
    let frame = R.qualified "polars" "as_polars_lf" [ R.Positional table ] in
    let frame =
      match ints with
      | [] -> frame
      | _ ->
        meth
          frame
          "with_columns"
          [ R.Positional
              (meth
                 (R.Call (pl "col", [ R.Positional (R.strings ints) ]))
                 "cast"
                 [ R.Positional (pl "Int64") ])
          ]
    in
    meth frame "sink_parquet" [ R.Positional path ]
  ;;

  let choose = if_else
  let distinct = n_distinct
  let product x = R.call "rp_product" [ x ]
  let rows_keep_missing _ = false

  let across_row ({ reduction = r; drop_missing; _ } : Dialect.reduction) values =
    let name =
      match r with
      | Distinct when not drop_missing -> "rp_row_n_distinct_or_missing"
      | _ -> "rp_row_" ^ Prelude.reduction_name r
    in
    R.call name values
  ;;

  let range first last = R.call "rp_range" [ first; last ]
  let places = R.call "row_number" []

  (* A Date from outside the table stays an R value, which tidypolars cannot
     combine with a column. coalesce makes it a column expression. *)
  let captured_date value = R.qualified "dplyr" "coalesce" [ R.Positional value ]
  let time_extreme = Fun.id

  let exactly (exact : Definition.exact) aggregate x =
    let least = over_present x (R.Name "min") in
    match exact with
    | Within_range ->
      let greatest = over_present x (R.Name "max") in
      if_else (R.Binary (Equal, greatest, least)) least (aggregate x)
    | From_least -> aggregate (R.Binary (Subtract, x, least))
    | As_given -> aggregate x
  ;;

  let choose_dates ~scalar:_ c a b =
    R.qualified
      "dplyr"
      "case_when"
      [ R.Positional (R.Binary (Tilde, c, a)); R.Named (".default", b) ]
  ;;

  let orders_text = true

  let named ~ordered:_ ~total levels x =
    let case (tag, stored) =
      R.Positional (R.Binary (Tilde, R.Binary (Equal, x, stored), R.String tag))
    in
    let cases =
      if List.for_all (fun (tag, stored) -> stored = R.String tag) levels
      then
        [ R.Positional
            (R.Binary (Tilde, R.Binary (In_set, x, R.call "c" (List.map snd levels)), x))
        ]
      else List.map case levels
    in
    if total && List.for_all (fun (tag, stored) -> stored = R.String tag) levels
    then x
    else R.qualified "dplyr" "case_when" (cases @ [ R.Named (".default", missing_text) ])
  ;;

  let leveled _ value = value

  let settle columns table =
    match columns with
    | [] -> table
    | _ ->
      let cast (name, levels) =
        let column = R.Call (pl "col", [ R.Positional (R.String name) ]) in
        R.Positional (meth column "cast" [ R.Positional (polars_enum levels.T.names) ])
      in
      meth (frame table) "with_columns" (List.map cast columns)
  ;;

  let builtin (row : Prelude.row) args =
    match row, args with
    | Round_digits, [ x; digits ] -> Some (R.call "round" [ x; digits ])
    | Pmin, [ a; b ] -> Some (if_else (R.Binary (Less_equal, a, b)) a b)
    | Pmax, [ a; b ] -> Some (if_else (R.Binary (Greater_equal, a, b)) a b)
    | _ -> None
  ;;

  let template (native : Function.native) = native.tidypolars

  let join left right ~on ~kind ~relationship:_ ~columns =
    let probe, build, (kind : C.join_kind) =
      match (kind : C.join_kind) with
      | Right -> right, left, Left
      | _ -> left, right, kind
    in
    let frame e = R.qualified "polars" "as_polars_lf" [ R.Positional e ] in
    let joined =
      meth
        (frame probe)
        "join"
        ([ R.Positional (frame build)
         ; R.Named ("on", R.strings on)
         ; R.Named ("how", R.String (C.join_name kind))
         ; R.Named
             ( "maintain_order"
             , R.String
                 (match kind with
                  | Full -> "left_right"
                  | _ -> "left") )
         ]
         @ [ R.Named ("nulls_equal", R.Logical false)
           ; R.Named ("coalesce", R.Logical true)
           ])
    in
    meth joined "select" [ R.Positional (R.strings columns) ]
  ;;

  let summarise input ~by measures =
    match by with
    | [] -> R.pipe input (summarise measures)
    | _ ->
      R.pipe
        (R.pipe
           (R.pipe
              input
              (R.Call
                 ( R.Name "group_by"
                 , [ R.Positional (all_of by)
                   ; R.Named ("maintain_order", R.Logical true)
                   ] )))
           (summarise measures))
        (R.call "ungroup" [])
  ;;

  let computed input ~by name holds values render =
    let rec fresh n = if List.mem n by || n = name then fresh (n ^ "_") else n in
    let column n = R.Call (pl "col", [ R.Positional (R.String n) ]) in
    let fields, build =
      match C.computed_domain values with
      | Some (Domain_range (first, last)) ->
        ( [ first; last ]
        , (function
            | [ a; b ] ->
              R.Call
                ( pl "int_ranges"
                , [ R.Positional a; R.Positional (R.Binary (Add, b, R.Number "1")) ] )
            | _ -> assert false) )
      | Some (Domain_items items) ->
        items, fun xs -> R.Call (pl "concat_list", List.map (fun x -> R.Positional x) xs)
      | None -> invalid_arg "A computed domain is a range or list"
    in
    let names = List.mapi (fun i _ -> fresh (".domain" ^ string_of_int i)) fields in
    let measures = List.map2 (fun n x -> R.Named (n, render x)) names fields in
    let count = fresh ".rows" in
    let summary =
      if by <> []
      then summarise input ~by measures
      else
        R.pipe
          (summarise input ~by (R.Named (count, R.qualified "dplyr" "n" []) :: measures))
          (R.call "filter" [ R.Binary (Greater, R.Name count, R.Number "0") ])
    in
    let keys = List.map (fun n -> R.Positional (column n)) by in
    let selected =
      meth
        (frame summary)
        "select"
        (keys @ [ R.Named (name, build (List.map column names)) ])
    in
    let expanded = meth selected "explode" [ R.Positional (R.String name) ] in
    meth
      expanded
      "with_columns"
      [ R.Named (name, meth (column name) "cast" [ R.Positional (polars_type holds) ]) ]
  ;;

  let add_days x n = R.Binary (Add, x, lubridate "ddays" [ n ])

  let add_months x n =
    let total =
      R.Binary
        ( Add
        , R.Binary
            ( Subtract
            , R.Binary
                ( Add
                , R.Binary (Multiply, lubridate "year" [ x ], R.Number "12")
                , lubridate "month" [ x ] )
            , R.Number "1" )
        , n )
    in
    let months_left = R.Binary (Modulo, total, R.Number "12") in
    let year =
      R.Binary (Divide, R.Binary (Subtract, total, months_left), R.Number "12")
    in
    let month = R.Binary (Add, months_left, R.Number "1") in
    let limit =
      lubridate "days_in_month" [ lubridate "make_date" [ year; month; R.Number "1" ] ]
    in
    let day = lubridate "day" [ x ] in
    lubridate
      "make_date"
      [ year; month; if_else (R.Binary (Greater, day, limit)) limit day ]
  ;;

  let rows columns =
    let cells = List.map (fun c -> R.Named (c.name, c.values)) columns in
    frame
      (R.qualified "dplyr" "as_tibble" [ R.Positional (R.Call (R.Name "list", cells)) ])
    |> settle
         (List.filter_map
            (fun c -> Option.map (fun levels -> c.name, levels) c.levels)
            columns)
  ;;

  let bind_rows tables =
    R.qualified
      "tidypolars"
      "bind_rows_polars"
      (List.map (fun t -> R.Positional t) tables)
  ;;

  let expand input grid = expand ~rows input grid

  let complete input grid ~fill ~everywhere ~columns:_ =
    complete ~rows ~bind_rows ~settle input grid ~fill ~everywhere
  ;;

  let pivot_wider input ~ids ~key ~value ~levels ~fill =
    (* Polars reads bare text as a column. *)
    let literal (cell, boxed) = R.Call (pl "lit", [ R.Positional cell ]), boxed in
    let fill = Option.map literal fill in
    let column name = R.Call (pl "col", [ R.Positional name ]) in
    let frame = R.qualified "polars" "as_polars_lf" [ R.Positional input ] in
    (* Polars gives an empty table no pivoted columns when a pivot has no index. *)
    let whole = ".row" in
    let pivoted frame =
      let frame =
        if ids = []
        then
          meth
            frame
            "with_columns"
            [ R.Named (whole, R.Call (pl "lit", [ R.Positional (R.Number "0") ])) ]
        else frame
      in
      let wide =
        meth
          frame
          "pivot"
          [ R.Named ("on", R.String key)
          ; R.Named ("on_columns", R.strings levels)
          ; R.Named ("index", R.strings (if ids = [] then [ whole ] else ids))
          ; R.Named ("values", R.String value)
          ]
      in
      if ids = [] then meth wide "drop" [ R.Positional (R.String whole) ] else wide
    in
    match fill with
    | None -> pivoted frame
    | Some (cell, false) ->
      meth
        (pivoted frame)
        "with_columns"
        [ R.Positional
            (meth (column (R.strings levels)) "fill_null" [ R.Positional cell ])
        ]
    | Some (cell, true) ->
      (* A cell holding None is a present struct, so only absent cells are null. *)
      let boxed =
        R.Call (pl "struct", [ R.Positional (R.String value) ])
        |> fun e -> meth e "alias" [ R.Positional (R.String value) ]
      in
      let opened level =
        let c = column (R.String level) in
        let present =
          meth
            (R.Call (pl "when", [ R.Positional (meth c "is_null" []) ]))
            "then"
            [ R.Positional cell ]
        in
        R.Named
          ( level
          , meth
              present
              "otherwise"
              [ R.Positional
                  (meth
                     (R.Dollar (c, "struct"))
                     "field"
                     [ R.Positional (R.String value) ])
              ] )
      in
      meth
        (pivoted (meth frame "with_columns" [ R.Positional boxed ]))
        "with_columns"
        (List.map opened levels)
  ;;
end
