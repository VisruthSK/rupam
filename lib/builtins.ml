open Syntax
module T = Types
module C = TransformIR
open Terms

type context =
  { level : int
  ; in_table : bool
  ; ledger : Requirement.ledger
  ; empty : T.presence_var
  ; expr : Syntax.expr -> C.expr
  ; lambda : Syntax.span -> string list -> Syntax.expr -> T.t list -> C.expr
  ; constant : C.expr -> C.constant option
  }

let fail = Scope.fail
let elementwise (param : T.t) = T.shape_now param.shape = Some Scalar

let signature level (row : Prelude.row) =
  let number () = T.fresh ~kind:Number level in
  let int = T.single Int
  and float = T.single Float
  and bool = T.single Bool
  and string = T.single String
  and date = T.single Date in
  let arrow args result = T.single (Arrow (args, result)) in
  match row with
  | Abs ->
    let a = number () in
    [ a ], a
  | Sign -> [ number () ], int
  | Sqrt | Exp | Log | Log2 | Log10 | Floor | Ceiling | Trunc | Round -> [ float ], float
  | Round_digits -> [ float; int ], float
  | Pmin | Pmax ->
    let a = number () in
    [ a; a ], a
  | Present | Absent -> [ T.optional (T.fresh_element level) ], bool
  | Length -> [ string ], int
  | Lower | Upper | Trim -> [ string ], string
  | Starts | Ends -> [ string; string ], bool
  | Detect -> [ string; T.single Regex ], bool
  | Absolute -> [ T.single Path ], string
  | Year_of | Month_of | Day_of | Wday | Yday -> [ date ], int
  | Hour_of | Minute_of | Second_of -> [ T.single Time ], int
  | Floor_year | Floor_month | Floor_week -> [ date ], date
  | Days -> [ int ], T.single Duration
  | Months | Years -> [ int ], T.single Period
  | Parse_date -> [ string; string ], date
  | Parse_date_or_none -> [ string; string ], T.optional date
  | Size -> [ T.vector (T.fresh_element level) ], int
  | Reverse | Sorted | Deduplicate ->
    let a = T.vector (T.fresh_element level) in
    [ a ], a
  | Map_each ->
    let a = T.fresh_element level
    and b = T.fresh_element level in
    [ T.vector a; arrow [ a ] b ], T.vector b
  | Retain ->
    let a = T.fresh_element level in
    [ T.vector a; arrow [ a ] bool ], T.vector a
  | Fold ->
    let a = T.fresh_element level
    and b = T.fresh level in
    [ T.vector a; b; arrow [ b; a ] b ], b
  | Sequence ->
    let n = number () in
    [ n; n; n ], T.vector n
;;

let typ level : Prelude.builtin -> T.t =
  let arrow args result = T.single (Arrow (args, result)) in
  function
  | Row row ->
    let args, result = signature level row in
    arrow args result
  | Reduction (Sum | Min | Max) ->
    let a = T.fresh ~kind:Number level in
    arrow [ T.optional a ] (T.optional a)
  | Reduction (Mean | Median | Var | Sd) ->
    arrow [ T.optional (T.fresh ~kind:Number level) ] (T.optional (T.single Float))
  | Reduction Distinct -> arrow [ T.optional (T.fresh_element level) ] (T.single Int)
  | Reduction (First | Last) ->
    let a = T.fresh_element level in
    arrow [ T.optional a ] (T.optional a)
  | Reduction Count -> arrow [] (T.single Int)
  | Coalesce ->
    let a = T.fresh_element level in
    arrow [ T.optional a; a ] a
;;

let reduction_presence ctx (input : T.t) =
  let empty = T.fresh_presence ctx.level in
  T.select_presence empty ~by:input.shape ~column:ctx.empty ~other:(T.known_presence true);
  T.join_presence ctx.level [ input.presence; empty ]
;;

type window =
  | Lag
  | Lead
  | Row_number
  | Rank
  | Cumulative of { average : bool }

let windows =
  [ "lag", Lag
  ; "lead", Lead
  ; "row_number", Row_number
  ; "rank", Rank
  ; "cumsum", Cumulative { average = false }
  ; "cummean", Cumulative { average = true }
  ]
;;

let ties =
  [ "average", C.Average_ties; "min", Min_ties; "max", Max_ties; "dense", Dense_ties ]
;;

let window_names = List.map fst windows
let window n = List.assoc_opt n windows

let ordering ctx (x : Syntax.expr) =
  let key : Syntax.expr -> C.expr * C.direction = function
    | { form = Call ({ form = Name (Bare, "desc"); _ }, [ (None, x) ]); _ } ->
      ctx.expr x, Descending
    | x -> ctx.expr x, Ascending
  in
  match x.form with
  | List keys -> List.map key keys
  | _ -> [ key x ]
;;

let windowed ctx span name kind ~missing args =
  let accepted =
    match kind with
    | Lag | Lead -> [ "n"; "default"; "order_by" ]
    | Row_number | Cumulative _ -> [ "order_by" ]
    | Rank -> [ "ties" ]
  in
  let named, given =
    List.partition_map
      (function
        | None, x -> Right x
        | Some (Configures (Plain label)), x when List.mem label accepted ->
          Left (label, x)
        | Some (Configures label | Defines label), _ ->
          fail span Unknown_option (name ^ " takes no argument named " ^ label_name label))
      args
  in
  let option label = List.assoc_opt label named in
  let order = Option.fold ~none:[] ~some:(ordering ctx) (option "order_by") in
  let read (x : Syntax.expr) =
    let input = ctx.expr x in
    let parts =
      try T.parts ~at:span ~allowed:[ T.Column ] input.typ with
      | T.Shapes _ | T.Mismatch ->
        fail span Column_required (name ^ " reads a column of a table")
    in
    input, parts
  in
  match kind, given with
  | Rank, [ x ] ->
    let input, parts = read x in
    expect_base x.span (T.fresh_base ~kind:Comparable ctx.level) parts.base;
    let ties =
      match option "ties" with
      | None -> C.Average_ties
      | Some { form = Name (_, n); _ } when List.mem_assoc n ties -> List.assoc n ties
      | Some x -> fail x.span Wrong_arguments "ties is average, min, max or dense"
    in
    let decision =
      Requirement.transform ctx.ledger span ~name ~positional:false missing input
    in
    make
      span
      { parts with base = (if ties = Average_ties then T.Float else Int) }
      (Window (Ranking { ties; input; decision }, []))
  | Cumulative { average }, [ x ] ->
    let input, parts = read x in
    expect_base x.span (T.fresh_base ~kind:Number ctx.level) parts.base;
    let decision =
      Requirement.transform ctx.ledger span ~name ~positional:(order = []) missing input
    in
    let input = if average then to_float input else input in
    make
      span
      { parts with base = (T.parts input.typ).base }
      (Window (Running { average; input; decision }, order))
  | (Rank | Cumulative _), _ -> fail span Wrong_arguments (name ^ " takes one column")
  | Row_number, [] ->
    if not ctx.in_table
    then fail span Column_required "row_number() numbers the rows of a table";
    make span (T.column (T.single Int)) (Window (Position, order))
  | (Lag | Lead), [ x ] ->
    let input = ctx.expr x in
    let column (v : C.expr) =
      try T.parts ~at:span ~allowed:[ T.Column ] v.typ with
      | T.Shapes _ | T.Mismatch ->
        fail span Column_required (name ^ " shifts the rows of a column")
    in
    let n =
      match option "n" with
      | None -> 1
      | Some x ->
        (match ctx.constant (ctx.expr x) with
         | Some (Int n | Number n) when Integer.compare n Integer.zero >= 0 ->
           Integer.to_int n
         | _ ->
           fail x.span Wrong_arguments ("n = in " ^ name ^ " is a whole number, 0 or more"))
    in
    let positions = if kind = Lag then n else -n in
    let input, default =
      match option "default" with
      | None -> input, None
      | Some d ->
        let default = ctx.expr d in
        ignore (column input);
        let input, default, _ = common span input default in
        (try ignore (T.parts ~at:d.span ~allowed:[ T.Scalar ] default.typ) with
         | T.Shapes _ | T.Mismatch ->
           fail d.span Scalar_required ("default = in " ^ name ^ " is one value"));
        input, Some default
    in
    let parts = column input in
    let presence =
      match default with
      | None -> T.known_presence true
      | Some d -> T.join_presence ctx.level [ parts.presence; d.typ.presence ]
    in
    make
      span
      { parts with shape = T.known_shape Column; presence }
      (Window (Shift { positions; input; default }, order))
  | Row_number, _ -> fail span Wrong_arguments "row_number takes no column"
  | (Lag | Lead), _ -> fail span Wrong_arguments (name ^ " takes one column")
;;

type standardizer =
  | Center
  | Scale
  | Standardize
  | Rescale

let standardizer_names =
  [ "center", Center; "scale", Scale; "standardize", Standardize; "rescale", Rescale ]
;;

let standardizer n = List.assoc_opt n standardizer_names

let standardize ~in_table span n kind args =
  let node form : Syntax.expr = { form; span } in
  let name n = node (Name (Bare, n)) in
  let binary op a b = node (Binary (op, a, b)) in
  let policy, x =
    match
      List.partition (fun (label, _) -> label = Some (Configures (Plain "missing"))) args
    with
    | policy, [ (None, x) ] -> policy, x
    | _ -> fail span Wrong_arguments (n ^ " takes one column or vector and missing =")
  in
  let reduce f = node (Call (name f, (None, x) :: policy)) in
  let locals, divisor =
    match kind with
    | Center -> [ "·mean", reduce "mean" ], None
    | Scale -> [ "·sd", reduce "sd" ], Some (name "·sd")
    | Standardize -> [ "·mean", reduce "mean"; "·sd", reduce "sd" ], Some (name "·sd")
    | Rescale ->
      ( [ "·min", reduce "min"; "·max", reduce "max" ]
      , Some (binary Sub (name "·max") (name "·min")) )
  in
  let shifted v =
    match kind with
    | Scale -> v
    | Rescale -> binary Sub v (name "·min")
    | Center | Standardize -> binary Sub v (name "·mean")
  in
  let value v =
    match divisor with
    | None -> shifted v
    | Some d ->
      let nonzero =
        node
          (Call
             ( name "coalesce"
             , [ None, binary Not_equal d (node (Literal (Float "0.0")))
               ; None, node (Literal (Bool false))
               ] ))
      in
      node (If (nonzero, binary Div (shifted v) d, node (Literal Absent)))
  in
  let body =
    if in_table
    then value x
    else
      node
        (Call (name "map", [ None, x; None, node (Lambda ([ "·v" ], value (name "·v"))) ]))
  in
  List.fold_right (fun (n, e) body -> node (Local (n, e, body))) locals body
;;

let fallback level span (v : C.expr) (alternative : C.expr) =
  let pv = parts span v.typ
  and pa = parts span alternative.typ in
  let v, alternative, t = common span v alternative in
  make span (pointwise ~shaped:[ pv ] span level [ pa ] t) (Coalesce (v, alternative))
;;

let constant_argument : Prelude.row -> (string * string) option = function
  | Floor_month -> Some ("floor_date's unit", "\"year\", \"month\" or \"week\"")
  | Absolute -> Some ("absolute()'s path", "p\"...\"")
  | Detect -> Some ("str_detect's pattern", "r\"...\" or a string")
  | Parse_date | Parse_date_or_none ->
    Some ("parse_date's format", "a string such as \"YYYY-MM-DD\"")
  | _ -> None
;;

let parsed_constant span picture text =
  match Date_format.read picture text with
  | Some day when Calendar.in_range day -> ()
  | Some _ -> fail span Dialect_capability (text ^ " is outside " ^ Calendar.range)
  | None ->
    fail
      span
      Parse_failure
      (Printf.sprintf
         "%s is not a date written %s"
         (Display.quote text)
         (Date_format.picture picture))
;;

let rec apply ctx span n (b : Prelude.builtin) ~missing values =
  let element (xs : C.expr) =
    Option.value (T.vector_element xs.typ) ~default:(T.fresh_element ctx.level)
  in
  let values =
    match b, values with
    | Row (Map_each | Retain), [ xs; ({ form = Lambda (ps, body); _ } as f) ] ->
      let xs = ctx.expr xs in
      [ xs; ctx.lambda f.span ps body [ element xs ] ]
    | Row Fold, [ xs; init; ({ form = Lambda (ps, body); _ } as f) ] ->
      let xs = ctx.expr xs
      and init = ctx.expr init in
      [ xs; init; ctx.lambda f.span ps body [ init.typ; element xs ] ]
    | _ -> List.map ctx.expr values
  in
  match b, values with
  | Prelude.Coalesce, (_ :: _ :: _ as values) ->
    let rec chain = function
      | [ last ] -> last
      | v :: rest -> fallback ctx.level span v (chain rest)
      | [] -> assert false
    in
    chain values
  | Row row, values ->
    let known (v : C.expr) =
      match ctx.constant v, constant_argument row with
      | Some c, _ -> c
      | None, Some (what, written) -> Diagnostic.needs_constant v.span ~what ~written
      | None, None -> invalid_arg "Builtins.apply: no constant argument"
    in
    let row, values =
      match row, values with
      | Round, [ _; _ ] -> Prelude.Round_digits, values
      | Floor_month, [ x; unit ] ->
        (match known unit with
         | Text "year" -> Prelude.Floor_year, [ x ]
         | Text "month" -> Floor_month, [ x ]
         | Text "week" -> Floor_week, [ x ]
         | _ ->
           fail
             unit.span
             Wrong_arguments
             "floor_date takes unit \"year\", \"month\" or \"week\"")
      | Absolute, [ path ] ->
        (match known path with
         | Path s | Text s ->
           row, [ { path with node = Constant (Path s); typ = T.single Path } ]
         | _ -> row, values)
      | Detect, [ x; pattern ] ->
        let parsed r =
          row, [ x; { pattern with node = Constant (Regex r); typ = T.single Regex } ]
        in
        (match known pattern with
         | Text s -> parsed (Terms.regex pattern.span s)
         | Regex r -> parsed r
         | _ ->
           fail pattern.span Type_mismatch "str_detect needs a Regex or a constant String")
      | (Parse_date | Parse_date_or_none), [ x; format ] ->
        (match known format with
         | Text s ->
           (match Date_format.parse s with
            | Ok picture ->
              if row = Parse_date
              then
                Option.iter
                  (fun (c : C.constant) ->
                     match c with
                     | Text text -> parsed_constant x.span picture text
                     | _ -> ())
                  (ctx.constant x);
              ( row
              , [ x
                ; { format with node = Constant (Picture picture); typ = T.single String }
                ] )
            | Error problem -> fail format.span Wrong_arguments problem)
         | _ -> row, values)
      | row, _ -> row, values
    in
    let params, result = signature ctx.level row in
    if List.length params <> List.length values
    then fail span Wrong_arguments ("Wrong arguments to " ^ n);
    let e = scalar_row ctx span row params result values in
    (match row, values with
     | Absolute, [ { node = Constant (Path s); _ } ] -> { e with node = Absolute_path s }
     | _ -> e)
  | Reduction Count, [] ->
    if not ctx.in_table then fail span Column_required "n() counts the rows of a table";
    make span (T.single Int) Count
  | Reduction r, [ v ] -> reduction ctx span n r missing v
  | _ -> fail span Wrong_arguments ("Wrong arguments to " ^ n)

and reduction ctx span n r missing (v : C.expr) =
  let pv =
    try T.parts ~at:span ~allowed:T.collection v.typ with
    | T.Shapes (earlier, later) -> shape_failure span earlier later
    | T.Mismatch ->
      fail span Column_required (n ^ " needs a column or a vector, not a single value")
  in
  let policy = Requirement.reduction ctx.ledger span r missing v in
  let v =
    match r, T.repr pv.base with
    | (Sum | Mean), Bool ->
      let constant i = make span (T.single Int) (Constant (Int i)) in
      make
        span
        { pv with base = T.Int }
        (If (v, constant Integer.one, constant Integer.zero))
    | _ -> v
  in
  let value = (T.parts v.typ).base in
  let one_present base = { (T.single base) with presence = reduction_presence ctx pv } in
  let v, result =
    match r with
    | Sum | Min | Max ->
      expect_base span (T.fresh_base ~kind:Number ctx.level) value;
      v, one_present value
    | Mean | Median -> to_float v, one_present T.Float
    | Var | Sd -> to_float v, T.optional (T.single Float)
    | Distinct | Count -> v, T.single Int
    | First | Last -> v, one_present value
  in
  make span result (Reduce (r, policy, v))

and scalar_row ctx span row params result values =
  let values =
    match row, values with
    | (Pmin | Pmax), [ a; b ] ->
      let a, b, _ = common span a b in
      [ a; b ]
    | _ -> values
  in
  let operands =
    List.map2
      (fun param (v : C.expr) ->
         if elementwise param
         then (
           let pv = parts v.span v.typ in
           let v =
             match T.scalar param, T.repr pv.base with
             | Float, Int -> to_float v
             | target, _ ->
               expect_base v.span target pv.base;
               v
           in
           v, Some pv)
         else (
           expect v.span param v.typ;
           v, None))
      params
      values
  in
  let lifted = List.filter_map snd operands in
  let typ : T.t =
    match lifted, T.shape_now result.shape, row with
    | [], _, _ -> result
    | _, Some Vector, _ ->
      let held = pointwise span ctx.level lifted (Nested result) in
      if T.shape_now held.shape = Some Scalar && T.presence_now held.presence = Some false
      then result
      else held
    | _, _, (Present | Absent) ->
      pointwise
        span
        ctx.level
        (List.map (fun (p : T.t) -> { p with presence = T.known_presence false }) lifted)
        result.base
    | _ ->
      pointwise
        span
        ctx.level
        ({ result with shape = T.known_shape Scalar } :: lifted)
        result.base
  in
  make span typ (Builtin (row, List.map fst operands))
;;
