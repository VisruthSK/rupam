open Syntax
module T = Types
module C = Draft
open Terms

type context =
  { level : int
  ; in_table : bool
  ; ledger : Requirement.ledger
  ; empty : T.presence_var
  ; expr : Syntax.expr -> C.expr
  ; lambda : Syntax.span -> string list -> Syntax.expr -> T.t list -> C.expr
  ; locals : (C.id * C.expr) list
  ; reduced : bool ref
  ; defined : (string * Scope.defined) list
  ; library : string -> Scope.helper option
  ; constant : C.expr -> C.constant option
  ; promised : Prelude.builtin -> C.expr -> bool
  }

let fail = Scope.fail
let elementwise (param : T.t) = T.shape_now param.shape = Some Scalar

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
      Terms.ordered (ctx.expr x), Descending
    | x -> Terms.ordered (ctx.expr x), Ascending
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
      try T.parts ~at:span ~allowed:T.collection input.typ with
      | T.Shapes (earlier, later) -> shape_failure span earlier later
      | T.Mismatch -> fail span Column_required (name ^ " reads a column or vector")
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
    if order <> []
    then Terms.constrain span (fun () -> T.restrict ~at:span [ T.Column ] input.typ.shape);
    expect_base x.span (T.fresh_base ~kind:Number ctx.level) parts.base;
    let decision =
      Requirement.transform ctx.ledger span ~name ~positional:(order = []) missing input
    in
    let input = if average then to_float input else input in
    make
      span
      { parts with base = (T.parts input.typ).base }
      (Window (Running { average; input; decision }, order))
  | (Rank | Cumulative _), _ ->
    fail span Wrong_arguments (name ^ " takes one column or vector")
  | Row_number, [] ->
    if not ctx.in_table
    then fail span Column_required "row_number() numbers the rows of a table";
    make span (T.column (T.single Int)) (Window (Position, order))
  | (Lag | Lead), [ x ] ->
    let input, _ = read x in
    if order <> []
    then Terms.constrain span (fun () -> T.restrict ~at:span [ T.Column ] input.typ.shape);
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
        let input, default, _ = common span input default in
        (try ignore (T.parts ~at:d.span ~allowed:[ T.Scalar ] default.typ) with
         | T.Shapes _ | T.Mismatch ->
           fail d.span Scalar_required ("default = in " ^ name ^ " is one value"));
        input, Some default
    in
    let parts = T.parts ~at:span ~allowed:T.collection input.typ in
    let presence, listing =
      match default with
      | None -> T.known_presence true, parts.order
      | Some d ->
        ( T.join_presence ctx.level [ parts.presence; d.typ.presence ]
        , followed span ctx.level [ parts; d.typ ] )
    in
    make
      span
      { parts with presence; order = listing }
      (Window (Shift { positions; input; default }, order))
  | Row_number, _ -> fail span Wrong_arguments "row_number takes no column"
  | (Lag | Lead), _ -> fail span Wrong_arguments (name ^ " takes one column")
;;

let fallback level span (v : C.expr) (alternative : C.expr) =
  let pv = parts span v.typ
  and pa = parts span alternative.typ in
  let v, alternative, t = common span v alternative in
  make
    span
    (pointwise ~shaped:[ pv ] ~ordered_as:[ pv; pa ] span level [ pa ] t)
    (Coalesce (v, alternative))
;;

let options (choice : Host_code.choice) =
  match List.rev_map (fun (option, _) -> Display.quote option) choice.cases with
  | last :: (_ :: _ as others) -> String.concat ", " (List.rev others) ^ " or " ^ last
  | only -> String.concat "" only
;;

let constant_argument : Prelude.builtin -> (string * string) option = function
  | Library f ->
    Option.map
      (fun (choice : Host_code.choice) ->
         Function.name f ^ "'s " ^ choice.called, options choice)
      (Function.choice f)
  | Row Absolute -> Some ("absolute()'s path", "p\"...\"")
  | Row Detect -> Some ("str_detect's pattern", "r\"...\" or a string")
  | Row (Parse (Date_text, _)) ->
    Some ("parse_date's format", "a string such as \"YYYY-MM-DD\"")
  | Row (Parse (Stored_value _, _)) -> Some ("as_enum's enum", "a type, such as Size")
  | _ -> None
;;

let parsed_primitive span (kind : Primitive_text.kind) text =
  let parses =
    match kind with
    | Int -> Option.is_some (Primitive_text.integer text)
    | Float -> Option.is_some (Primitive_text.decimal text)
    | Bool -> Option.is_some (Primitive_text.truth text)
  in
  if not parses
  then
    fail
      span
      Parse_failure
      (Printf.sprintf "%s is not %s" (Display.quote text) (Primitive_text.expected kind))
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

let known ctx builtin (v : C.expr) =
  match ctx.constant v, constant_argument builtin with
  | Some c, _ -> Some c
  | None, _ when ctx.promised builtin v -> None
  | None, Some (what, written) -> Diagnostic.needs_constant v.span ~what ~written
  | None, None -> invalid_arg "Builtins.known: no constant argument"
;;

let chosen ctx f values =
  match Function.choice f with
  | None -> values
  | Some choice ->
    let settled (v : C.expr) =
      match known ctx (Prelude.Library f) v with
      | None -> v
      | Some (Text option) when List.mem_assoc option choice.cases ->
        C.remake ~typ:(T.single String) v (Constant (Text option))
      | Some _ ->
        fail
          v.span
          Wrong_arguments
          (Printf.sprintf
             "This is not a %s that `%s` knows. Write %s"
             choice.called
             (Function.name f)
             (options choice))
    in
    List.mapi (fun place v -> if place = choice.by then settled v else v) values
;;

let specialized ctx (row : Prelude.row) (values : C.expr list) =
  let known = known ctx (Prelude.Row row) in
  match row, values with
  | Absolute, [ path ] ->
    (match known path with
     | Some (Path s | Text s) ->
       row, [ C.remake ~typ:(T.single Path) path (Constant (Path s)) ]
     | Some _ | None -> row, values)
  | Detect, [ x; pattern ] ->
    let parsed r =
      row, [ x; C.remake ~typ:(T.single Regex) pattern (Constant (Regex r)) ]
    in
    (match known pattern with
     | None -> row, values
     | Some (Text s) -> parsed (Regex.exactly s)
     | Some (Regex r) -> parsed r
     | Some _ ->
       fail pattern.span Type_mismatch "str_detect needs a Regex or a constant String")
  | Parse (Date_text, invalid), [ x; format ] ->
    (match known format with
     | Some (Text s) ->
       (match Date_format.parse s with
        | Ok picture ->
          if invalid = Fails
          then
            Option.iter
              (fun (c : C.constant) ->
                 match c with
                 | Text text -> parsed_constant x.span picture text
                 | _ -> ())
              (ctx.constant x);
          row, [ x; C.remake ~typ:(T.single String) format (Constant (Picture picture)) ]
        | Error problem -> fail format.span Wrong_arguments problem)
     | Some _ | None -> row, values)
  | _ -> row, values
;;

let settle ctx =
  let unsettled (row : Prelude.row) (values : C.expr list) =
    match row, values with
    | Detect, [ _; { node = Constant (Regex _); _ } ]
    | Parse (Date_text, _), [ _; { node = Constant (Picture _); _ } ] -> false
    | (Detect | Parse (Date_text, _)), [ _; _ ] | Absolute, [ _ ] -> true
    | _ -> false
  in
  C.rewrite (fun (e : C.expr) ->
    match e.node with
    | Builtin (row, values) when unsettled row values ->
      (match specialized ctx row values with
       | Absolute, [ { node = Constant (Path s); _ } ] -> C.remake e (Absolute_path s)
       | row, values -> C.remake e (Builtin (row, values)))
    | Invoke (f, definition, values) when Function.choice f <> None ->
      C.remake e (Invoke (f, definition, chosen ctx f values))
    | _ -> e)
;;

let rec apply ctx span n (b : Prelude.builtin) ~missing values =
  let b =
    match b, values with
    | Library f, [ _; _ ] when Function.name f = Prelude.row_name Round_digits ->
      Prelude.Row Round_digits
    | _ -> b
  in
  let element (xs : C.expr) =
    Option.value (T.vector_element xs.typ) ~default:(T.fresh_element ctx.level)
  in
  let values =
    match b, values with
    | Row (Map_each | Retain), [ xs; ({ form = Lambda (ps, body); _ } as f) ] ->
      let xs = ctx.expr xs in
      [ xs; ctx.lambda f.span ps body [ element xs ] ]
    | Row Accumulate, [ xs; init; ({ form = Lambda (ps, body); _ } as f) ] ->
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
    let row, values =
      match row, values with
      | Parse (Primitive_text kind, Fails), [ x ] ->
        (match ctx.constant x with
         | Some (Text text) -> parsed_primitive x.span kind text
         | _ -> ());
        row, values
      | _ -> specialized ctx row values
    in
    let params, result = Signature.row ctx.level row in
    if List.length params <> List.length values
    then fail span Wrong_arguments ("Wrong arguments to " ^ n);
    if row = Sorted then List.iter (fun v -> ignore (ordered v)) values;
    let values =
      match row, values with
      | (Pmin | Pmax), [ a; b ] ->
        let a, b, _ = common span a b in
        [ a; b ]
      | _ -> values
    in
    let e =
      scalar_row
        ctx
        span
        ~reads_missing:(row = Present || row = Absent)
        (fun xs -> C.Builtin (row, xs))
        params
        result
        values
    in
    (match row, values with
     | Absolute, [ { node = Constant (Path s); _ } ] -> C.remake e (Absolute_path s)
     | _ -> e)
  | Library f, values ->
    let values = chosen ctx f values in
    let definition = ctx.library (Function.name f) in
    let params, result =
      match Function.signature f, definition with
      | Some signature, _ -> signature
      | None, Some h -> Helper.declared ctx.level h
      | None, None -> invalid_arg ("Builtins.apply: the library defines no " ^ n)
    in
    if List.length params <> List.length values
    then fail span Wrong_arguments ("Wrong arguments to " ^ n);
    scalar_row
      ctx
      span
      ~reads_missing:false
      (fun xs -> C.Invoke (f, Option.map Helper.meaning definition, xs))
      params
      result
      values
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
  ctx.reduced := true;
  let result =
    if Prelude.reads_missing r
    then (
      let presence = T.fresh_presence ctx.level in
      T.at_most presence pv.presence;
      Some presence)
    else None
  in
  let policy = Requirement.reduction ?result ctx.ledger span r missing v in
  let counts_truth =
    match r with
    | Fold Add -> true
    | Defined d -> (List.assoc d.name ctx.defined).counts_truth
    | _ -> false
  in
  let v =
    match T.repr pv.base with
    | Bool when counts_truth ->
      let constant i = make span (T.single Int) (Constant (Int i)) in
      make
        span
        { pv with base = T.Int }
        (If (v, constant Integer.one, constant Integer.zero))
    | _ -> v
  in
  let value = (T.parts v.typ).base in
  let one_present base =
    { (T.single base) with presence = reduction_presence ctx pv; order = pv.order }
  in
  let v, result =
    match r with
    | Fold ((Add | Least | Greatest) as fold) ->
      expect_base span (T.fresh_base ~kind:(Signature.folded fold) ctx.level) value;
      v, one_present value
    | Defined d ->
      let { Scope.base; of_one_value; _ } = List.assoc d.name ctx.defined in
      to_float v, if of_one_value then one_present base else T.optional (T.single base)
    | Fold (Either | Both) ->
      expect_base span T.Bool value;
      v, { (T.single T.Bool) with presence = Option.value result ~default:pv.presence }
    | Fold Multiply -> to_float v, one_present T.Float
    | Distinct | Count -> v, T.single Int
    | First | Last -> v, one_present value
  in
  make span result (Reduce (r, policy, v))

and scalar_row ctx span ~reads_missing build params result values =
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
  let lifted =
    List.filter_map (fun (v, pv) -> Option.map (fun pv -> v, pv) pv) operands
    |> fun operands ->
    if (not ctx.in_table) && !(ctx.reduced)
    then beside ctx.defined ctx.locals ctx.level operands
    else List.map snd operands
  in
  let typ : T.t =
    match lifted, T.shape_now result.shape with
    | [], _ -> result
    | _, Some Vector ->
      List.iter
        (fun (p : T.t) ->
           if T.shape_now p.shape = None then T.restrict [ T.Scalar ] p.shape;
           if T.shape_now p.shape = Some Scalar && T.presence_now p.presence = None
           then T.set_presence p.presence false)
        lifted;
      let held = pointwise span ctx.level lifted (Nested result) in
      if T.shape_now held.shape = Some Scalar && T.presence_now held.presence = Some false
      then result
      else held
    | _ when reads_missing ->
      pointwise
        span
        ctx.level
        (List.map (fun (p : T.t) -> { p with presence = T.known_presence false }) lifted)
        result.base
    | _ ->
      pointwise
        ~ordered_as:[ result ]
        span
        ctx.level
        ({ result with shape = T.known_shape Scalar } :: lifted)
        result.base
  in
  make span typ (build (List.map fst operands))
;;

let recoded
      ctx
      span
      ~taking
      ~mapping
      (invalid : Prelude.invalid)
      (enumeration : T.enumeration)
      (value : C.expr)
  =
  let same (_, literal) (given : C.constant) =
    match given, constant span literal with
    | (Int a | Number a), (Int b | Number b) -> a = b
    | (Int a | Number a), Float b -> Integer.to_float a = b
    | a, b -> a = b
  in
  let result =
    { (T.single (Enum enumeration)) with
      order = T.known_order (T.declared_order enumeration)
    }
  in
  let parsed =
    scalar_row
      ctx
      span
      ~reads_missing:false
      (fun xs -> C.Builtin (Parse (Stored_value mapping, invalid), xs))
      [ T.single taking ]
      (if invalid = Is_missing then T.optional result else result)
      [ value ]
  in
  (match ctx.constant value, invalid with
   | Some given, Fails
     when mapping <> [] && not (List.exists (fun level -> same level given) mapping) ->
     fail value.span Parse_failure ("This is not a stored value of " ^ enumeration.name)
   | _ -> ());
  parsed
;;
