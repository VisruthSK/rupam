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
  ; fresh : string -> C.id
  ; lambda : Syntax.span -> string list -> Syntax.expr -> T.t list -> C.expr
  ; locals : (C.id * C.expr) list
  ; reduced : bool ref
  ; defined : (string * Scope.defined) list
  ; library : string -> Scope.helper option
  ; constant : C.expr -> C.constant option
  ; promised : Prelude.row -> C.expr -> bool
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

let constant_argument : Prelude.row -> (string * string) option = function
  | Floor_month -> Some ("floor_date's unit", "\"year\", \"month\" or \"week\"")
  | Absolute -> Some ("absolute()'s path", "p\"...\"")
  | (Detect | Replace _) as row ->
    Some (Prelude.row_name row ^ "'s pattern", "r\"...\" or a string")
  | Parse (Date_text, _) -> Some ("parse_date's format", "a string such as \"YYYY-MM-DD\"")
  | Parse (Stored_value _, _) -> Some ("as_enum's enum", "a type, such as Size")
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

let specialized ctx (row : Prelude.row) (values : C.expr list) =
  let known (v : C.expr) =
    match ctx.constant v, constant_argument row with
    | Some c, _ -> Some c
    | None, _ when ctx.promised row v -> None
    | None, Some (what, written) -> Diagnostic.needs_constant v.span ~what ~written
    | None, None -> invalid_arg "Builtins.specialized: no constant argument"
  in
  match row, values with
  | Floor_month, [ x; unit ] ->
    (match known unit with
     | None -> row, values
     | Some (Text "year") -> Prelude.Floor_year, [ x ]
     | Some (Text "month") -> Floor_month, [ x ]
     | Some (Text "week") -> Floor_week, [ x ]
     | Some _ ->
       fail
         unit.span
         Wrong_arguments
         "floor_date takes unit \"year\", \"month\" or \"week\"")
  | Absolute, [ path ] ->
    (match known path with
     | Some (Path s | Text s) ->
       row, [ C.remake ~typ:(T.single Path) path (Constant (Path s)) ]
     | Some _ | None -> row, values)
  | (Detect | Replace _), x :: pattern :: replacement ->
    let parsed r =
      if row = Replace { every = true } && Regex.matches_empty r
      then
        fail
          pattern.span
          Wrong_arguments
          (Printf.sprintf
             "The pattern %s can match empty text, so str_replace_all has no fixed \
              places to change. Make it match at least one character, for example with + \
              instead of *"
             (Regex.source r));
      row, x :: C.remake ~typ:(T.single Regex) pattern (Constant (Regex r)) :: replacement
    in
    (match known pattern with
     | None -> row, values
     | Some (Text s) -> parsed (Regex.exactly s)
     | Some (Regex r) -> parsed r
     | Some _ ->
       fail
         pattern.span
         Type_mismatch
         (Prelude.row_name row ^ " needs a Regex or a constant String"))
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
    | (Detect | Replace _), _ :: { node = Constant (Regex _); _ } :: _
    | Parse (Date_text, _), [ _; { node = Constant (Picture _); _ } ] -> false
    | (Detect | Parse (Date_text, _) | Floor_month), [ _; _ ]
    | Replace _, [ _; _; _ ]
    | Absolute, [ _ ] -> true
    | _ -> false
  in
  C.rewrite (fun (e : C.expr) ->
    match e.node with
    | Builtin (row, values) when unsettled row values ->
      (match specialized ctx row values with
       | Absolute, [ { node = Constant (Path s); _ } ] -> C.remake e (Absolute_path s)
       | row, values -> C.remake e (Builtin (row, values)))
    | _ -> e)
;;

let match_record span pattern =
  let field (group : Regex.group) =
    let text = T.single String in
    group.name, if group.optional then T.optional text else text
  in
  Option.iter
    (fun group ->
       fail
         span
         Wrong_arguments
         (Printf.sprintf
            "The group %s in %s can match more than once, so d.%s has no single value. \
             Put the repetition inside the group, as in (?<%s>(?:...)+)"
            group
            (Regex.source pattern)
            group
            group))
    (Regex.repeated_group pattern);
  (Regex.whole_match, T.single String) :: List.map field (Regex.groups pattern)
;;

let split_fields ctx fields (f : C.expr) =
  match f.node with
  | Lambda ([ found ], body) ->
    let ids = List.map (fun (name, _) -> ctx.fresh name) fields in
    let field (e : C.expr) id (_, typ) = C.remake ~typ e (C.Variable id) in
    let body =
      C.rewrite
        (fun (e : C.expr) ->
           match e.node with
           | Field ({ node = Variable id; _ }, name) when id.stamp = found.stamp ->
             let id, declared =
               List.combine ids fields |> List.find (fun (_, (n, _)) -> n = name)
             in
             field e id declared
           | Variable id when id.stamp = found.stamp ->
             C.remake
               e
               (C.Record (List.map2 (fun id f -> fst f, field e id f) ids fields))
           | _ -> e)
        body
    in
    ids, body
  | _ -> invalid_arg "Builtins.split_fields: not a function of one value"
;;

let replacement_of ctx (pattern : C.expr) (replacement : Syntax.expr) =
  let record () =
    match ctx.constant pattern with
    | Some (Regex r) -> match_record pattern.span r
    | _ -> [ Regex.whole_match, T.single String ]
  in
  let taken fields = T.single (Record (T.closed fields)) in
  match replacement.form with
  | Lambda (ps, body) -> ctx.lambda replacement.span ps body [ taken (record ()) ]
  | _ ->
    let f = ctx.expr replacement in
    (match T.repr f.typ.base with
     | Arrow ([ parameter ], result) ->
       let typ = taken (record ()) in
       expect f.span parameter typ;
       let found = ctx.fresh "found" in
       let call = C.Apply (f, [ make f.span typ (Variable found) ]) in
       make f.span f.typ (Lambda ([ found ], make f.span result call))
     | _ -> f)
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
    | Row (Replace _), [ x; pattern; replacement ] ->
      let x = ctx.expr x
      and pattern = ctx.expr pattern in
      [ x; pattern; replacement_of ctx pattern replacement ]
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
  | Row (Replace _ as row), [ x; pattern; replacement ] ->
    replaced ctx span row x pattern replacement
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
    let params, result =
      match Signature.row ctx.level row, row, values with
      | (params, result), Floor_month, [ _; _ ] -> params @ [ T.single String ], result
      | signature, _, _ -> signature
    in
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

and replaced ctx span (row : Prelude.row) x pattern (replacement : C.expr) =
  let every = row = Replace { every = true } in
  let x, pattern =
    match specialized ctx row [ x; pattern ] with
    | _, [ x; pattern ] -> x, pattern
    | _ -> invalid_arg "Builtins.replaced: specialized changes the arguments"
  in
  let ids, body =
    match T.repr replacement.typ.base, pattern.node with
    | Arrow _, Constant (Regex r) ->
      split_fields ctx (match_record pattern.span r) replacement
    | Arrow _, _ ->
      let what, written = Option.get (constant_argument row) in
      Diagnostic.needs_constant pattern.span ~what ~written
    | _ -> [], replacement
  in
  let given = parts body.span body.typ in
  if T.presence_now given.presence = Some true
  then
    fail
      body.span
      Type_mismatch
      (Printf.sprintf
         "The replacement can be missing, and %s inserts text. Give it a value with ??, \
          as in d.area ?? \"\""
         (Prelude.row_name row));
  T.set_presence given.presence false;
  if every && T.shape_now given.shape = Some Columnar
  then
    fail
      body.span
      Unsupported_feature
      "The replacement in str_replace_all reads a column. It can read only the match and \
       values from outside the table so far";
  scalar_row
    ctx
    span
    ~reads_missing:false
    (function
      | [ x; pattern; body ] ->
        let f = make body.span (T.fresh ctx.level) (C.Lambda (ids, body)) in
        C.Builtin (row, [ x; pattern; f ])
      | _ -> invalid_arg "Builtins.replaced: scalar_row changes the arguments")
    [ T.single String; T.single Regex; T.single String ]
    (T.single String)
    [ x; pattern; body ]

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
