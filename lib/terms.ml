open Syntax
module T = Types
module C = Draft
open Scope

let make = C.draft

let shape_failure span (earlier : T.use) (later : T.use) =
  let single (u : T.use) = u.allowed = [ T.Scalar ] in
  let collection (u : T.use) = not (List.mem T.Scalar u.allowed) in
  let code : Diagnostic.code =
    if (single earlier && collection later) || (collection earlier && single later)
    then Shape_conflict
    else Row_domain_mismatch
  in
  let described (u : T.use) =
    match u.allowed with
    | [ Scalar ] -> "as a single value"
    | [ Vector ] -> "as a vector"
    | [ Column ] -> "as a column of the table"
    | allowed when not (List.mem T.Scalar allowed) -> "as a column or vector to reduce"
    | _ -> "element by element"
  in
  let located (u : T.use) = u.at <> (Lexing.dummy_pos, Lexing.dummy_pos) in
  let here = if located later then later.at else span in
  Diagnostic.fail
    ~span:here
    ~related:
      (if located earlier
       then [ earlier.at, "and " ^ described earlier ^ " here" ]
       else [])
    code
    (match code with
     | Shape_conflict ->
       "This value is used "
       ^ described later
       ^ " here and "
       ^ described earlier
       ^ " elsewhere. Split it into two parameters, or annotate it with Value<T> or \
          Column<T> if one shape serves every use"
     | _ ->
       "This value is used "
       ^ described later
       ^ " here and "
       ^ described earlier
       ^ " elsewhere; a materialised vector does not line up with a table's rows")
;;

let order_failure span (earlier : T.order) (later : T.order) =
  let shown ({ listing; _ } : T.order) = List.map Identifier.quote listing in
  let written order = String.concat " < " (shown order) in
  let origin (order : T.order) =
    match order.reordered with
    | Some at -> [ at, written order ^ " is set here" ]
    | None -> []
  in
  Diagnostic.fail
    ~span
    ~related:(origin earlier @ origin later)
    Type_mismatch
    (Printf.sprintf
       "These values list the levels of %s in two orders, %s and %s. Give the second the \
        order of the first with enum_reorder(..., levels = [%s])"
       earlier.enum
       (written earlier)
       (written later)
       (String.concat ", " (shown earlier)))
;;

let mismatch span unify display base expected actual =
  try unify expected actual with
  | T.Mismatch ->
    let unordered one other =
      if T.needs_order (base one) then T.unordered_enum (base other) else None
    in
    let message =
      match unordered expected actual, unordered actual expected with
      | Some enumeration, _ | None, Some enumeration ->
        Printf.sprintf
          "%s has no order. Declare it with deriving (comparable) to order it as its \
           levels are listed"
          enumeration.name
      | None, None ->
        Printf.sprintf "Expected %s, found %s" (display expected) (display actual)
    in
    fail span Type_mismatch message
  | T.Shapes (earlier, later) -> shape_failure span earlier later
  | T.Orders (earlier, later) -> order_failure span earlier later
;;

let table_in_cell span =
  fail
    span
    Unsupported_column_type
    "A cell cannot hold a table. Keep its rows in a table of their own and join them by \
     a key"
;;

let expect span = mismatch span (T.unify ~at:span) T.display (fun (t : T.t) -> t.base)
let expect_base span = mismatch span (T.unify_base ~at:span) T.display_base Fun.id
let expect_alike span = mismatch span (T.unify_alike ~at:span) T.display_base Fun.id

let constrain span f =
  try f () with
  | T.Shapes (earlier, later) -> shape_failure span earlier later
  | T.Orders (earlier, later) -> order_failure span earlier later
  | T.Mismatch -> fail span Type_mismatch "These values do not have compatible types"
;;

let parts ?allowed span t = constrain span (fun () -> T.parts ?allowed t)
let followed span level from = constrain span (fun () -> T.follow_orders level from)
let tied span a b = constrain span (fun () -> T.tie_orders a b)

let pointwise ?(shaped = []) ?(ordered_as = []) span level (operands : T.t list) base
  : T.t
  =
  { shape =
      constrain span (fun () ->
        T.join_shapes level (List.map (fun (t : T.t) -> t.shape) (shaped @ operands)))
  ; presence = T.join_presence level (List.map (fun (t : T.t) -> t.presence) operands)
  ; order =
      (if ordered_as = [] then T.fresh_order level else followed span level ordered_as)
  ; base
  }
;;

(* The variables whose entries an expression reads one by one. *)
let rec entries locals (e : C.expr) =
  let all = List.concat_map (entries locals) in
  if T.shape_now e.typ.shape = Some Scalar
  then []
  else (
    match e.node with
    | Variable id ->
      id.stamp
      :: Option.fold
           ~none:[]
           ~some:(fun (_, v) -> entries locals v)
           (List.find_opt (fun ((l : C.id), _) -> l.stamp = id.stamp) locals)
    | Convert x | Nominal x | Unary (_, x) | Use { instance = Some x; _ } ->
      entries locals x
    | Binary (_, a, b) -> all [ a; b ]
    | If (c, a, b) -> all [ c; a; b ]
    | Builtin ((Sorted | Map_each | Retain | Accumulate | Sequence), _) -> []
    | Invoke (_, Some { parameters; _ }, xs) ->
      List.combine parameters xs
      |> List.filter (fun ((_, (p : T.t)), _) -> T.shape_now p.shape <> Some Vector)
      |> List.map snd
      |> all
    | Builtin (_, xs) | Invoke (_, _, xs) -> all xs
    | _ -> [])
;;

(* The presence of [e] when it differs from its type's, because a reduction in it
   reads one of the variables in [read]. *)
let rec found_beside defined locals read level (e : C.expr) =
  let go = found_beside defined locals read level in
  let by_one_value : Prelude.reduction -> bool = function
    | Fold _ | First | Last -> true
    | Defined d -> (List.assoc d.name defined).of_one_value
    | Distinct | Count -> false
  in
  if T.presence_now e.typ.presence = Some false
  then None
  else (
    match e.node with
    | Reduce (r, _, x)
      when by_one_value r
           && List.exists (fun stamp -> List.mem stamp read) (entries locals x) ->
      Some x.typ.presence
    | Variable id ->
      Option.bind
        (List.find_opt (fun ((l : C.id), _) -> l.stamp = id.stamp) locals)
        (fun (_, v) -> go v)
    | Convert x | Nominal x | Unary (_, x) | Use { instance = Some x; _ } -> go x
    | Let (id, v, body) -> found_beside defined ((id, v) :: locals) read level body
    | Binary ((Add | Sub | Mul | Div | Mod | Power), a, b) ->
      (match go a, go b with
       | None, None -> None
       | pa, pb ->
         let either p (x : C.expr) = Option.value p ~default:x.typ.presence in
         Some (T.join_presence level [ either pa a; either pb b ]))
    | _ -> None)
;;

(* An entry of [x] shows that [x] is not empty, so [median(x)] has a value
   beside it. *)
let beside defined locals level operands =
  match List.concat_map (fun (e, _) -> entries locals e) operands with
  | [] -> List.map snd operands
  | read ->
    List.map
      (fun (e, (t : T.t)) ->
         { t with
           presence =
             Option.value (found_beside defined locals read level e) ~default:t.presence
         })
      operands
;;

let closest name candidates =
  List.filter (( <> ) name) candidates
  |> List.map (fun n -> Distance.between n name, n)
  |> List.sort compare
  |> function
  | (d, n) :: _ when d <= 2 -> Some n
  | _ -> None
;;

let did_you_mean = function
  | Some n -> ". Did you mean " ^ n ^ "?"
  | None -> ""
;;

let written_column span columns name =
  match Column_names.resolve columns name with
  | Ok column -> column
  | Error several ->
    fail
      span
      Ambiguous_name
      (Printf.sprintf
         "%s matches more than one column: %s. Write one exactly, in backticks"
         name
         (String.concat ", " (List.map Identifier.backtick several)))
;;

let web_address text =
  match Astring.String.cut ~sep:"://" text with
  | Some (scheme, _) ->
    String.length scheme > 1
    && String.for_all
         (function
           | 'a' .. 'z' | 'A' .. 'Z' -> true
           | _ -> false)
         scheme
  | None -> false
;;

let local_path span path =
  if web_address path
  then
    fail
      span
      Unsupported_feature
      (Printf.sprintf
         "`%s` is a web address, and a path names a file on this computer. Download the \
          file, then write where you saved it, as in p\"data/trips.csv\""
         path)
  else path
;;

let needs_path (x : Syntax.expr) ~by pieces =
  (match pieces with
   | Syntax.Text_piece start :: _ -> ignore (local_path x.span start)
   | _ -> ());
  let written =
    match x.form with
    | Literal (Text text) -> text
    | _ -> Format.expression x
  in
  let slashed = function
    | Syntax.Text_piece text -> Syntax.Text_piece (Location.slashed text)
    | piece -> piece
  in
  fail
    x.span
    Type_mismatch
    (Printf.sprintf
       "`%s` is text, but `%s` takes a path. Write %s"
       written
       by
       (Format.expression { x with form = Path (List.map slashed pieces) }))
;;

let column level span row name =
  match T.field level row name with
  | Some t -> t
  | None ->
    fail
      span
      Unknown_column
      ("No column named "
       ^ name
       ^ did_you_mean (closest name (List.map fst (T.known row))))
;;

let regex span source =
  match Regex.parse source with
  | Ok regex -> regex
  | Error problem ->
    fail span Syntax_error ("Invalid regular expression " ^ source ^ ": " ^ problem)
;;

let constant span = function
  | Syntax.Int s ->
    (match Integer.of_string s with
     | Some i -> C.Number i
     | None ->
       fail span Int_range ("Integer literal is outside the Int range " ^ Integer.range))
  | Float s -> Float (float_of_string s)
  | Text s -> Text s
  | Bool b -> Bool b
  | Date s ->
    (match Date_format.of_iso s with
     | Some d when Calendar.in_range d -> Date d
     | Some _ | None ->
       fail
         span
         Syntax_error
         ("Invalid date " ^ s ^ "; write d\"YYYY-MM-DD\" from " ^ Calendar.range))
  | Time s ->
    (match Time_of_day.of_iso s with
     | Some t -> Time t
     | None ->
       fail
         span
         Syntax_error
         ("Invalid time "
          ^ s
          ^ "; write t\"hh:mm\" or t\"hh:mm:ss\" from 00:00 to 23:59:59"))
  | Regex s -> Regex (regex span s)
  | Absent -> assert false
;;

let constant_base level : C.constant -> T.base = function
  | Number _ -> T.fresh_base ~kind:Number level
  | Int _ -> Int
  | Float _ -> Float
  | Text _ -> String
  | Path _ -> Path
  | Bool _ -> Bool
  | Date _ -> Date
  | Time _ -> Time
  | Regex _ -> Regex
  | Picture _ -> String
;;

let policy_of ?span = function
  | Some p -> p
  | None -> Diagnostic.fail ?span Invalid_policy "A missing policy is skip, keep or error"
;;

type setting =
  | Missing of C.policy
  | Group_missing of C.policy

let setting ?span name value =
  let policy = policy_of ?span (List.assoc_opt value C.policies) in
  match name with
  | "missing" -> Missing policy
  | "group_missing" -> Group_missing policy
  | _ ->
    Diagnostic.fail
      ?span
      Unknown_setting
      ("Unknown setting " ^ name ^ ". Expected missing or group_missing")
;;

let with_setting (env : Scope.env) = function
  | Missing policy -> { env with missing = Some policy }
  | Group_missing policy -> { env with group_missing = Some policy }
;;

let policy (x : Syntax.expr) =
  policy_of
    ~span:x.span
    (match x.form with
     | Name (_, n) -> List.assoc_opt n C.policies
     | _ -> None)
;;

let with_base (x : C.expr) base = { (T.parts x.typ) with base }
let converted (x : C.expr) base = C.remake ~typ:(with_base x base) x (Convert x)

let wrapped (x : C.expr) (newtype : T.newtype) =
  C.remake ~typ:(with_base x (Newtype newtype)) x (Nominal x)
;;

let unwrapped (x : C.expr) =
  match T.repr (T.parts x.typ).base, x.node with
  | Newtype _, Nominal inner -> C.respan x.span inner
  | Newtype { holds; _ }, _ -> C.remake ~typ:(with_base x holds) x (Nominal x)
  | _ -> x
;;

let arity (scheme : T.scheme) =
  match scheme.body.base with
  | Arrow (fields, _) -> List.length fields
  | _ -> 0
;;

let constructor (env : Scope.env) span ({ owner; tag } : Syntax.constructor) =
  match owner with
  | None ->
    (match lookup env tag with
     | Some (Shared_constructor owners) ->
       fail
         span
         Ambiguous_name
         (Printf.sprintf
            "%s declare %s. Write %s"
            (String.concat " and " owners)
            tag
            (String.concat
               " or "
               (List.map
                  (fun owner -> Identifier.quote owner ^ "." ^ Identifier.quote tag)
                  owners)))
     | found -> found)
  | Some owner ->
    (match List.assoc_opt owner env.variants with
     | None -> fail span Unknown_constructor (owner ^ " is not a type with constructors")
     | Some tags ->
       (match List.assoc_opt tag tags with
        | Some scheme -> Some (Constructor { scheme; arity = arity scheme })
        | None ->
          fail
            span
            Unknown_constructor
            (Printf.sprintf
               "%s has no constructor %s. It declares %s"
               owner
               tag
               (String.concat ", " (List.map fst tags)))))
;;

let ordered (x : C.expr) =
  match T.repr (T.parts x.typ).base with
  | Newtype { name; holds; comparable = false; _ } ->
    fail
      x.span
      Type_mismatch
      (Printf.sprintf
         "%s has no order. Declare it with deriving (comparable), or order by %s(...)"
         name
         (T.display_base holds))
  | _ -> x
;;

let deconstruct newtype names (value : Syntax.expr) =
  match names with
  | [ name ] ->
    let here form = { value with form } in
    ( name
    , here
        (Syntax.Match
           ( value
           , [ { pattern = Tag ({ owner = None; tag = newtype }, [ Bind name ])
               ; guard = None
               ; body = here (Name (Bare, name))
               }
             ] )) )
  | _ ->
    fail
      value.span
      Wrong_arguments
      (newtype ^ "(...) := takes the wrapped value apart, so it names one value")
;;

let to_float (x : C.expr) =
  let p = T.parts x.typ in
  match T.repr p.base, x.node with
  | Float, _ -> x
  | Var _, Constant (Number _) ->
    expect_base x.span T.Float p.base;
    x
  | Int, Constant (Int i) ->
    C.remake ~typ:(with_base x T.Float) x (Constant (Float (Integer.to_float i)))
  | (Int | Var _), _ ->
    expect_base x.span (T.fresh_base ~kind:Number max_int) p.base;
    converted x T.Float
  | _ ->
    expect_base x.span T.Float p.base;
    x
;;

let rec undetermined (x : C.expr) =
  match x.node with
  | Constant (Number _) | Absent -> true
  | Unary (Negate, x) -> undetermined x
  | Binary ((Add | Sub | Mul | Mod), a, b) -> undetermined a && undetermined b
  | _ -> false
;;

let widened (x : C.expr) base =
  if T.same_width (T.parts x.typ).base base then x else converted x base
;;

let number span base = expect_base span (T.fresh_base ~kind:Number max_int) base

let common ?allowed ?(alike = false) span (a : C.expr) (b : C.expr) =
  let ea = (T.parts ?allowed a.typ).base
  and eb = (T.parts ?allowed b.typ).base in
  let settled = not (undetermined a || undetermined b) in
  let widen () =
    let base = T.widest max_int [ ea; eb ] in
    widened a base, widened b base, base
  in
  match T.repr ea, T.repr eb with
  | Int, Float -> to_float a, b, T.Float
  | Float, Int -> a, to_float b, T.Float
  | (Int | Float), Var _ when settled ->
    number span eb;
    widen ()
  | Var _, (Int | Float) when settled ->
    number span ea;
    widen ()
  | Var _, Var _
    when settled && T.has_width ea && T.has_width eb && not (T.same_width ea eb) ->
    widen ()
  | _ ->
    (if alike then expect_alike else expect_base) span ea eb;
    a, b, ea
;;

let text_is_not_a_level (env : Scope.env) span ({ name; levels; _ } : T.enumeration) text =
  let written tag =
    match lookup env tag with
    | Some (Shared_constructor _) -> Identifier.quote name ^ "." ^ Identifier.quote tag
    | _ -> Identifier.quote tag
  in
  let named =
    List.find_opt (fun (tag, stored) -> tag = text || stored = Syntax.Text text) levels
  in
  fail
    span
    Type_mismatch
    (match named with
     | Some (tag, _) ->
       Printf.sprintf
         "Text is not a value of %s. Write %s in place of %s"
         name
         (written tag)
         (Display.quote text)
     | None ->
       Printf.sprintf
         "%s is not a value of %s. Its values are %s"
         (Display.quote text)
         name
         (String.concat ", " (List.map (fun (tag, _) -> written tag) levels)))
;;

let rec text_beside_enum env base (x : C.expr) =
  match T.repr base, x.node with
  | Enum enumeration, Constant (Text text) ->
    text_is_not_a_level env x.span enumeration text
  | Enum _, List values -> List.iter (text_beside_enum env base) values
  | _ -> ()
;;

(* One value on its own type's terms: it cannot be a whole vector. *)
let single_valued (t : T.t) =
  T.shape_now t.shape = Some Scalar
  &&
  match T.repr t.base with
  | Int
  | Float
  | Bool
  | String
  | Path
  | Date
  | Time
  | Regex
  | Duration
  | Period
  | Enum _
  | Newtype _ -> true
  | Var { contents = Unbound { kind; _ } } ->
    not (List.mem kind [ T.Any; Sortable; Comparable ])
  | _ -> false
;;

let vector_operator : Syntax.binary -> bool = function
  | Add | Sub | Mul | Div | Mod | Power -> true
  | _ -> false
;;

let rec annotation env params level : Syntax.annotation -> T.t = function
  | Arow (fields, rest) ->
    T.single
      (Record
         { fields = List.map (fun (n, a) -> n, annotation env params level a) fields
         ; rest =
             Option.map
               (fun n ->
                  match List.assoc_opt n params with
                  | Some (t : T.t) -> t.base
                  | None -> T.fresh_base level)
               rest
         })
  | Atuple ts -> T.single (Tuple (List.map (annotation env params level) ts))
  | Alist t -> T.vector (annotation env params level t)
  | Aarrow (a, b) ->
    T.single (Arrow ([ annotation env params level a ], annotation env params level b))
  | Optional a -> T.optional (annotation env params level a)
  | Refined (a, _) -> annotation env params level a
  | Named (n, args) ->
    let args = List.map (annotation env params level) args in
    (match n, args with
     | "Int", [] -> T.single Int
     | "Float", [] -> T.single Float
     | "String", [] -> T.single String
     | "Bool", [] -> T.single Bool
     | "Date", [] -> T.single Date
     | "Time", [] -> T.single Time
     | "Regex", [] -> T.single Regex
     | "Path", [] -> T.single Path
     | "List", [ t ] -> T.vector t
     | "Option", [ t ] -> T.optional t
     | "Table", [ { base = Record row; _ } ] -> T.single (Table row)
     | "Number", [] -> T.fresh ~kind:Number level
     | ("Value" | "Column" | "Key"), [ _ ] | "Selector", [] ->
       Diagnostic.fail
         Unknown_type
         (n ^ " constrains a function parameter and is written only there")
     | n, [] when List.mem_assoc n params -> List.assoc n params
     | n, args ->
       (match List.assoc_opt n env.types with
        | Some scheme ->
          (match T.instantiate level scheme with
           | { base = Arrow (ps, t); _ } when List.length ps = List.length args ->
             List.iter2 T.unify ps args;
             t
           | t when args = [] -> t
           | _ -> Diagnostic.fail Unknown_type ("Wrong number of type arguments to " ^ n))
        | None -> Diagnostic.fail Unknown_type ("Unknown type " ^ n)))
;;

let number_of = function
  | Syntax.Int text | Float text -> Float.of_string_opt text
  | _ -> None
;;

let rec requirement env params level (a : Syntax.annotation) =
  match a with
  | Optional inner -> requirement env params level inner
  | Named (("Value" | "Column"), [ inner ]) -> requirement env params level inner
  | Named (name, []) -> List.assoc_opt name env.Scope.refined
  | Refined (inner, refinement) ->
    let base = T.repr (T.present (annotation env params level inner)).base in
    let integral = base = T.Int in
    if not (base = T.Int || base = T.Float)
    then Diagnostic.fail Wrong_arguments "Only Int and Float can be refined";
    let bound value =
      match number_of value with
      | Some v -> v
      | None -> Diagnostic.fail Wrong_arguments "A refinement bound is a number"
    in
    let own =
      match refinement with
      | Excludes value ->
        if bound value <> 0.0
        then Diagnostic.fail Wrong_arguments "Only zero can be excluded";
        Interval.nonzero ~integral
      | Within { low; high } ->
        let side make = function
          | Some ({ value; edge = { closed; _ } } : Syntax.bound) ->
            make ~integral ~closed (bound value)
          | None -> Interval.top ~integral
        in
        Interval.meet
          (side (fun ~integral ~closed v -> Interval.above ~integral ~closed v) low)
          (side (fun ~integral ~closed v -> Interval.below ~integral ~closed v) high)
      | Compared (Above, value) -> Interval.above ~integral ~closed:false (bound value)
      | Compared (At_least, value) -> Interval.above ~integral ~closed:true (bound value)
      | Compared (Below, value) -> Interval.below ~integral ~closed:false (bound value)
      | Compared (At_most, value) -> Interval.below ~integral ~closed:true (bound value)
    in
    Some
      (match requirement env params level inner with
       | Some earlier -> Interval.meet earlier own
       | None -> own)
  | _ -> None
;;
