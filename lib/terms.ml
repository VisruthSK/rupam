open Syntax
module T = Types
module C = TransformIR
open Scope

let make span typ node = { C.node; typ; span }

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
  let here = if later.at = (Lexing.dummy_pos, Lexing.dummy_pos) then span else later.at in
  Diagnostic.fail
    ~span:here
    ~related:[ earlier.at, "and " ^ described earlier ^ " here" ]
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

let expect span expected actual =
  try T.unify ~at:span expected actual with
  | T.Mismatch ->
    fail
      span
      Type_mismatch
      (Printf.sprintf "Expected %s, found %s" (T.display expected) (T.display actual))
  | T.Shapes (earlier, later) -> shape_failure span earlier later
;;

let constrain span f =
  try f () with
  | T.Shapes (earlier, later) -> shape_failure span earlier later
  | T.Mismatch -> fail span Type_mismatch "These values do not have compatible types"
;;

let parts ?allowed span level t = constrain span (fun () -> T.parts ?allowed level t)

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

let exact_float span s =
  match Int64.of_string_opt s with
  | Some i when Int64.to_float i < 2. ** 63. && Int64.of_float (Int64.to_float i) = i ->
    Int64.to_float i
  | _ -> fail span Inexact_float (s ^ " is not exactly representable as Float64")
;;

let constant span = function
  | Syntax.Int s ->
    (match Int64.of_string_opt s with
     | Some _ -> C.Number s
     | None -> fail span Int_range "Integer literal is outside the Int range")
  | Float s -> Float (float_of_string s)
  | Text s -> Text s
  | Bool b -> Bool b
  | Date s ->
    (match Calendar.of_iso s with
     | Some d -> Date d
     | None -> fail span Syntax_error ("Invalid date " ^ s ^ "; write d\"YYYY-MM-DD\""))
  | Absent -> assert false
;;

let with_value level (x : C.expr) value = T.assemble { (T.parts level x.typ) with value }

let to_float level (x : C.expr) =
  let p = T.parts level x.typ in
  match T.repr p.value, x.node with
  | Float, _ -> x
  | Var _, Constant (Number _) ->
    expect x.span T.Float p.value;
    x
  | Int, Constant (Int i) ->
    { x with
      node = Constant (Float (exact_float x.span (Int64.to_string i)))
    ; typ = with_value level x T.Float
    }
  | (Int | Var _), _ ->
    expect x.span (T.fresh ~kind:Number max_int) p.value;
    { x with node = Convert x; typ = with_value level x T.Float }
  | _ ->
    expect x.span T.Float p.value;
    x
;;

let literal (x : C.expr) =
  match x.node with
  | Constant (Number _) -> true
  | _ -> false
;;

let promote level span (x : C.expr) target =
  expect span (T.fresh ~kind:Number max_int) target;
  { x with node = Convert x; typ = with_value level x target }
;;

let common ?allowed level span (a : C.expr) (b : C.expr) =
  let ea = (T.parts ?allowed level a.typ).value
  and eb = (T.parts ?allowed level b.typ).value in
  match T.repr ea, T.repr eb with
  | Int, Float -> to_float level a, b, T.Float
  | Float, Int -> a, to_float level b, T.Float
  | Int, Var { contents = Unbound _ } when not (literal b) ->
    promote level span a eb, b, eb
  | Var { contents = Unbound _ }, Int when not (literal a) ->
    a, promote level span b ea, ea
  | _ ->
    expect span ea eb;
    a, b, ea
;;

let vector_operator : Syntax.binary -> bool = function
  | Add | Sub | Mul | Div | Mod | Power -> true
  | _ -> false
;;

let elementwise param =
  match T.repr param with
  | List _ | Var { contents = Unbound { kind = Any; _ } } -> false
  | _ -> true
;;

let row_signature level (row : Prelude.row) =
  let number () = T.fresh ~kind:Number level in
  match row with
  | Abs ->
    let a = number () in
    [ a ], a
  | Sign -> [ number () ], T.Int
  | Sqrt | Exp | Log | Log2 | Log10 | Floor | Ceiling | Trunc | Round ->
    [ T.Float ], T.Float
  | Round_digits -> [ T.Float; T.Int ], T.Float
  | Pmin | Pmax ->
    let a = number () in
    [ a; a ], a
  | Present | Absent -> [ T.Option (T.fresh level) ], T.Bool
  | Length -> [ T.String ], T.Int
  | Lower | Upper | Trim -> [ T.String ], T.String
  | Starts | Ends | Detect -> [ T.String; T.String ], T.Bool
  | Year_of | Month_of | Day_of | Wday | Yday -> [ T.Date ], T.Int
  | Floor_year | Floor_month | Floor_week -> [ T.Date ], T.Date
  | Days -> [ T.Int ], T.Duration
  | Months | Years -> [ T.Int ], T.Period
  | Parse_date -> [ T.String; T.String ], T.Option T.Date
  | Size -> [ T.List (T.fresh level) ], T.Int
  | Reverse | Sorted | Deduplicate ->
    let a = T.List (T.fresh level) in
    [ a ], a
  | Map_each ->
    let a = T.fresh level
    and b = T.fresh level in
    [ T.List a; T.Arrow ([ a ], b) ], T.List b
  | Retain ->
    let a = T.fresh level in
    [ T.List a; T.Arrow ([ a ], T.Bool) ], T.List a
  | Fold ->
    let a = T.fresh level
    and b = T.fresh level in
    [ T.List a; b; T.Arrow ([ b; a ], b) ], b
  | Sequence ->
    let n = number () in
    [ n; n; n ], T.List n
;;

let builtin_type level = function
  | Prelude.Row row ->
    let args, result = row_signature level row in
    T.Arrow (args, result)
  | Reduction (Sum | Min | Max) ->
    let a = T.fresh ~kind:Number level in
    T.Arrow ([ T.Option a ], T.Option a)
  | Reduction (Mean | Median | Var | Sd) ->
    T.Arrow ([ T.Option (T.fresh ~kind:Number level) ], T.Option T.Float)
  | Reduction Distinct -> T.Arrow ([ T.Option (T.fresh level) ], T.Int)
  | Reduction (First | Last) ->
    let a = T.fresh level in
    T.Arrow ([ T.Option a ], T.Option a)
  | Reduction Count -> T.Arrow ([], T.Int)
  | Coalesce ->
    let a = T.fresh level in
    T.Arrow ([ T.Option a; a ], a)
;;

let rec annotation env params level = function
  | Arow (fields, rest) ->
    T.Record
      { fields = List.map (fun (n, a) -> n, annotation env params level a) fields
      ; rest =
          Option.map
            (fun n -> Option.value (List.assoc_opt n params) ~default:(T.fresh level))
            rest
      }
  | Atuple ts -> T.Tuple (List.map (annotation env params level) ts)
  | Alist t -> T.List (annotation env params level t)
  | Aarrow (a, b) ->
    T.Arrow ([ annotation env params level a ], annotation env params level b)
  | Optional a -> T.optional (annotation env params level a)
  | Named (n, args) ->
    let args = List.map (annotation env params level) args in
    (match n, args with
     | "Int", [] -> T.Int
     | "Float", [] -> T.Float
     | "String", [] -> T.String
     | "Bool", [] -> T.Bool
     | "List", [ t ] -> T.List t
     | "Option", [ t ] -> T.optional t
     | "Table", [ T.Record row ] -> T.Table row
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
           | T.Arrow (ps, t) when List.length ps = List.length args ->
             List.iter2 T.unify ps args;
             t
           | t when args = [] -> t
           | _ -> Diagnostic.fail Unknown_type ("Wrong number of type arguments to " ^ n))
        | None -> Diagnostic.fail Unknown_type ("Unknown type " ^ n)))
;;
