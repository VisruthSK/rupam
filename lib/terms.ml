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

let mismatch span unify display expected actual =
  try unify expected actual with
  | T.Mismatch ->
    fail
      span
      Type_mismatch
      (Printf.sprintf "Expected %s, found %s" (display expected) (display actual))
  | T.Shapes (earlier, later) -> shape_failure span earlier later
;;

let expect span = mismatch span (T.unify ~at:span) T.display
let expect_base span = mismatch span (T.unify_base ~at:span) T.display_base

let constrain span f =
  try f () with
  | T.Shapes (earlier, later) -> shape_failure span earlier later
  | T.Mismatch -> fail span Type_mismatch "These values do not have compatible types"
;;

let parts ?allowed span t = constrain span (fun () -> T.parts ?allowed t)

let pointwise ?(shaped = []) span level (operands : T.t list) base : T.t =
  { shape =
      constrain span (fun () ->
        T.join_shapes level (List.map (fun (t : T.t) -> t.shape) (shaped @ operands)))
  ; presence = T.join_presence level (List.map (fun (t : T.t) -> t.presence) operands)
  ; base
  }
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

let constant_base level : C.constant -> T.base = function
  | Number _ -> T.fresh_base ~kind:Number level
  | Int _ -> Int
  | Float _ -> Float
  | Text _ -> String
  | Bool _ -> Bool
  | Date _ -> Date
;;

let policy_of ?span = function
  | Some p -> p
  | None -> Diagnostic.fail ?span Invalid_policy "A missing policy is skip, keep or error"
;;

let policy (x : Syntax.expr) =
  policy_of
    ~span:x.span
    (match x.form with
     | Name (_, n) -> List.assoc_opt n C.policies
     | _ -> None)
;;

let with_base (x : C.expr) base = { (T.parts x.typ) with base }

let to_float (x : C.expr) =
  let p = T.parts x.typ in
  match T.repr p.base, x.node with
  | Float, _ -> x
  | Var _, Constant (Number _) ->
    expect_base x.span T.Float p.base;
    x
  | Int, Constant (Int i) ->
    { x with
      node = Constant (Float (exact_float x.span (Int64.to_string i)))
    ; typ = with_base x T.Float
    }
  | (Int | Var _), _ ->
    expect_base x.span (T.fresh_base ~kind:Number max_int) p.base;
    { x with node = Convert x; typ = with_base x T.Float }
  | _ ->
    expect_base x.span T.Float p.base;
    x
;;

let literal (x : C.expr) =
  match x.node with
  | Constant (Number _) -> true
  | _ -> false
;;

let promote span (x : C.expr) target =
  expect_base span (T.fresh_base ~kind:Number max_int) target;
  { x with node = Convert x; typ = with_base x target }
;;

let common ?allowed span (a : C.expr) (b : C.expr) =
  let ea = (T.parts ?allowed a.typ).base
  and eb = (T.parts ?allowed b.typ).base in
  match T.repr ea, T.repr eb with
  | Int, Float -> to_float a, b, T.Float
  | Float, Int -> a, to_float b, T.Float
  | Int, Var { contents = Unbound _ } when not (literal b) -> promote span a eb, b, eb
  | Var { contents = Unbound _ }, Int when not (literal a) -> a, promote span b ea, ea
  | _ ->
    expect_base span ea eb;
    a, b, ea
;;

let vector_operator : Syntax.binary -> bool = function
  | Add | Sub | Mul | Div | Mod | Power -> true
  | _ -> false
;;

let elementwise (param : T.t) = T.shape_now param.shape = Some Scalar

let row_signature level (row : Prelude.row) =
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
  | Starts | Ends | Detect -> [ string; string ], bool
  | Year_of | Month_of | Day_of | Wday | Yday -> [ date ], int
  | Floor_year | Floor_month | Floor_week -> [ date ], date
  | Days -> [ int ], T.single Duration
  | Months | Years -> [ int ], T.single Period
  | Parse_date -> [ string; string ], T.optional date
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

type operand =
  { value : C.expr
  ; vectors : bool
  ; strict : bool
  }

let operands (e : C.expr) =
  let one vectors strict value = { value; vectors; strict } in
  match e.node with
  | Binary (op, a, b) ->
    let vectors = vector_operator op
    and strict = op <> And && op <> Or in
    Some
      ( [ one vectors strict a; one vectors strict b ]
      , function
        | [ a; b ] -> C.Binary (op, a, b)
        | _ -> assert false )
  | Unary (op, x) ->
    Some
      ( [ one (op = Negate) true x ]
      , function
        | [ x ] -> C.Unary (op, x)
        | _ -> assert false )
  | Builtin (row, xs) ->
    let params, _ = row_signature 1 row in
    let flags =
      if List.length params = List.length xs
      then List.map elementwise params
      else List.map (fun _ -> false) xs
    in
    let strict = row <> Present && row <> Absent in
    Some
      ( List.map2 (fun vectors x -> one vectors strict x) flags xs
      , fun xs -> C.Builtin (row, xs) )
  | Member (v, set) ->
    Some
      ( [ one false true v ]
      , function
        | [ v ] -> C.Member (v, set)
        | _ -> assert false )
  | Text pieces ->
    let shown =
      List.filter_map
        (function
          | C.Shown (x, _) -> Some (one false true x)
          | Fixed _ -> None)
        pieces
    in
    let rec rebuild values = function
      | [] -> []
      | C.Fixed s :: rest -> C.Fixed s :: rebuild values rest
      | Shown (_, format) :: rest ->
        (match values with
         | v :: values -> C.Shown (v, format) :: rebuild values rest
         | [] -> assert false)
    in
    Some (shown, fun values -> C.Text (rebuild values pieces))
  | Convert x ->
    Some
      ( [ one true false x ]
      , function
        | [ x ] -> C.Convert x
        | _ -> assert false )
  | If (c, a, b) ->
    let vector = T.shape_now c.typ.shape = Some Vector in
    Some
      ( [ one vector (not vector) c ]
      , function
        | [ c ] -> C.If (c, a, b)
        | _ -> assert false )
  | _ -> None
;;

let builtin_type level : Prelude.builtin -> T.t =
  let arrow args result = T.single (Arrow (args, result)) in
  function
  | Row row ->
    let args, result = row_signature level row in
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
  | Named (n, args) ->
    let args = List.map (annotation env params level) args in
    (match n, args with
     | "Int", [] -> T.single Int
     | "Float", [] -> T.single Float
     | "String", [] -> T.single String
     | "Bool", [] -> T.single Bool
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
