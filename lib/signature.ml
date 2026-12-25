module T = Types

let row level (row : Prelude.row) =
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
  | Months -> [ int ], T.single Period
  | Parse (parsed, invalid) ->
    let arguments, value =
      match parsed with
      | Date_text -> [ string; string ], date
      | Primitive_text Int -> [ string ], int
      | Primitive_text Float -> [ string ], float
      | Primitive_text Bool -> [ string ], bool
      | Stored_value _ -> [ T.fresh_element level ], T.single (T.fresh_base level)
    in
    ( arguments
    , (match invalid with
       | Fails -> value
       | Is_missing -> T.optional value) )
  | Size -> [ T.vector (T.fresh_element level) ], int
  | Reverse | Deduplicate ->
    let a = T.vector (T.fresh_element level) in
    [ a ], a
  | Sorted ->
    let a = T.fresh_element level in
    let a = T.vector { a with base = T.fresh_base ~kind:Comparable level } in
    [ a ], a
  | Map_each ->
    let a = T.fresh_element level
    and b = T.fresh_element level in
    [ T.vector a; arrow [ a ] b ], T.vector b
  | Retain ->
    let a = T.fresh_element level in
    [ T.vector a; arrow [ a ] bool ], T.vector a
  | Accumulate ->
    let a = T.fresh_element level
    and b = T.fresh level in
    [ T.vector a; b; arrow [ b; a ] b ], b
  | Sequence ->
    let n = number () in
    [ n; n; n ], T.vector n
;;

let folded : Prelude.combine -> T.kind = function
  | Add | Multiply -> Number
  | Least | Greatest -> Comparable
  | Either | Both -> Any
;;

let reduction level : Prelude.reduction -> T.t list * T.t = function
  | Fold ((Add | Least | Greatest) as fold) ->
    let a = T.optional (T.fresh ~kind:(folded fold) level) in
    [ a ], a
  | Fold Multiply | Mean | Median | Var | Sd ->
    [ T.optional (T.fresh ~kind:Number level) ], T.optional (T.single Float)
  | Fold (Either | Both) ->
    let a = T.optional (T.single Bool) in
    [ a ], a
  | Distinct -> [ T.optional (T.fresh_element level) ], T.single Int
  | First | Last ->
    let a = T.optional (T.fresh_element level) in
    [ a ], a
  | Count -> [], T.single Int
;;

let builtin level : Prelude.builtin -> T.t =
  let arrow (args, result) = T.single (T.Arrow (args, result)) in
  function
  | Row r -> arrow (row level r)
  | Reduction r -> arrow (reduction level r)
  | Coalesce ->
    let a = T.fresh_element level in
    arrow ([ T.optional a; a ], a)
;;
