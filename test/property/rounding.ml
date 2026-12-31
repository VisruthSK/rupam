open Generated

type cells = (string * string list) list

type reach =
  { largest : float
  ; error : float
  }

type step =
  { rows : float
  ; column : string -> reach
  ; values : expr -> float list option
  }

let unit_roundoff = epsilon_float /. 2.
let exactly largest = { largest; error = 0. }
let unbounded = { largest = infinity; error = infinity }
let times a b = if a = 0. || b = 0. then 0. else a *. b

let rounded largest error =
  { largest; error = (if error = 0. then 0. else error +. (unit_roundoff *. largest)) }
;;

let either a b =
  { largest = Float.max a.largest b.largest; error = Float.max a.error b.error }
;;

let numbers cells = List.filter_map Float.of_string_opt cells
let largest_of values = List.fold_left (fun m x -> Float.max m (Float.abs x)) 0. values

let smallest_of values =
  List.fold_left
    (fun m x -> if x = 0. then m else Float.min m (Float.abs x))
    infinity
    values
;;

let added rows x =
  let total = times rows (x.largest +. x.error) in
  { largest = total; error = times rows (x.error +. (2. *. unit_roundoff *. total)) }
;;

let reduced rows reduction x =
  match reduction with
  | Sum -> added rows x
  | Mean | Median ->
    let total = times rows (x.largest +. x.error) in
    { x with error = x.error +. (2. *. unit_roundoff *. total) }
  | Product ->
    let factor = Float.max 1. (x.largest +. x.error) in
    let product = factor ** rows in
    { largest = product
    ; error = times (rows *. (x.error +. (2. *. unit_roundoff))) product
    }
  | Min | Max -> x
  | Any | All | Distinct | Rows -> exactly rows
;;

let probed step e = Option.fold ~none:infinity ~some:largest_of (step.values e)

let rec reach step e =
  let found =
    match e.form with
    | Column name -> step.column name
    | Literal (Integer i) -> exactly (Float.abs (float_of_int i))
    | Literal (Real x) -> exactly (Float.abs x)
    | Literal (Missing | Logical _ | Chars _ | Day _) -> exactly 0.
    | Binary ((Add | Sub), a, b) ->
      let a = reach step a
      and b = reach step b in
      rounded (a.largest +. b.largest) (a.error +. b.error)
    | Binary (Mul, a, b) ->
      let a = reach step a
      and b = reach step b in
      rounded
        (times a.largest b.largest)
        (times a.error (b.largest +. b.error) +. times b.error a.largest)
    | Binary (Div, a, b) -> quotient step e (reach step a) b
    | Negate a | Call ("abs", [ a ]) -> reach step a
    | If (_, a, b) | Coalesce (a, b) | Call (("pmin" | "pmax"), [ a; b ]) ->
      either (reach step a) (reach step b)
    | Call ("sqrt", [ a ]) -> root step e a
    | Call (_, args) ->
      let error = List.fold_left (fun m a -> Float.max m (reach step a).error) 0. args in
      { largest = probed step e; error }
    | Reduce (reduction, None) -> reduced step.rows reduction (exactly 0.)
    | Reduce (reduction, Some x) -> reduced step.rows reduction (reach step x)
    | Binary ((Mod | Less | Less_equal | Equal | Not_equal | And | Or), _, _)
    | Not _ | Shift _ -> exactly (probed step e)
  in
  match e.result with
  | Float -> found
  | Int | Bool | Text | Date -> exactly found.largest

and quotient step e a b =
  let divisor = reach step b in
  match step.values b with
  | None -> unbounded
  | Some values ->
    let nearest = smallest_of values -. divisor.error in
    if nearest <= 0.
    then unbounded
    else (
      let largest = Float.min (probed step e) (a.largest /. nearest) in
      let by_reciprocal = 2. *. unit_roundoff *. largest in
      let error = (a.error +. times largest divisor.error) /. nearest in
      rounded largest (error +. by_reciprocal))

and root step e a =
  let largest = probed step e in
  let a_reach = reach step a in
  if a_reach.error = 0.
  then exactly largest
  else (
    let nearest =
      Option.fold ~none:0. ~some:smallest_of (step.values a) -. a_reach.error
    in
    let error =
      if nearest <= 0. then sqrt a_reach.error else a_reach.error /. sqrt nearest
    in
    rounded largest (Float.min error (sqrt a_reach.error)))
;;

let named = function
  | "sum" -> Sum
  | "mean" -> Mean
  | "min" -> Min
  | "max" -> Max
  | name -> invalid_arg ("Rounding.named: " ^ name)
;;

let replace errors (name, error) = (name, error) :: List.remove_assoc name errors
let error_of errors name = Option.value (List.assoc_opt name errors) ~default:0.

let after ~before ~next step errors verb =
  let bound (name, e) = name, (reach step e).error in
  match verb with
  | Mutate (bindings, _, _) | Summarize (bindings, _, _) ->
    List.fold_left replace errors (List.map bound bindings)
  | Across (_, ("abs" | "max"), _, _) -> errors
  | Across (columns, f, _, _) ->
    List.fold_left
      replace
      errors
      (List.map (fun c -> c, (reduced step.rows (named f) (step.column c)).error) columns)
  | Rename pairs ->
    List.map
      (fun (name, error) ->
         match List.find_opt (fun (_, old) -> old = name) pairs with
         | Some (renamed, _) -> renamed, error
         | None -> name, error)
      errors
  | Transform { transform = Rank _; output; _ } -> replace errors (output, 0.)
  | Transform { transform = Cumulative_sum | Cumulative_mean; output; input; _ } ->
    replace errors (output, (added step.rows (step.column input)).error)
  | Pivot_longer (columns, _, values_to) ->
    let widest = List.fold_left (fun m c -> Float.max m (error_of errors c)) 0. columns in
    replace errors (values_to, widest)
  | Pivot_wider { values_from; reduction; _ } ->
    let value = step.column values_from in
    let error =
      Option.fold
        ~none:value.error
        ~some:(fun f -> (reduced step.rows (named f) value).error)
        reduction
    in
    List.filter_map
      (fun (name, _) -> if List.mem_assoc name before then None else Some (name, error))
      next
    |> List.fold_left replace errors
  | Filter _
  | Validate _
  | Select _
  | Arrange _
  | Distinct _
  | Count _
  | Join _
  | Bind_rows _
  | Assert_key _
  | Head _
  | Combine _ -> errors
;;

let probe = "probe"

let values ~table prefix verb e =
  let by, policy =
    match verb with
    | Mutate (_, by, policy) | Summarize (_, by, policy) -> by, policy
    | _ -> [], None
  in
  let program =
    { prefix with verbs = prefix.verbs @ [ Mutate ([ probe, e ], by, policy) ] }
  in
  Option.bind (table program) (List.assoc_opt probe) |> Option.map numbers
;;

let limits ~table program =
  let cells verbs = Option.value (table { program with verbs }) ~default:[] in
  let rec go past before errors = function
    | [] -> List.filter (fun (_, error) -> error > 0.) errors
    | verb :: rest ->
      let through = past @ [ verb ] in
      let next = cells through in
      let step =
        { rows =
            (match before with
             | [] -> 0.
             | (_, column) :: _ -> float_of_int (List.length column))
        ; column =
            (fun name ->
              { largest =
                  Option.fold
                    ~none:0.
                    ~some:(fun column -> largest_of (numbers column))
                    (List.assoc_opt name before)
              ; error = error_of errors name
              })
        ; values = values ~table { program with verbs = past } verb
        }
      in
      go through next (after ~before ~next step errors verb) rest
  in
  go [] (cells []) [] program.verbs
;;
