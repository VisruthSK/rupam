open Rupam

type policy =
  | Skip
  | Keep
  | Error

type form =
  | Summary
  | Window

type call =
  { policy : policy option
  ; source : string
  }

type t =
  { name : string
  ; form : form
  ; calls : call list
  ; bound : float list -> float
  }

type planted =
  { error : string
  ; of_ : t
  ; kind : Columns.kind
  ; right : string
  ; wrong : string
  }

let unit_roundoff = epsilon_float /. 2.
let sum_of f xs = List.fold_left (fun total x -> total +. f x) 0. xs
let magnitude = sum_of Float.abs
let size xs = float (List.length xs)
let exact _ = 0.
let of_sum factor xs = factor *. size xs *. unit_roundoff *. magnitude xs
let of_magnitude factor xs = factor *. unit_roundoff *. magnitude xs

let constant = function
  | [] -> true
  | x :: rest -> List.for_all (Float.equal x) rest
;;

let exact_if_constant bound xs = if constant xs then 0. else bound xs

let spread xs =
  let middle = sum_of Fun.id xs /. size xs in
  sqrt (sum_of (fun x -> (x -. middle) *. (x -. middle)) xs /. (size xs -. 1.))
;;

let of_ratio ~error xs =
  let spread = spread xs in
  (error xs /. spread) +. (magnitude xs *. of_sum 2. xs /. (spread *. spread))
;;

let policy_name = function
  | Skip -> "skip"
  | Keep -> "keep"
  | Error -> "error"
;;

let call ?(order = "") name policy =
  let missing =
    Option.fold ~none:"" ~some:(fun p -> ", missing = " ^ policy_name p) policy
  in
  { policy; source = Printf.sprintf "%s(x%s%s)" name order missing }
;;

let with_policies = [ Some Skip; Some Keep; Some Error ]
let in_order = ", order_by = row"

let reduction_bound (reduction : Prelude.reduction) =
  match reduction with
  | Fold Add -> of_sum 2.
  | Fold Multiply ->
    fun xs ->
      let product = List.fold_left (fun p x -> p *. Float.abs x) 1. xs in
      2. *. size xs *. unit_roundoff *. product
  | Defined { name = "median"; _ } -> exact_if_constant (of_magnitude 1.)
  | Defined { name = "var"; _ } ->
    exact_if_constant (fun xs ->
      4. *. size xs *. unit_roundoff *. sum_of (fun x -> x *. x) xs)
  | Defined { name = "mean"; _ } -> exact_if_constant (of_magnitude 2.)
  | Defined { name = "sd"; _ } -> exact_if_constant (of_sum 2.)
  | Defined { name; _ } ->
    invalid_arg ("Claim.reduction_bound: state how far " ^ name ^ " may differ")
  | Fold (Least | Greatest | Either | Both) | Distinct | First | Last | Count -> exact
;;

let reduction form (reduction : Prelude.reduction) =
  let name = Prelude.reduction_name reduction in
  let calls =
    match reduction with
    | Count -> [ { policy = None; source = "n()" } ]
    | _ -> List.map (call name) with_policies
  in
  { name; form; calls; bound = reduction_bound reduction }
;;

let reductions =
  List.filter_map
    (function
      | _, Prelude.Reduction r -> Some r
      | _, (Row _ | Library _ | Coalesce) -> None)
    Prelude.all
;;

let window name =
  let claim calls bound = { name; form = Window; calls; bound } in
  match Builtins.window name with
  | None -> invalid_arg ("Claim.window: " ^ name)
  | Some (Lag | Lead) ->
    let shifted options =
      { policy = None; source = Printf.sprintf "%s(x%s%s)" name options in_order }
    in
    claim [ shifted ""; shifted ", n = 0"; shifted ", n = 2" ] exact
  | Some Row_number ->
    claim [ { policy = None; source = name ^ "(order_by = row)" } ] exact
  | Some Rank ->
    let tied ties = List.map (call ~order:(", ties = " ^ ties) name) with_policies in
    claim (List.concat_map tied [ "average"; "min"; "max"; "dense" ]) exact
  | Some (Cumulative { average }) ->
    let bound = if average then exact_if_constant (of_sum 2.) else of_sum 2. in
    claim (List.map (call ~order:in_order name) with_policies) bound
;;

let helper name parameters =
  let claim calls bound = { name; form = Window; calls; bound } in
  let reads_group bound = claim (List.map (call name) with_policies) bound in
  let row_by_row source = claim [ { policy = None; source } ] exact in
  match name, parameters with
  | "mad", [ _ ] -> reads_group (exact_if_constant (of_magnitude 8.))
  | "center", [ _ ] -> reads_group (exact_if_constant (of_magnitude 4.))
  | "scale", [ _ ] -> reads_group (exact_if_constant (of_ratio ~error:(of_magnitude 1.)))
  | "standardize", [ _ ] ->
    reads_group (exact_if_constant (of_ratio ~error:(of_magnitude 4.)))
  | ("rescale" | "percent_rank"), [ _ ] -> reads_group (fun _ -> 8. *. unit_roundoff)
  | ( ( "positive"
      | "nonnegative"
      | "nonzero"
      | "abs"
      | "ceiling"
      | "trunc"
      | "round"
      | "sign"
      | "str_length"
      | "str_trim"
      | "wday"
      | "yday"
      | "day"
      | "month"
      | "year"
      | "hour"
      | "minute"
      | "second" )
    , [ _ ] ) -> row_by_row (name ^ "(x)")
  | "ratio", [ _; _ ] -> row_by_row (name ^ "(x, reversed)")
  | "floor_date", [ _; _ ] ->
    claim
      (List.map
         (fun unit -> { policy = None; source = Printf.sprintf "%s(x, %S)" name unit })
         [ "year"; "month"; "week" ])
      exact
  | ("str_starts" | "str_ends"), [ _; _ ] -> row_by_row (name ^ "(x, \"a\")")
  | "years", [ _ ] -> row_by_row "d\"2024-02-29\" + years(x)"
  | _ -> invalid_arg ("Claim.helper: state how to call and compare " ^ name)
;;

let takes_a_column = function
  | "length" | "rev" | "unique" | "n_col" -> false
  | _ -> true
;;

let definitions =
  List.filter_map
    (fun (item : Syntax.item) ->
       match item.declaration with
       | Let (name, Some parameters, _) when takes_a_column name -> Some (name, parameters)
       | _ -> None)
    (Frontend.read ~file:"library.rp" Standard.source)
;;

let helpers =
  List.filter_map
    (fun (name, parameters) ->
       match Prelude.find name with
       | Some (Reduction _) -> None
       | Some (Row _ | Library _ | Coalesce) | None -> Some (helper name parameters))
    definitions
;;

let summaries = List.map (reduction Summary) reductions
let windows = List.map window Builtins.window_names @ helpers
let all = summaries @ List.map (reduction Window) reductions @ windows

let () =
  match
    List.filter
      (fun (name, _) -> not (List.exists (fun claim -> claim.name = name) all))
      definitions
  with
  | [] -> ()
  | uncompared ->
    invalid_arg
      ("Claim.all: nothing compares " ^ String.concat ", " (List.map fst uncompared))
;;

let named claims name =
  match List.find_opt (fun claim -> claim.name = name) claims with
  | Some claim -> claim
  | None -> invalid_arg ("Claim.named: " ^ name)
;;

let summary = named summaries
let profiled = [ summary "mean"; summary "sd" ]
let overflowing = [ summary "sum" ]
let source name policy = (call name (Some policy)).source

let planted =
  let present = "sum(some(x))" in
  let plant ?(kind = Columns.Float) ?right of_ error wrong =
    let right = Option.value right ~default:(source of_.name Skip) in
    { error; of_; kind; right; wrong }
  in
  let instead ?kind name error other =
    plant ?kind (summary name) error (source other Skip)
  in
  let of_no_values name value =
    plant
      (summary name)
      (Printf.sprintf "gives %s for no values" value)
      (Printf.sprintf "coalesce(%s, %s)" (source name Skip) value)
  in
  let nearly name =
    plant
      (summary name)
      "is off by one part in ten billion"
      (source name Skip ^ " * 1.0000000001")
  in
  let divided_by_n name factor =
    plant
      (summary name)
      "divides by n"
      (Printf.sprintf
         "%s * %s"
         (source name Skip)
         (Printf.sprintf factor (Printf.sprintf "ratio(%s - 1, %s)" present present)))
  in
  let window ?kind ?right name error wrong =
    plant ?kind ?right (named windows name) error wrong
  in
  let row_by_row ?kind name = window ?kind ~right:(name ^ "(x)") name in
  let shifted name = Printf.sprintf "%s(x%s)" name in_order in
  let running name = (call ~order:in_order name (Some Skip)).source in
  let ranked ties = (call ~order:(", ties = " ^ ties) "rank" (Some Skip)).source in
  [ plant (summary "mean") "divides by the number of rows" "sum(x, missing = skip) / n()"
  ; of_no_values "mean" "0.0"
  ; instead "mean" "takes the median" "median"
  ; nearly "mean"
  ; divided_by_n "sd" "sqrt(%s)"
  ; plant
      (summary "sd")
      "gives 0 for one value"
      (Printf.sprintf "if (%s == 1) 0.0 else %s" present (source "sd" Skip))
  ; instead "sd" "gives the variance" "var"
  ; nearly "sd"
  ; of_no_values "sum" "0.0"
  ; nearly "sum"
  ; of_no_values "prod" "1.0"
  ; instead "median" "takes the mean" "mean"
  ; divided_by_n "var" "%s"
  ; instead "min" "takes the largest" "max"
  ; instead "max" "takes the last" "last"
  ; instead ~kind:Bool "any" "needs every value true" "all"
  ; instead ~kind:Bool "all" "needs one true value" "any"
  ; plant (summary "n_distinct") "counts missing values" (source "n_distinct" Keep)
  ; plant (summary "first") "takes a missing first value" (source "first" Keep)
  ; instead "last" "takes the first" "first"
  ; plant ~right:"n()" (summary "n") "leaves out missing values" present
  ; window ~right:(shifted "lag") "lag" "looks ahead" (shifted "lead")
  ; window ~right:(shifted "lead") "lead" "looks back" (shifted "lag")
  ; window
      ~right:"row_number(order_by = row)"
      "row_number"
      "counts from the end"
      "row_number(order_by = desc(row))"
  ; window ~right:(ranked "average") "rank" "gives ties the least rank" (ranked "min")
  ; window ~right:(ranked "max") "rank" "leaves no gaps" (ranked "dense")
  ; window ~right:(running "cumsum") "cumsum" "gives the total" (source "sum" Skip)
  ; window ~right:(running "cummean") "cummean" "does not divide" (running "cumsum")
  ; window
      "percent_rank"
      "divides by n"
      (Printf.sprintf "%s / nonzero(%s)" (ranked "min") present)
  ; window "center" "takes away the median" "x - median(x, missing = skip)"
  ; window "scale" "centers first" (source "standardize" Skip)
  ; window "standardize" "does not center" (source "scale" Skip)
  ; window "rescale" "divides by the largest" "x / nonzero(max(x, missing = skip))"
  ; window
      "mad"
      "leaves out the constant"
      "median(abs(x - median(x, missing = skip)), missing = skip)"
  ; row_by_row "positive" "keeps zero" "nonnegative(x)"
  ; row_by_row "nonnegative" "drops zero" "positive(x)"
  ; row_by_row "nonzero" "drops negatives" "positive(x)"
  ; row_by_row "abs" "keeps the sign" "x"
  ; row_by_row "ceiling" "rounds down" "floor(x)"
  ; row_by_row "trunc" "rounds up" "ceiling(x)"
  ; row_by_row "round" "rounds halves up" "floor(x + 0.5)"
  ; row_by_row
      "sign"
      "gives zero a sign"
      "if (coalesce(x > 0, FALSE)) 1 else if (coalesce(x <= 0, FALSE)) -1 else None"
  ; row_by_row ~kind:Date "wday" "starts the week on Sunday" "wday(x) % 7 + 1"
  ; row_by_row ~kind:Date "yday" "counts from the month" "day(x)"
  ; row_by_row ~kind:Date "day" "counts from the year" "yday(x)"
  ; row_by_row ~kind:Date "month" "counts from zero" "month(x) - 1"
  ; row_by_row ~kind:Date "year" "is a year late" "year(x) + 1"
  ; row_by_row ~kind:Time "hour" "gives the minutes" "minute(x)"
  ; row_by_row ~kind:Time "minute" "gives the seconds" "second(x)"
  ; row_by_row ~kind:Time "second" "gives the hours" "hour(x)"
  ; window
      ~kind:Date
      ~right:"floor_date(x, \"month\")"
      "floor_date"
      "starts at the year"
      "floor_date(x, \"year\")"
  ; row_by_row ~kind:String "str_length" "counts one more" "str_length(x) + 1"
  ; row_by_row ~kind:String "str_trim" "drops every character" "\"\""
  ; window
      ~kind:String
      ~right:"str_starts(x, \"a\")"
      "str_starts"
      "looks for another text"
      "str_starts(x, \"b\")"
  ; window
      ~kind:String
      ~right:"str_ends(x, \"a\")"
      "str_ends"
      "looks for another text"
      "str_ends(x, \"b\")"
  ; window ~right:"ratio(x, reversed)" "ratio" "swaps its arguments" "ratio(reversed, x)"
  ; plant
      ~kind:Int
      ~right:"d\"2024-02-29\" + years(x)"
      (named windows "years")
      "adds days"
      "d\"2024-02-29\" + days(x)"
  ]
;;
