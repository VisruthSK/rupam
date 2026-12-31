open Rupam

type policy =
  | Skip
  | Keep
  | Error

type t =
  { reduction : Prelude.reduction
  ; bound : float list -> float
  }

type planted =
  { error : string
  ; of_ : t
  ; kind : Columns.kind
  ; wrong : string
  }

let unit_roundoff = epsilon_float /. 2.
let sum_of f xs = List.fold_left (fun total x -> total +. f x) 0. xs
let magnitude = sum_of Float.abs
let size xs = float (List.length xs)
let exact _ = 0.

let constant = function
  | [] -> true
  | x :: rest -> List.for_all (Float.equal x) rest
;;

let exact_if_constant bound xs = if constant xs then 0. else bound xs

let bound (reduction : Prelude.reduction) =
  match reduction with
  | Fold Add -> fun xs -> 2. *. size xs *. unit_roundoff *. magnitude xs
  | Fold Multiply ->
    fun xs ->
      let product = List.fold_left (fun p x -> p *. Float.abs x) 1. xs in
      2. *. size xs *. unit_roundoff *. product
  | Defined { name = "median"; _ } ->
    exact_if_constant (fun xs -> unit_roundoff *. magnitude xs)
  | Defined { name = "var"; _ } ->
    exact_if_constant (fun xs ->
      4. *. size xs *. unit_roundoff *. sum_of (fun x -> x *. x) xs)
  | Defined { name = "mean"; _ } ->
    exact_if_constant (fun xs -> 2. *. unit_roundoff *. magnitude xs)
  | Defined { name = "sd"; _ } ->
    exact_if_constant (fun xs -> 2. *. size xs *. unit_roundoff *. magnitude xs)
  | Defined { name; _ } ->
    invalid_arg ("Claim.bound: state how far " ^ name ^ " may differ")
  | Fold (Least | Greatest | Either | Both) | Distinct | First | Last | Count -> exact
;;

let claim reduction = { reduction; bound = bound reduction }

let all =
  List.filter_map
    (function
      | _, Prelude.Reduction reduction -> Some (claim reduction)
      | _, (Row _ | Library _ | Coalesce) -> None)
    Prelude.all
;;

let mean = claim (Defined Definition.mean)
let sd = claim (Defined Definition.sd)
let profiled = [ mean; sd ]
let name claim = Prelude.reduction_name claim.reduction

let policy_name = function
  | Skip -> "skip"
  | Keep -> "keep"
  | Error -> "error"
;;

let policies claim =
  match claim.reduction with
  | Count -> [ Skip ]
  | _ -> [ Skip; Keep; Error ]
;;

let expression claim policy =
  match claim.reduction with
  | Count -> "n()"
  | _ -> Printf.sprintf "%s(x, missing = %s)" (name claim) (policy_name policy)
;;

let planted =
  let right claim = expression claim Skip in
  let present = "sum(some(x))" in
  let plant ?(kind = Columns.Float) of_ error wrong = { error; of_; kind; wrong } in
  let instead ?kind of_ error other = plant ?kind of_ error (right (claim other)) in
  let of_no_values of_ value =
    plant
      of_
      (Printf.sprintf "gives %s for no values" value)
      (Printf.sprintf "coalesce(%s, %s)" (right of_) value)
  in
  let nearly of_ =
    plant of_ "is off by one part in ten billion" (right of_ ^ " * 1.0000000001")
  in
  let divided_by_n of_ factor =
    plant
      of_
      "divides by n"
      (Printf.sprintf
         "%s * %s"
         (right of_)
         (Printf.sprintf factor (Printf.sprintf "ratio(%s - 1, %s)" present present)))
  in
  let sum = claim (Fold Add)
  and prod = claim (Fold Multiply)
  and median = claim (Defined Definition.median)
  and var = claim (Defined Definition.var)
  and any = claim (Fold Either)
  and all = claim (Fold Both) in
  [ plant mean "divides by the number of rows" "sum(x, missing = skip) / n()"
  ; of_no_values mean "0.0"
  ; instead mean "takes the median" (Defined Definition.median)
  ; nearly mean
  ; divided_by_n sd "sqrt(%s)"
  ; plant
      sd
      "gives 0 for one value"
      (Printf.sprintf "if (%s == 1) 0.0 else %s" present (right sd))
  ; instead sd "gives the variance" (Defined Definition.var)
  ; nearly sd
  ; of_no_values sum "0.0"
  ; nearly sum
  ; of_no_values prod "1.0"
  ; instead median "takes the mean" (Defined Definition.mean)
  ; divided_by_n var "%s"
  ; instead (claim (Fold Least)) "takes the largest" (Fold Greatest)
  ; instead (claim (Fold Greatest)) "takes the last" Last
  ; instead ~kind:Bool any "needs every value true" (Fold Both)
  ; instead ~kind:Bool all "needs one true value" (Fold Either)
  ; plant
      (claim Distinct)
      "counts missing values as one more"
      (expression (claim Distinct) Keep)
  ; plant (claim First) "takes a missing first value" (expression (claim First) Keep)
  ; instead (claim Last) "takes the first" First
  ; plant (claim Count) "leaves out missing values" present
  ]
;;
