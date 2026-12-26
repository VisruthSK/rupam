type policy =
  | Skip
  | Keep
  | Error

type t =
  { name : string
  ; bound : float list -> float
  }

type planted =
  { error : string
  ; of_ : t
  ; wrong : string
  }

let unit_roundoff = epsilon_float /. 2.
let magnitude xs = List.fold_left (fun total x -> total +. Float.abs x) 0. xs

let bound_of = function
  | "mean" -> fun xs -> 2. *. unit_roundoff *. magnitude xs
  | "sd" -> fun xs -> 2. *. float (List.length xs) *. unit_roundoff *. magnitude xs
  | name -> invalid_arg ("Claim.bound_of: state how far " ^ name ^ " may differ")
;;

let claim (definition : Rupam.Definition.t) =
  { name = definition.name; bound = bound_of definition.name }
;;

let all = List.map claim Rupam.Definition.all
let mean = claim Rupam.Definition.mean
let sd = claim Rupam.Definition.sd

let policy_name = function
  | Skip -> "skip"
  | Keep -> "keep"
  | Error -> "error"
;;

let expression claim policy =
  Printf.sprintf "%s(x, missing = %s)" claim.name (policy_name policy)
;;

let planted =
  let right claim = expression claim Skip in
  let present = "sum(some(x))" in
  [ { error = "divides by the number of rows"
    ; of_ = mean
    ; wrong = "sum(x, missing = skip) / n()"
    }
  ; { error = "gives 0 for no values"
    ; of_ = mean
    ; wrong = Printf.sprintf "coalesce(%s, 0.0)" (right mean)
    }
  ; { error = "takes the median"; of_ = mean; wrong = "median(x, missing = skip)" }
  ; { error = "is off by one part in ten billion"
    ; of_ = mean
    ; wrong = right mean ^ " * 1.0000000001"
    }
  ; { error = "divides by n"
    ; of_ = sd
    ; wrong = Printf.sprintf "%s * sqrt(ratio(%s - 1, %s))" (right sd) present present
    }
  ; { error = "gives 0 for one value"
    ; of_ = sd
    ; wrong = Printf.sprintf "if (%s == 1) 0.0 else %s" present (right sd)
    }
  ; { error = "gives the variance"; of_ = sd; wrong = "var(x, missing = skip)" }
  ; { error = "is off by one part in ten billion"
    ; of_ = sd
    ; wrong = right sd ^ " * 1.0000000001"
    }
  ]
;;
