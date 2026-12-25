type without_values =
  | Missing
  | Not_a_number

type r =
  { package : string option
  ; name : string
  ; without_values : without_values
  }

type polars =
  { aggregate : string
  ; options : (string * int) list
  }

type python =
  { statistic : string
  ; fewest_values : int
  }

type t =
  { name : string
  ; r : r
  ; polars : polars
  ; python : python
  }

let mean =
  { name = "mean"
  ; r = { package = None; name = "mean"; without_values = Not_a_number }
  ; polars = { aggregate = "mean"; options = [] }
  ; python = { statistic = "fmean"; fewest_values = 1 }
  }
;;

let sd =
  { name = "sd"
  ; r = { package = Some "stats"; name = "sd"; without_values = Missing }
  ; polars = { aggregate = "std"; options = [ "ddof", 1 ] }
  ; python = { statistic = "stdev"; fewest_values = 2 }
  }
;;

let all = [ mean; sd ]
let sexp_of_t d = Sexplib0.Sexp.Atom d.name
