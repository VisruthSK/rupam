type without_values =
  | Missing
  | Not_a_number

type exact =
  | Within_range
  | From_least
  | As_given

type r =
  { package : string option
  ; name : string
  ; without_values : without_values
  ; across_rows : string option
  }

type polars =
  { aggregate : string
  ; options : (string * int) list
  ; across_rows : string option
  }

type python =
  { statistic : string
  ; fewest_values : int
  }

type t =
  { name : string
  ; exact : exact
  ; none_without_values : bool
  ; r : r
  ; polars : polars
  ; python : python
  }

let mean =
  { name = "mean"
  ; exact = Within_range
  ; none_without_values = true
  ; r =
      { package = None
      ; name = "mean"
      ; without_values = Not_a_number
      ; across_rows = Some "rowMeans"
      }
  ; polars = { aggregate = "mean"; options = []; across_rows = Some "mean_horizontal" }
  ; python = { statistic = "fmean"; fewest_values = 1 }
  }
;;

let sd =
  { name = "sd"
  ; exact = From_least
  ; none_without_values = true
  ; r =
      { package = Some "stats"
      ; name = "sd"
      ; without_values = Missing
      ; across_rows = None
      }
  ; polars = { aggregate = "std"; options = [ "ddof", 1 ]; across_rows = None }
  ; python = { statistic = "stdev"; fewest_values = 2 }
  }
;;

let var =
  { name = "var"
  ; exact = From_least
  ; none_without_values = true
  ; r =
      { package = Some "stats"
      ; name = "var"
      ; without_values = Missing
      ; across_rows = None
      }
  ; polars = { aggregate = "var"; options = [ "ddof", 1 ]; across_rows = None }
  ; python = { statistic = "variance"; fewest_values = 2 }
  }
;;

let median =
  { name = "median"
  ; exact = As_given
  ; none_without_values = true
  ; r =
      { package = Some "stats"
      ; name = "median"
      ; without_values = Missing
      ; across_rows = None
      }
  ; polars = { aggregate = "median"; options = []; across_rows = None }
  ; python = { statistic = "median"; fewest_values = 1 }
  }
;;

let all = [ mean; var; sd; median ]
let sexp_of_t d = Sexplib0.Sexp.Atom d.name
