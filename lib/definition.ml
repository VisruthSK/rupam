type without_values =
  | Missing
  | Not_a_number

type exact =
  | Within_range
  | From_least
  | As_given
  | Read_at_a_place of { from_end : bool }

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
  | Statistic of
      { name : string
      ; fewest_values : int
      }
  | Item of string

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
  ; python = Statistic { name = "fmean"; fewest_values = 1 }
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
  ; python = Statistic { name = "stdev"; fewest_values = 2 }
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
  ; python = Statistic { name = "variance"; fewest_values = 2 }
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
  ; python = Statistic { name = "median"; fewest_values = 1 }
  }
;;

let at_a_place name ~from_end ~item =
  { name
  ; exact = Read_at_a_place { from_end }
  ; none_without_values = false
  ; r = { package = Some "dplyr"; name; without_values = Missing; across_rows = None }
  ; polars = { aggregate = name; options = []; across_rows = None }
  ; python = Item item
  }
;;

let first = at_a_place "first" ~from_end:false ~item:"0"
let last = at_a_place "last" ~from_end:true ~item:"-1"

let positional d =
  match d.exact with
  | Read_at_a_place _ -> true
  | Within_range | From_least | As_given -> false
;;

let all = [ mean; var; sd; median; first; last ]
let sexp_of_t d = Sexplib0.Sexp.Atom d.name
