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

type t = private
  { name : string
  ; exact : exact
  ; none_without_values : bool
  ; r : r
  ; polars : polars
  ; python : python
  }

val mean : t
val var : t
val median : t
val sd : t
val all : t list
val sexp_of_t : t -> Sexplib0.Sexp.t
