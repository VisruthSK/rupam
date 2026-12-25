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

type t = private
  { name : string
  ; r : r
  ; polars : polars
  ; python : python
  }

val mean : t
val sd : t
val all : t list
val sexp_of_t : t -> Sexplib0.Sexp.t
