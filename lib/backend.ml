module type BACKEND = sig
  val names : ?digits:int -> Location.root -> Host.names
  val preamble : string

  val script
    :  ?printing:Host.printing
    -> Location.root
    -> TransformIR.item list
    -> string * Document.location list

  val statements : Host.names -> TransformIR.item list -> string
  val result : Host.names -> TransformIR.table -> path:string -> string
  val table : Host.names -> TransformIR.table -> string
end

module R_tables (Tables : Dplyr.TABLES) = struct
  module Host = R_host.Make (Tables)

  let names = R_host.names
  let preamble = Adapters.r ^ Tables.adapters ^ "\n" ^ R_host.byte_order ^ "\n"
  let script = Host.script
  let render statements = fst (R_syntax.program statements)
  let statements names items = render (Host.statements names items)
  let result names table ~path = render [ Host.result names table ~path ]
  let table names table = R_syntax.render (Host.table names table)
end

module R_dplyr = R_tables (Dplyr.Tibbles)
module R_tidypolars = R_tables (Dplyr.Tidypolars)

module Python_polars = struct
  let names = Python_host.names
  let preamble = Adapters.python ^ Adapters.polars ^ Python_host.session_streams
  let script = Python_host.script
  let render statements = fst (Python_syntax.program statements)
  let statements names items = render (Python_host.statements names items)
  let result names table ~path = render [ Python_host.result names table ~path ]
  let table names table = Python_syntax.render (Python_host.table names table)
end

let of_target (target : Target.t) : (module BACKEND) =
  match target.dialect with
  | Tidypolars -> (module R_tidypolars)
  | Dplyr -> (module R_dplyr)
  | Polars -> (module Python_polars)
;;
