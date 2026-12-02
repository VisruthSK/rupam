module type BACKEND = sig
  val names : unit -> Host.names
  val preamble : string
  val script : TransformIR.item list -> string * Document.location list
  val statements : Host.names -> TransformIR.item list -> string
  val result : Host.names -> TransformIR.table -> path:string -> string

  val rows
    :  Host.names
    -> TransformIR.table
    -> computed:string list
    -> path:string
    -> string

  val window
    :  Host.names
    -> TransformIR.table
    -> offset:int
    -> limit:int
    -> path:string
    -> string

  val release : Host.names -> TransformIR.id -> string
  val settings : convert_csv:bool -> cache_bytes:int -> string
  val table : Host.names -> TransformIR.table -> string
end

module R_dplyr = struct
  let names = R_host.names
  let preamble = Adapters.r ^ Adapters.dplyr
  let script = R_host.script
  let render statements = fst (R_syntax.program statements)
  let statements names items = render (R_host.statements names items)
  let result names table ~path = render [ R_host.result names table ~path ]

  let rows names table ~computed ~path =
    render [ R_host.rows names table ~computed ~path ]
  ;;

  let window names table ~offset ~limit ~path =
    render [ R_host.window names table ~offset ~limit ~path ]
  ;;

  let release names id = render [ R_host.release names id ]

  let settings ~convert_csv:_ ~cache_bytes =
    render
      [ R_syntax.Assign ("rp_cache_bytes", R_syntax.Number (string_of_int cache_bytes)) ]
  ;;

  let table names table = R_syntax.render (Dplyr.table names table)
end

module Python_polars = struct
  let names = Python_host.names
  let preamble = Adapters.python ^ Adapters.polars
  let script = Python_host.script
  let render statements = fst (Python_syntax.program statements)
  let statements names items = render (Python_host.statements names items)
  let result names table ~path = render [ Python_host.result names table ~path ]

  let rows names table ~computed ~path =
    render [ Python_host.rows names table ~computed ~path ]
  ;;

  let window names table ~offset ~limit ~path =
    render [ Python_host.window names table ~offset ~limit ~path ]
  ;;

  let release names id = render [ Python_host.release names id ]

  let settings ~convert_csv ~cache_bytes =
    render
      [ Python_syntax.Assign ("rp_convert_csv", Python_syntax.Bool convert_csv)
      ; Python_syntax.Assign
          ("rp_cache_bytes", Python_syntax.Int (string_of_int cache_bytes))
      ]
  ;;

  let table names table = Python_syntax.render (Python_host.table names table)
end

let of_target (target : Target.t) : (module BACKEND) =
  match target.dialect with
  | Dplyr -> (module R_dplyr)
  | Polars -> (module Python_polars)
;;
