open Host_code

type kind =
  | Reads_a_row
  | Adds_up of { average : bool }

type forms =
  { present : Host_code.t
  ; skips : Host_code.t
  ; keeps : Host_code.t
  }

type native =
  { r : forms
  ; r_vector : forms
  ; polars : forms
  ; takes_order_in_r : bool
  }

type t =
  { name : string
  ; kind : kind
  ; native : native
  }

let x = arg 0
let always code = { present = code; skips = code; keeps = code }

let reading name ~shift =
  let r ?from () =
    always
      (call_with
         ?from
         name
         [ Positional x; Named ("n", arg 1); Named ("default", arg 2) ])
  in
  { name
  ; kind = Reads_a_row
  ; native =
      { r = r ()
      ; r_vector = r ~from:"dplyr" ()
      ; polars =
          always (Method (x, "shift", [ Positional shift; Named ("fill_value", arg 2) ]))
      ; takes_order_in_r = true
      }
  }
;;

let missing = call "is.na" [ x ]
let if_else test yes no = call ~from:"dplyr" "if_else" [ test; yes; no ]
let no_number = Name { from = None; name = "NA_real_" }
let infinity = Name { from = None; name = "Inf" }
let filled value = call ~from:"dplyr" "coalesce" [ x; value ]
let present_so_far = call "cumsum" [ call "as.numeric" [ Not missing ] ]

let accumulated ~r ~polars =
  let in_r rows =
    let plain = r ~given:(fun _ -> x) ~count:rows in
    { present = plain; keeps = plain; skips = r ~given:filled ~count:present_so_far }
  in
  let nothing_yet = meth (meth x "is_null" []) "cum_max" [] in
  let when_ = call ~from:"pl" "when" [ nothing_yet ] in
  { r = in_r (call "row_number" [])
  ; r_vector = in_r (call "seq_along" [ x ])
  ; polars =
      { present = polars
      ; skips = polars
      ; keeps = meth (meth when_ "then" [ Null ]) "otherwise" [ polars ]
      }
  ; takes_order_in_r = false
  }
;;

let total =
  accumulated
    ~r:(fun ~given ~count:_ -> call "cumsum" [ given (Whole 0) ])
    ~polars:(meth x "cum_sum" [])
;;

let least =
  accumulated
    ~r:(fun ~given ~count:_ -> call "cummin" [ given infinity ])
    ~polars:(meth x "cum_min" [])
;;

let greatest =
  accumulated
    ~r:(fun ~given ~count:_ -> call "cummax" [ given (Opposite infinity) ])
    ~polars:(meth x "cum_max" [])
;;

let average =
  accumulated
    ~r:(fun ~given ~count ->
      let mean = Operation (Divide, call "cumsum" [ given (Whole 0) ], count) in
      call
        "pmin"
        [ call "pmax" [ mean; call "cummin" [ given infinity ] ]
        ; call "cummax" [ given (Opposite infinity) ]
        ])
    ~polars:
      (meth
         (Operation (Divide, meth x "cum_sum" [], meth x "cum_count" []))
         "clip"
         [ meth x "cum_min" []; meth x "cum_max" [] ])
;;

let with_skips f native =
  let changed f forms = { forms with skips = f forms.skips } in
  { native with
    r = changed (fst f) native.r
  ; r_vector = changed (fst f) native.r_vector
  ; polars = changed (snd f) native.polars
  }
;;

let missing_beside_missing =
  with_skips ((fun value -> if_else missing no_number value), Fun.id)
;;

let missing_until_present =
  with_skips
    ( (fun value -> if_else (Operation (Greater, present_so_far, Whole 0)) value no_number)
    , fun value -> meth value "forward_fill" [] )
;;

let adding name ~average native =
  { name; kind = Adds_up { average }; native = missing_beside_missing native }
;;

let lag = reading "lag" ~shift:(arg 1)
let lead = reading "lead" ~shift:(Opposite (arg 1))

let all =
  [ lag
  ; lead
  ; adding "cumsum" ~average:false total
  ; adding "cummean" ~average:true average
  ]
;;

let so_far (reduction : Prelude.reduction) =
  Option.map
    missing_until_present
    (match reduction with
     | Fold Add -> Some total
     | Fold Least -> Some least
     | Fold Greatest -> Some greatest
     | Defined { name = "mean"; _ } -> Some average
     | Fold (Multiply | Either | Both) | Defined _ | Distinct | Count -> None)
;;

let name f = f.name
let kind f = f.kind
let native f = f.native
let sexp_of_t f = Sexplib0.Sexp.Atom f.name
