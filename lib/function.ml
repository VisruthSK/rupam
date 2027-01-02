open Host_code

type domain =
  | Nonzero
  | Nonnegative
  | Positive

type range =
  | Anything
  | At_least_zero
  | Above_zero_with_argument

type native =
  { r : Host_code.t
  ; tidypolars : Host_code.t
  ; polars : Host_code.t
  ; python : Host_code.t
  }

type t =
  { name : string
  ; signature : (Types.t list * Types.t) option
  ; domain : domain option
  ; range : range
  ; overflows : bool
  ; exact : bool
  ; vectorised_in_r : bool
  ; native : native
  ; whole_in_python : Host_code.t option
  ; hashes_in_python : bool
  }

let external_
      ?domain
      ?(range = Anything)
      ?(overflows = false)
      ?(exact = true)
      ?(vectorised_in_r = false)
      name
      takes
      gives
      ~r
      ?(tidypolars = r)
      ~polars
      ~python
      ()
  =
  let given hole = hole >= 0 && hole < List.length takes in
  if not (List.for_all given (List.concat_map holes [ r; tidypolars; polars; python ]))
  then invalid_arg ("Function.external_: " ^ name ^ " has no such argument");
  { name
  ; signature = Some (List.map Types.single takes, gives)
  ; domain
  ; range
  ; overflows
  ; exact
  ; vectorised_in_r
  ; native = { r; tidypolars; polars; python }
  ; whole_in_python = None
  ; hashes_in_python = false
  }
;;

let defined
      ?(vectorised_in_r = false)
      name
      ~r
      ?(tidypolars = r)
      ~polars
      ~python
      ?(whole_in_python = within "float" python)
      ?(hashes_in_python = false)
      ()
  =
  { name
  ; signature = None
  ; domain = None
  ; range = Anything
  ; overflows = false
  ; exact = true
  ; vectorised_in_r
  ; native = { r; tidypolars; polars; python }
  ; whole_in_python
  ; hashes_in_python
  }
;;

let x = arg 0
let double code = call "as.numeric" [ code ]
let int64 code = meth code "cast" [ name ~from:"pl" "Int64" ]

let maths ?domain ?range ?overflows ?exact ?polars name =
  external_
    name
    [ Float ]
    (Types.single Float)
    ?domain
    ?range
    ?overflows
    ?exact
    ~vectorised_in_r:true
    ~r:(call name [ x ])
    ~polars:(Option.value polars ~default:(meth x name []))
    ~python:(call ~from:"math" name [ x ])
    ()
;;

let in_text over given = meth (Attribute (x, "str")) over given

let cased name ~polars ~python =
  external_
    name
    [ String ]
    (Types.single String)
    ~vectorised_in_r:true
    ~r:(call ~from:"stringr" name [ x ])
    ~polars:(in_text polars [])
    ~python
    ()
;;

let affix name ~r ~polars ~python ~before ~after =
  let regex =
    Matching
      { argument = 1
      ; before
      ; after
      ; refusal =
          "r-tidypolars matches a prefix or suffix only when it is a literal string"
      }
  in
  defined
    name
    ~r:(call r [ x; arg 1 ])
    ~tidypolars:(call ~from:"stringr" "str_detect" [ x; regex ])
    ~polars:(in_text polars [ arg 1 ])
    ~python:(meth x python [ arg 1 ])
    ()
;;

let weekday =
  call_with ~from:"lubridate" "wday" [ Positional x; Named ("week_start", Whole 1) ]
;;

let field entry name =
  entry
    name
    ~r:(double (call ~from:"lubridate" name [ x ]))
    ~polars:(int64 (meth (Attribute (x, "dt")) name []))
    ~python:(Attribute (x, name))
;;

let field = field (fun name ~r ~polars ~python -> defined name ~r ~polars ~python ())

let floored =
  let by_unit code =
    Chosen
      { by = 1
      ; called = "unit"
      ; cases = List.map (fun unit -> unit, code unit) [ "year"; "month"; "week" ]
      }
  in
  let lubridate = call ~from:"lubridate" in
  let start ~of_year ~of_month ~of_week = function
    | "year" -> of_year
    | "month" -> of_month
    | _ -> of_week
  in
  let truncated every = meth (Attribute (x, "dt")) "truncate" [ Text every ] in
  let first given = Method (x, "replace", List.map (fun n -> Named (n, Whole 1)) given) in
  let days_before code =
    Operation
      (Subtract, x, call_with ~from:"datetime" "timedelta" [ Named ("days", code) ])
  in
  defined
    "floor_date"
    ~r:
      (by_unit
         (start
            ~of_year:(lubridate "make_date" [ lubridate "year" [ x ]; Whole 1; Whole 1 ])
            ~of_month:
              (lubridate
                 "make_date"
                 [ lubridate "year" [ x ]; lubridate "month" [ x ]; Whole 1 ])
            ~of_week:
              (Operation
                 ( Subtract
                 , x
                 , lubridate "ddays" [ Operation (Subtract, weekday, Whole 1) ] ))))
    ~polars:
      (by_unit
         (start
            ~of_year:(truncated "1y")
            ~of_month:(truncated "1mo")
            ~of_week:(truncated "1w")))
    ~python:
      (by_unit
         (start
            ~of_year:(first [ "month"; "day" ])
            ~of_month:(first [ "day" ])
            ~of_week:(days_before (meth x "weekday" []))))
    ()
;;

let by_sign over none under =
  let when_ = call ~from:"pl" "when" [ Operation (over, x, Whole 0) ] in
  meth (meth when_ "then" [ none ]) "otherwise" [ under ]
;;

let vector name ~r ~python = defined name ~r ~polars:python ~python ()

let white_space =
  let b = Buffer.create 32 in
  List.iter
    (fun c -> Buffer.add_utf_8_uchar b (Uchar.of_int c))
    (List.init 5 (fun i -> 0x09 + i)
     @ [ 0x20; 0x85; 0xA0; 0x1680 ]
     @ List.init 11 (fun i -> 0x2000 + i)
     @ [ 0x2028; 0x2029; 0x202F; 0x205F; 0x3000 ]);
  Buffer.contents b
;;

let all =
  [ maths "sqrt" ~domain:Nonnegative ~range:Above_zero_with_argument
  ; maths "exp" ~exact:false ~range:At_least_zero ~overflows:true
  ; maths "log" ~exact:false ~domain:Positive
  ; maths "log2" ~exact:false ~domain:Positive ~polars:(meth x "log" [ Whole 2 ])
  ; maths "log10" ~exact:false ~domain:Positive
  ; external_
      "characters"
      [ String ]
      (Types.vector (Types.single String))
      ~r:
        (call_with
           "intToUtf8"
           [ Positional (call "utf8ToInt" [ x ]); Named ("multiple", Truth true) ])
      ~polars:(call "list" [ x ])
      ~python:(call "list" [ x ])
      ()
  ; defined
      "str_length"
      ~r:(double (call_with "nchar" [ Positional x; Named ("type", Text "chars") ]))
      ~polars:(int64 (in_text "len_chars" []))
      ~python:(call "len" [ x ])
      ()
  ; cased "str_to_lower" ~polars:"to_lowercase" ~python:(meth x "lower" [])
  ; cased "str_to_upper" ~polars:"to_uppercase" ~python:(meth x "upper" [])
  ; defined
      "str_trim"
      ~vectorised_in_r:true
      ~r:(call ~from:"stringr" "str_trim" [ x ])
      ~polars:(in_text "strip_chars" [])
      ~python:(meth x "strip" [ Text white_space ])
      ()
  ; affix
      "str_starts"
      ~r:"startsWith"
      ~polars:"starts_with"
      ~python:"startswith"
      ~before:"^"
      ~after:""
  ; affix
      "str_ends"
      ~r:"endsWith"
      ~polars:"ends_with"
      ~python:"endswith"
      ~before:""
      ~after:"$"
  ; defined
      "abs"
      ~vectorised_in_r:true
      ~r:(call "abs" [ x ])
      ~polars:(meth x "abs" [])
      ~python:(call "abs" [ x ])
      ()
  ; defined
      "ceiling"
      ~vectorised_in_r:true
      ~r:(call "ceiling" [ x ])
      ~polars:(meth x "ceil" [])
      ~python:(call "float" [ call ~from:"math" "ceil" [ x ] ])
      ()
  ; defined
      "trunc"
      ~vectorised_in_r:true
      ~r:(call "trunc" [ x ])
      ~polars:(by_sign Greater_equal (meth x "floor" []) (meth x "ceil" []))
      ~python:(call "float" [ call ~from:"math" "trunc" [ x ] ])
      ()
  ; defined
      "round"
      ~vectorised_in_r:true
      ~r:(call "round" [ x ])
      ~polars:
        (Method (x, "round", [ Positional (Whole 0); Named ("mode", Text "half_to_even") ]))
      ~python:(call ~from:"math" "copysign" [ call "float" [ call "round" [ x ] ]; x ])
      ~whole_in_python:(Some (call "round" [ x ]))
      ()
  ; defined
      "sign"
      ~vectorised_in_r:true
      ~r:(call "sign" [ x ])
      ~polars:(int64 (meth x "sign" []))
      ~python:
        (let given = Name { from = None; name = "x" } in
         Applied
           ( "x"
           , Operation
               ( Subtract
               , Operation (Greater, given, Whole 0)
               , Operation (Less, given, Whole 0) )
           , x ))
      ()
  ; vector "length" ~r:(double (call "length" [ x ])) ~python:(call "len" [ x ])
  ; vector "rev" ~r:(call "rev" [ x ]) ~python:(call "list" [ call "reversed" [ x ] ])
  ; (let python = call "list" [ call ~from:"dict" "fromkeys" [ x ] ] in
     defined
       "unique"
       ~r:(call "unique" [ x ])
       ~polars:python
       ~python
       ~hashes_in_python:true
       ())
  ; defined
      "wday"
      ~r:(double weekday)
      ~polars:(int64 (meth (Attribute (x, "dt")) "weekday" []))
      ~python:(meth x "isoweekday" [])
      ()
  ; defined
      "yday"
      ~r:(double (call ~from:"lubridate" "yday" [ x ]))
      ~polars:(int64 (meth (Attribute (x, "dt")) "ordinal_day" []))
      ~python:(Attribute (meth x "timetuple" [], "tm_yday"))
      ()
  ; field "year"
  ; field "month"
  ; field "day"
  ; field "hour"
  ; field "minute"
  ; field "second"
  ; floored
  ]
;;

let named wanted = List.find (fun f -> f.name = wanted) all
let name f = f.name
let choice f =
  match f.native.r with
  | Chosen choice -> Some choice
  | _ -> None
;;

let signature f = f.signature
let domain f = f.domain
let range f = f.range
let exact f = f.exact
let overflows f = f.overflows
let vectorised_in_r f = f.vectorised_in_r
let native f = f.native
let whole_in_python f = f.whole_in_python
let hashes_in_python f = f.hashes_in_python
let sexp_of_t f = Sexplib0.Sexp.Atom f.name
