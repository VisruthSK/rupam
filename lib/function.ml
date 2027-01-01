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
  ; signature : (Types.base list * Types.base) option
  ; domain : domain option
  ; range : range
  ; overflows : bool
  ; vectorised_in_r : bool
  ; only_numbers : bool
  ; native : native
  ; whole_in_python : Host_code.t option
  ; hashes_in_python : bool
  }

let external_
      ?domain
      ?(range = Anything)
      ?(overflows = false)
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
  ; signature = Some (takes, gives)
  ; domain
  ; range
  ; overflows
  ; vectorised_in_r
  ; only_numbers = false
  ; native = { r; tidypolars; polars; python }
  ; whole_in_python = None
  ; hashes_in_python = false
  }
;;

let defined
      ?domain
      ?(range = Anything)
      ?(vectorised_in_r = false)
      ?(only_numbers = false)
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
  ; domain
  ; range
  ; overflows = false
  ; vectorised_in_r
  ; only_numbers
  ; native = { r; tidypolars; polars; python }
  ; whole_in_python
  ; hashes_in_python
  }
;;

let x = arg 0
let double code = call "as.numeric" [ code ]
let int64 code = meth code "cast" [ name ~from:"pl" "Int64" ]

let maths ?domain ?range ?overflows ?polars name =
  external_
    name
    [ Float ]
    Float
    ?domain
    ?range
    ?overflows
    ~vectorised_in_r:true
    ~r:(call name [ x ])
    ~polars:(Option.value polars ~default:(meth x name []))
    ~python:(call ~from:"math" name [ x ])
    ()
;;

let text ?vectorised_in_r ?tidypolars name takes gives ~r ~polars:(over, given) ~python =
  external_
    name
    takes
    gives
    ?vectorised_in_r
    ~r
    ?tidypolars
    ~polars:(meth (Attribute (x, "str")) over given)
    ~python
    ()
;;

let rewritten name ~polars ~python =
  text
    name
    [ String ]
    String
    ~vectorised_in_r:true
    ~r:(call ~from:"stringr" name [ x ])
    ~polars:(polars, [])
    ~python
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
  text
    name
    [ String; String ]
    Bool
    ~r:(call r [ x; arg 1 ])
    ~tidypolars:(call ~from:"stringr" "str_detect" [ x; regex ])
    ~polars:(polars, [ arg 1 ])
    ~python:(meth x python [ arg 1 ])
;;

let field entry name =
  entry
    name
    ~r:(double (call ~from:"lubridate" name [ x ]))
    ~polars:(int64 (meth (Attribute (x, "dt")) name []))
    ~python:(Attribute (x, name))
;;

let date_field = field (fun name ~r ~polars ~python -> defined name ~r ~polars ~python ())

let time_field =
  field (fun name ~r ~polars ~python -> external_ name [ Time ] Int ~r ~polars ~python ())
;;

let by_sign over none under =
  let when_ = call ~from:"pl" "when" [ Operation (over, x, Whole 0) ] in
  meth (meth when_ "then" [ none ]) "otherwise" [ under ]
;;

let extreme name ~python keeps =
  let a = x
  and b = arg 1 in
  let kept = Operation (keeps, a, b) in
  let when_ chain condition value = meth (chain [ condition ]) "then" [ value ] in
  let first = when_ (call ~from:"pl" "when") kept a in
  defined
    name
    ~vectorised_in_r:true
    ~only_numbers:true
    ~r:(call name [ a; b ])
    ~tidypolars:(call ~from:"dplyr" "if_else" [ kept; a; b ])
    ~polars:(when_ (meth first "when") (Not kept) b)
    ~python:(call python [ a; b ])
    ()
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
  [ defined
      "sqrt"
      ~domain:Nonnegative
      ~range:Above_zero_with_argument
      ~vectorised_in_r:true
      ~r:(call "sqrt" [ x ])
      ~polars:(meth x "sqrt" [])
      ~python:(call ~from:"math" "sqrt" [ x ])
      ()
  ; maths "exp" ~range:At_least_zero ~overflows:true
  ; maths "log" ~domain:Positive
  ; maths "log2" ~domain:Positive ~polars:(meth x "log" [ Whole 2 ])
  ; maths "log10" ~domain:Positive
  ; external_
      "str_length"
      [ String ]
      Int
      ~r:(double (call_with "nchar" [ Positional x; Named ("type", Text "chars") ]))
      ~polars:(int64 (meth (Attribute (x, "str")) "len_chars" []))
      ~python:(call "len" [ x ])
      ()
  ; rewritten "str_to_lower" ~polars:"to_lowercase" ~python:(meth x "lower" [])
  ; rewritten "str_to_upper" ~polars:"to_uppercase" ~python:(meth x "upper" [])
  ; rewritten
      "str_trim"
      ~polars:"strip_chars"
      ~python:(meth x "strip" [ Text white_space ])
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
      "floor"
      ~vectorised_in_r:true
      ~r:(call "floor" [ x ])
      ~polars:(meth x "floor" [])
      ~python:(call "float" [ call ~from:"math" "floor" [ x ] ])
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
  ; extreme "pmin" ~python:"min" Less_equal
  ; extreme "pmax" ~python:"max" Greater_equal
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
      ~r:
        (double
           (call_with
              ~from:"lubridate"
              "wday"
              [ Positional x; Named ("week_start", Whole 1) ]))
      ~polars:(int64 (meth (Attribute (x, "dt")) "weekday" []))
      ~python:(meth x "isoweekday" [])
      ()
  ; defined
      "yday"
      ~r:(double (call ~from:"lubridate" "yday" [ x ]))
      ~polars:(int64 (meth (Attribute (x, "dt")) "ordinal_day" []))
      ~python:(Attribute (meth x "timetuple" [], "tm_yday"))
      ()
  ; date_field "year"
  ; date_field "month"
  ; date_field "day"
  ; time_field "hour"
  ; time_field "minute"
  ; time_field "second"
  ]
;;

let named wanted = List.find (fun f -> f.name = wanted) all
let name f = f.name

let signature f =
  Option.map
    (fun (takes, gives) -> List.map Types.single takes, Types.single gives)
    f.signature
;;

let domain f = f.domain
let range f = f.range
let overflows f = f.overflows
let vectorised_in_r f = f.vectorised_in_r
let only_numbers f = f.only_numbers
let native f = f.native
let whole_in_python f = f.whole_in_python
let hashes_in_python f = f.hashes_in_python
let sexp_of_t f = Sexplib0.Sexp.Atom f.name
