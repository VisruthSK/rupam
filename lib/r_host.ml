module C = TransformIR
module T = Types
module R = R_syntax

let reserved =
  [ "if"
  ; "else"
  ; "repeat"
  ; "while"
  ; "function"
  ; "for"
  ; "next"
  ; "break"
  ; "TRUE"
  ; "FALSE"
  ; "NULL"
  ; "Inf"
  ; "NaN"
  ; "NA"
  ; "in"
  ; "c"
  ; "t"
  ; "q"
  ; "T"
  ; "F"
  ; "data"
  ; "list"
  ; "paste0"
  ]
  @ String.split_on_char
      ' '
      "Filter Reduce abs all all_of any anyNA as_tibble attr cast cat ceiling character \
       collect desc distinct double endsWith exp factor filter floor format formatC \
       grepl group_by identical integer item lapply length log log10 log2 logical max \
       mean min mutate nchar pmax pmin print rename replace rev round select seq seq_len \
       sign slice_head sort sqrt startsWith stop structure sum summarise trunc ungroup \
       unique vapply ROOT"
;;

let names root = Host.names root reserved
let is_null a = R.call "is.null" [ a ]

type representation =
  | Atomic of atom
  | Generic
  | Listed

and atom =
  | Real
  | Whole
  | Logical
  | Character
  | Day
  | Clock

let representation (t : T.t) =
  match T.scalar t with
  | Int | Float -> Atomic Real
  | Duration | Period -> Atomic Whole
  | Bool -> Atomic Logical
  | String | Path | Regex -> Atomic Character
  | Date -> Atomic Day
  | Time -> Atomic Clock
  | Var _ -> Generic
  | Tuple _ | Record _ | Table _ | Variant _ | Arrow _ | Nested _ -> Listed
;;

let none t =
  match representation t with
  | Atomic _ -> Dplyr.missing t
  | Generic -> R.Na
  | Listed -> R.Null
;;

let absent t v =
  match representation t with
  | Atomic _ -> R.call "is.na" [ v ]
  | Generic ->
    R.Binary
      ( Either_scalar
      , is_null v
      , R.Binary (Both_scalar, R.call "is.atomic" [ v ], R.call "is.na" [ v ]) )
  | Listed -> is_null v
;;

let empty = function
  | Real -> R.call "double" []
  | Whole -> R.call "integer" []
  | Logical -> R.call "logical" []
  | Character -> R.call "character" []
  | Day -> R.call "as.Date" [ R.call "character" [] ]
  | Clock -> Dplyr.clock (R.call "double" [])
;;

let prototype = function
  | Real | Day | Clock -> R.call "double" [ R.Number "1" ]
  | Whole -> R.call "integer" [ R.Number "1" ]
  | Logical -> R.call "logical" [ R.Number "1" ]
  | Character -> R.call "character" [ R.Number "1" ]
;;

let simplified result each listed =
  match representation result with
  | Atomic Day -> R.call "as.Date" [ each (prototype Day) ]
  | Atomic Clock -> Dplyr.clock (each (prototype Clock))
  | Atomic atom -> each (prototype atom)
  | Generic | Listed -> listed
;;

let converted result listed =
  match representation result with
  | Atomic Real -> R.call "as.numeric" [ listed ]
  | Atomic Whole -> R.call "as.integer" [ listed ]
  | Atomic Logical -> R.call "as.logical" [ listed ]
  | Atomic Character -> R.call "as.character" [ listed ]
  | Atomic Day -> R.call "as.Date" [ R.call "as.numeric" [ listed ] ]
  | Atomic Clock -> Dplyr.clock (R.call "as.numeric" [ listed ])
  | Generic | Listed -> listed
;;

let vector t items =
  match representation t, items with
  | Atomic atom, [] -> empty atom
  | Atomic _, items -> R.call "c" items
  | (Generic | Listed), items -> R.call "list" items
;;

let literal e =
  match R.unlocated e with
  | R.Number s -> Float.of_string_opt s
  | R.Negate x ->
    (match R.unlocated x with
     | R.Number s -> Option.map Float.neg (Float.of_string_opt s)
     | _ -> None)
  | _ -> None
;;

let number x =
  if x < 0. then R.Negate (R.Number (R.number (-.x))) else R.Number (R.number x)
;;

let plus a b =
  match literal a, literal b with
  | Some x, Some y -> number (x +. y)
  | _, Some 0. -> a
  | Some 0., _ -> b
  | _, Some y when y < 0. -> R.Binary (Subtract, a, number (-.y))
  | _ -> R.Binary (Add, a, b)
;;

let minus a b =
  match literal b with
  | Some y -> plus a (number (-.y))
  | None -> R.Binary (Subtract, a, b)
;;

let count n =
  match literal n with
  | Some c when c >= 0. -> R.call "seq_len" [ n ]
  | Some _ -> R.call "integer" []
  | None -> R.call "seq_len" [ R.call "max" [ n; R.Number "0" ] ]
;;

let positions first n =
  match literal first with
  | Some 1. -> count n
  | _ -> plus (count n) (minus first (R.Number "1"))
;;

let width first last = plus (minus last first) (R.Number "1")

let range first last =
  match literal first, literal last with
  | Some a, Some b when a <= b -> R.call "as.numeric" [ R.Binary (Range, first, last) ]
  | Some _, Some _ -> empty Real
  | Some 1., None -> R.call "as.numeric" [ count last ]
  | _ -> positions first (width first last)
;;

let stepped first last step =
  match literal first, literal last, literal step with
  | Some a, Some b, Some s when s <> 0. && (b -. a) *. s >= 0. ->
    R.Call (R.Name "seq", [ R.Positional first; R.Positional last; R.Named ("by", step) ])
  | Some _, Some _, Some s when s <> 0. -> empty Real
  | _ ->
    plus
      first
      (R.Binary
         ( Multiply
         , step
         , minus
             (count
                (plus (R.Binary (Integer_divide, minus last first, step)) (R.Number "1")))
             (R.Number "1") ))
;;

let slice x first last =
  match first, last with
  | None, None -> x
  | None, Some b -> R.qualified "utils" "head" [ R.Positional x; R.Positional b ]
  | Some a, None ->
    (match literal a with
     | Some 1. -> x
     | Some 2. -> R.Index (x, R.Negate (R.Number "1"))
     | Some k when k > 2. -> R.Index (x, R.Negate (count (number (k -. 1.))))
     | _ -> R.Index (x, positions a (width a (R.call "length" [ x ]))))
  | Some a, Some b ->
    (match literal a, literal b with
     | Some 1., _ -> R.qualified "utils" "head" [ R.Positional x; R.Positional b ]
     | Some i, Some j when i <= j -> R.Index (x, R.Binary (Range, a, b))
     | _ -> R.Index (x, positions a (width a b)))
;;

let strict body =
  not
    (C.exists
       (fun (e : C.expr) ->
          match e.node with
          | Constant _ | Variable _ | Unary _ | Convert _ -> false
          | Binary ((And | Or), _, _) -> true
          | Binary _ -> false
          | Builtin
              ( ( Abs
                | Sign
                | Sqrt
                | Exp
                | Log
                | Log2
                | Log10
                | Floor
                | Ceiling
                | Trunc
                | Round
                | Round_digits
                | Lower
                | Upper
                | Trim )
              , _ ) -> false
          | _ -> true)
       body)
;;

let conjunction = function
  | [] -> None
  | first :: rest ->
    Some (List.fold_left (fun a b -> R.Binary (R.Both_scalar, a, b)) first rest)
;;

let builtin (row : Prelude.row) ~types ~result args =
  let typ i = List.nth types i in
  match Dplyr.dates row args with
  | Some e -> e
  | None ->
    (match row, args with
     | Abs, [ a ] -> R.call "abs" [ a ]
     | Sign, [ a ] -> R.call "sign" [ a ]
     | Sqrt, [ a ] -> R.call "sqrt" [ a ]
     | Exp, [ a ] -> R.call "exp" [ a ]
     | Log, [ a ] -> R.call "log" [ a ]
     | Log2, [ a ] -> R.call "log2" [ a ]
     | Log10, [ a ] -> R.call "log10" [ a ]
     | Floor, [ a ] -> R.call "floor" [ a ]
     | Ceiling, [ a ] -> R.call "ceiling" [ a ]
     | Trunc, [ a ] -> R.call "trunc" [ a ]
     | Round, [ a ] -> R.call "round" [ a ]
     | Round_digits, [ a; d ] -> R.call "round" [ a; R.call "as.integer" [ d ] ]
     | Pmin, [ a; b ] -> R.call "min" [ a; b ]
     | Pmax, [ a; b ] -> R.call "max" [ a; b ]
     | Present, [ a ] -> R.Not (absent (typ 0) a)
     | Absent, [ a ] -> absent (typ 0) a
     | Length, [ a ] ->
       Dplyr.double
         (R.Call (R.Name "nchar", [ R.Positional a; R.Named ("type", R.String "chars") ]))
     | Lower, [ a ] -> R.qualified "stringr" "str_to_lower" [ R.Positional a ]
     | Upper, [ a ] -> R.qualified "stringr" "str_to_upper" [ R.Positional a ]
     | Trim, [ a ] -> R.qualified "stringr" "str_trim" [ R.Positional a ]
     | Starts, [ a; b ] -> R.call "startsWith" [ a; b ]
     | Ends, [ a; b ] -> R.call "endsWith" [ a; b ]
     | Detect, [ a; b ] ->
       R.qualified "stringr" "str_detect" [ R.Positional a; R.Positional b ]
     | Size, [ a ] -> Dplyr.double (R.call "length" [ a ])
     | Reverse, [ a ] -> R.call "rev" [ a ]
     | Sorted, [ a ] ->
       R.Call
         ( R.Name "sort"
         , [ R.Positional a
           ; R.Named ("na.last", R.Logical true)
           ; R.Named ("method", R.String "radix")
           ] )
     | Deduplicate, [ a ] -> R.call "unique" [ a ]
     | Map_each, [ a; f ] ->
       simplified
         result
         (fun prototype -> R.call "vapply" [ a; f; prototype ])
         (R.call "lapply" [ a; f ])
     | Retain, [ a; f ] -> R.call "Filter" [ f; a ]
     | Fold, [ a; init; f ] -> R.call "Reduce" [ f; a; init ]
     | Sequence, [ a; b; s ] -> stepped a b s
     | _ -> invalid_arg "Wrong arguments to a builtin")
;;

let operator : Syntax.binary -> R.operator = function
  | Add -> Add
  | Sub -> Subtract
  | Mul -> Multiply
  | Div -> Divide
  | Mod -> Modulo
  | Power -> Power
  | Less -> Less
  | Greater -> Greater
  | Less_equal -> Less_equal
  | Greater_equal -> Greater_equal
  | Equal -> Equal
  | Not_equal -> Not_equal
  | Approx -> invalid_arg "~= lowers through approximately"
  | And -> Both_scalar
  | Or -> Either_scalar
;;

let checked names v = if Host.checked names then R.call "rp_finite" [ v ] else v

let constant : C.constant -> R.expr = function
  | Int i | Number i -> Dplyr.integer i
  | Float f -> R.Number (R.number f)
  | Text s | Path s -> R.String s
  | Bool b -> R.Logical b
  | Date d -> R.call "as.Date" [ R.String (Calendar.to_iso d) ]
  | Time t -> Dplyr.clock (R.Number (string_of_int t))
  | Regex s -> R.String s
;;

module Make (Tables : Dplyr.TABLES) = struct
  module D = Dplyr.Make (Tables)

  let rec value names (e : C.expr) = R.Located (e.span, node names e)

  and node names (e : C.expr) : R.expr =
    let go = value names in
    let name id = R.Name (Host.name names id) in
    match e.node with
    | Constant c -> constant c
    | Absent -> none e.typ
    | Variable { stamp = 0; name } ->
      (match Prelude.find name, T.repr e.typ.base with
       | Some (Row row), Arrow (params, result) ->
         let ps = List.mapi (fun i _ -> "x" ^ string_of_int (i + 1)) params in
         R.Function
           (ps, builtin row ~types:params ~result (List.map (fun p -> R.Name p) ps))
       | _ -> R.Name name)
    | Variable id -> name id
    | Builtin (Absolute, [ { node = Constant (Path location); _ } ]) ->
      Dplyr.file_path names location
    | Builtin (row, args) ->
      builtin
        row
        ~types:(List.map (fun (a : C.expr) -> a.typ) args)
        ~result:e.typ
        (List.map go (Host.patterns Icu row args))
    | Unary (Not, x) -> R.Not (go x)
    | Unary (Negate, x) -> R.Negate (go x)
    | Binary (Approx, a, b) -> Dplyr.approximately (go a) (go b)
    | Binary (((Add | Sub | Mul) as op), a, b)
      when Host.checked names && Host.integer a && Host.integer b ->
      R.call "rp_int" [ R.Binary (operator op, go a, go b) ]
    | Binary (op, a, b) ->
      Option.value
        (Dplyr.date_arithmetic
           ~add_months:Dplyr.add_months
           ~add_days:Dplyr.add_days
           op
           a.typ
           b.typ
           (go a)
           (go b))
        ~default:(R.Binary (operator op, go a, go b))
    | Convert x -> go x
    | Lift (bound, body)
      when strict body
           && List.for_all
                (fun (_, (x : C.expr)) ->
                   match representation x.typ with
                   | Atomic _ -> true
                   | Generic | Listed -> false)
                bound -> go (Dialect.lifted bound body)
    | Lift (bound, body) ->
      let tests = List.map (fun (id, (x : C.expr)) -> absent x.typ (name id)) bound in
      let test =
        List.fold_left
          (fun a b -> R.Binary (R.Either_scalar, a, b))
          (List.hd tests)
          (List.tl tests)
      in
      R.Block
        ( List.map (fun (id, x) -> Host.name names id, go x) bound
        , R.If (test, none e.typ, go body) )
    | Each (bound, body) ->
      let f = R.Function (List.map (fun (id, _) -> Host.name names id) bound, go body) in
      (match List.map (fun (_, x) -> go x) bound with
       | [ xs ] ->
         simplified
           e.typ
           (fun prototype -> R.call "vapply" [ xs; f; prototype ])
           (R.call "lapply" [ xs; f ])
       | vectors ->
         converted
           e.typ
           (R.call (if Host.checked names then "rp_each" else "Map") (f :: vectors)))
    | If (c, a, b) -> R.If (go c, go a, go b)
    | Coalesce (a, _) when not (T.is_optional a.typ) -> go a
    | Coalesce (a, b) when Option.is_some (T.vector_element a.typ) ->
      let value = go a in
      R.call "replace" [ value; absent a.typ value; go b ]
    | Coalesce (a, b) ->
      let value = go a in
      R.If (absent a.typ value, go b, value)
    | Require x | Guarded (_, x) -> go x
    | Match (subject, arms) -> match_ names subject arms
    | Lambda (ids, body) -> R.Function (List.map (Host.name names) ids, go body)
    | Apply (f, args) -> R.Call (go f, List.map (fun a -> R.Positional (go a)) args)
    | Call { helper; args; body = None; _ } ->
      R.Call
        ( go { e with node = Variable helper }
        , List.map (fun a -> R.Positional (go a)) args )
    | Call _ -> invalid_arg "A helper call reached the R host before lowering"
    | Construct (tag, args) ->
      let shapes = `List (List.map (fun (a : C.expr) -> Host.descriptor a.typ) args) in
      R.Call
        ( R.Name "structure"
        , [ R.Positional (R.call "list" (List.map go args))
          ; R.Named ("tag", R.String tag)
          ; R.Named ("shapes", R.String (Yojson.Basic.to_string shapes))
          ] )
    | Let (id, v, body) -> R.Block ([ Host.name names id, go v ], go body)
    | Tuple xs -> R.call "list" (List.map go xs)
    | List xs -> vector e.typ (List.map go xs)
    | Sequence (a, b) -> range (go a) (go b)
    | Element (x, i) when Host.checked names ->
      R.call "rp_element" [ go x; Option.fold ~none:R.Null ~some:go i ]
    | Element (x, i) ->
      let x = go x in
      R.Element (x, Option.fold ~none:(R.call "length" [ x ]) ~some:go i)
    | Slice (x, a, b) when Host.checked names ->
      R.call
        "rp_slice"
        [ go x; Option.fold ~none:R.Null ~some:go a; Option.fold ~none:R.Null ~some:go b ]
    | Slice (x, a, b) -> slice (go x) (Option.map go a) (Option.map go b)
    | Record fields ->
      R.Call (R.Name "list", List.map (fun (n, x) -> R.Named (n, go x)) fields)
    | Field (x, n) -> R.Element (go x, R.String n)
    | Member (x, set) ->
      (match representation set.typ with
       | Atomic _ when T.is_optional x.typ || T.is_optional set.typ ->
         R.call "any" [ R.Binary (Equal, go x, go set) ]
       | Atomic _ -> R.Binary (In_set, go x, go set)
       | Generic | Listed ->
         R.call
           "any"
           [ R.call
               "vapply"
               [ go set
               ; R.Function ([ "rp_item" ], R.call "identical" [ R.Name "rp_item"; go x ])
               ; R.Logical true
               ]
           ])
    | Text pieces ->
      R.call
        "paste0"
        (List.map
           (function
             | C.Fixed s -> R.String s
             | Shown (x, Some spec) ->
               (match Host.date_picture x spec with
                | Some picture -> R.call "format" [ go x; R.String picture ]
                | None -> Dplyr.format_number (go x) (Host.number_format x spec))
             | Shown (x, None) ->
               (match T.repr (T.scalar x.typ) with
                | String | Path -> go x
                | Int -> Dplyr.integer_text (go x)
                | Float -> R.call "rp_float" [ go x ]
                | Bool -> R.If (go x, R.String "TRUE", R.String "FALSE")
                | Time -> R.call "rp_clock" [ go x ]
                | _ -> R.call "rp_dynamic" [ go x ]))
           pieces)
    | Table t -> D.table names t
    | Foreign (m, f, _) ->
      Diagnostic.fail
        ~span:e.span
        Dialect_capability
        ("R target cannot execute the Python capability " ^ m ^ "." ^ f)
    | Reduce (r, C.Decided policy, x) when C.shape x = Scalar ->
      Dplyr.vector_reduction ~checked:(Host.checked names) r policy x (go x)
    | Column _ | Reduce _ | Count ->
      Diagnostic.fail
        ~span:e.span
        Column_required
        "A column expression needs a table verb"

  and match_ names subject arms =
    let go = value names in
    let rec pattern ?(typ = T.fresh 0) path
      : C.pattern -> R.expr list * (C.id * R.expr) list
      = function
      | Wildcard -> [], []
      | Bind id -> [], [ id, path ]
      | Named (id, p) ->
        let tests, bound = pattern ~typ path p in
        tests, (id, path) :: bound
      | Missing -> [ absent typ path ], []
      | Present p ->
        let tests, bound = pattern ~typ path p in
        R.Not (absent typ path) :: tests, bound
      | Equals c -> [ R.call "isTRUE" [ R.Binary (Equal, path, constant c) ] ], []
      | Between (low, high) ->
        ( Option.to_list
            (Option.map
               (fun (l, closed) ->
                  R.Binary ((if closed then Less_equal else Less), constant l, path))
               low)
          @ Option.to_list
              (Option.map
                 (fun (h, closed) ->
                    R.Binary ((if closed then Less_equal else Less), path, constant h))
                 high)
        , [] )
      | Tag (tag, ps) ->
        let tests, bound = elements path ps in
        ( R.call "identical" [ R.call "attr" [ path; R.String "tag" ]; R.String tag ]
          :: tests
        , bound )
      | Elements ps -> elements path ps
      | Fields fields ->
        [], List.map (fun (n, id) -> id, R.Element (path, R.String n)) fields
      | Either alternatives ->
        let each = List.map (pattern ~typ path) alternatives in
        let bound = snd (List.hd each) in
        (match List.map (fun (tests, _) -> conjunction tests) each with
         | tests when List.mem None tests -> [], bound
         | first :: rest ->
           ( [ List.fold_left
                 (fun a b -> R.Binary (Either_scalar, a, Option.get b))
                 (Option.get first)
                 rest
             ]
           , bound )
         | [] -> [], bound)
    and elements path ps =
      let tests, bound =
        List.mapi
          (fun i p -> pattern (R.Element (path, R.Number (string_of_int (i + 1)))) p)
          ps
        |> List.split
      in
      List.concat tests, List.concat bound
    in
    let subject_name = "rp_subject" in
    let branch (arm : C.arm) rest =
      let tests, bound = pattern ~typ:subject.typ (R.Name subject_name) arm.pattern in
      let bind body =
        match bound with
        | [] -> body
        | _ -> R.Block (List.map (fun (id, path) -> Host.name names id, path) bound, body)
      in
      let tests = tests @ Option.to_list (Option.map (fun g -> bind (go g)) arm.guard) in
      let body = bind (go arm.body) in
      match conjunction tests with
      | None -> body
      | Some test -> R.If (test, body, rest)
    in
    R.Call
      ( R.Function
          ( [ subject_name ]
          , List.fold_right
              branch
              arms
              (R.call "stop" [ R.String "Non-exhaustive match" ]) )
      , [ R.Positional (go subject) ] )
  ;;

  let show names (e : C.expr) =
    match e.node with
    | Table t -> R.call "print" [ R.call "as_tibble" [ D.table names t ] ]
    | _ ->
      R.Call
        ( R.Name "cat"
        , [ R.Positional
              (R.call
                 "rp_show"
                 [ checked names (value names e)
                 ; R.String (Yojson.Basic.to_string (Host.descriptor e.typ))
                 ])
          ; R.Positional (R.String "\n")
          ; R.Named ("sep", R.String "")
          ] )
  ;;

  let statement names : C.item -> R.statement option = function
    | Define (id, e) ->
      let v =
        match e.node with
        | Lambda _ | Table _ -> value names e
        | _ -> checked names (value names e)
      in
      Some (R.Assign (Host.name names id, v))
    | Variant _ -> None
    | Show e -> Some (R.Expression (show names e))
    | Write (e, path) ->
      (match e.node with
       | Table t -> Some (R.Expression (D.write names t ~path))
       | _ -> None)
  ;;

  let statements names items = List.filter_map (statement names) items

  let here_root =
    R.Verbatim
      (Printf.sprintf
         "ROOT <- (function() {\n\
         \  directory <- getwd()\n\
         \  repeat {\n\
         \    if (any(file.exists(file.path(directory, c(%s)))) ||\n\
         \      any(endsWith(list.files(directory), %S))) {\n\
         \      return(directory)\n\
         \    }\n\
         \    parent <- dirname(directory)\n\
         \    if (parent == directory) {\n\
         \      return(getwd())\n\
         \    }\n\
         \    directory <- parent\n\
         \  }\n\
          })()"
         (String.concat ", " (List.map (Printf.sprintf "%S") Location.here_markers))
         Location.here_suffix)
  ;;

  let script root items =
    let names = names root in
    let body = statements names items in
    let body =
      match Host.found_root names with
      | Some Project ->
        R.Expression (R.qualified "here" "i_am" [ R.Positional (R.String "rupam.toml") ])
        :: body
      | Some Here -> here_root :: body
      | Some (Resolved _) | None -> body
    in
    let adapters = Adapters.r ^ if C.tabular items then Tables.adapters else "" in
    let code = fst (R.program body) in
    R.program (R.Verbatim (Preamble.used adapters code) :: body)
  ;;

  let result names (t : C.table) ~path =
    R.Expression
      (R.call
         "cat"
         [ R.call
             "rp_result"
             [ D.table names t; R.String path; R.strings (Dplyr.integer_columns t) ]
         ])
  ;;

  let table = D.table
end
