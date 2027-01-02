module C = Program
module T = Ground
module R = R_syntax
open R_range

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
       grepl group_by identical integer item lapply length log log10 log2 logical match \
       max mean min mutate nchar nrow pmax pmin print prod pull rename replace rev round \
       select seq seq_len sign slice_head sort sqrt startsWith stop structure sum \
       summarise trunc ungroup unique vapply"
;;

let names ?digits root = Host.names ?digits root reserved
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
  | Parameter _ -> Generic
  | Tuple _ | Record _ | Table _ | Variant _ | Enum _ | Newtype _ | Arrow _ | Nested _ ->
    Listed
;;

let none t =
  match representation t with
  | Atomic _ -> Dplyr.missing t
  | Generic -> R.Na
  | Listed -> R.Null
;;

let absent t v =
  match representation t, T.scalar t with
  | Atomic _, _
  | ( Generic
    , Parameter { kind = Comparable | Number | Date_or_duration | Date_or_period; _ } ) ->
    R.call "is.na" [ v ]
  | Generic, _ ->
    R.Binary
      ( Either_scalar
      , is_null v
      , R.Binary (Both_scalar, R.call "is.atomic" [ v ], R.call "is.na" [ v ]) )
  | Listed, _ -> is_null v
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
          | Constant _ | Variable _ | Unary _ | Convert _ | Nominal _ -> false
          | Binary ((And | Or), _, _) -> true
          | Binary _ -> false
          | Invoke (f, _, _) -> not (Function.vectorised_in_r f)
          | Builtin (row, _) -> not (Prelude.arithmetic row)
          | _ -> true)
       body)
;;

(* R stores Int and Float alike, so converting an element leaves it as it is. *)
let rec only_converts (id : C.id) (e : C.expr) =
  match e.node with
  | Variable v -> v.stamp = id.stamp
  | Convert x | Nominal x -> only_converts id x
  | Lift ([ (v, x) ], body) -> only_converts id x && only_converts v body
  | _ -> false
;;

(* Arithmetic that R runs on whole vectors. A session checks each element. *)
let vectorised names bound body =
  let numeric (t : T.t) =
    match T.scalar t with
    | Int | Float -> true
    | _ -> false
  in
  let rec arithmetic (e : C.expr) =
    numeric e.typ
    &&
    match e.node with
    | Constant _ | Variable _ -> true
    | Unary (Negate, x) | Convert x | Nominal x -> arithmetic x
    | Binary ((Add | Sub | Mul | Div | Mod | Power), a, b) -> arithmetic a && arithmetic b
    | Builtin (row, xs) -> Prelude.arithmetic row && List.for_all arithmetic xs
    | Invoke (f, _, xs) -> Function.vectorised_in_r f && List.for_all arithmetic xs
    | Lift (bound, body) ->
      List.for_all (fun (_, x) -> arithmetic x) bound && arithmetic body
    | _ -> false
  in
  let simple (_, (xs : C.expr)) =
    match xs.node with
    | Variable _ -> true
    | _ -> false
  in
  (not (Host.checked names)) && List.for_all simple bound && arithmetic body
;;

let conjunction = function
  | [] -> None
  | first :: rest ->
    Some (List.fold_left (fun a b -> R.Binary (R.Both_scalar, a, b)) first rest)
;;

let builtin (row : Prelude.row) ~checked ~types ~result args =
  let typ i = List.nth types i in
  match Dplyr.scalars row args with
  | Some e -> e
  | None ->
    (match row, args with
     | Pmin, [ a; b ] -> R.call "min" [ a; b ]
     | Pmax, [ a; b ] -> R.call "max" [ a; b ]
     | Present, [ a ] -> R.Not (absent (typ 0) a)
     | Absent, [ a ] -> absent (typ 0) a
     | Parse (Primitive_text kind, invalid), [ a ] ->
       Dplyr.primitive_value ~checked kind invalid a
     | Sorted, [ a ] ->
       R.Call
         ( R.Name "sort"
         , [ R.Positional a
           ; R.Named ("na.last", R.Logical true)
           ; R.Named ("method", R.String "radix")
           ] )
     | Map_each, [ a; f ] ->
       simplified
         result
         (fun prototype -> R.call "vapply" [ a; f; prototype ])
         (R.call "lapply" [ a; f ])
     | Retain, [ a; f ] -> R.call "Filter" [ f; a ]
     | Accumulate, [ a; init; f ] -> R.call "Reduce" [ f; a; init ]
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
let dated names v = if Host.checked names then R.call "rp_date" [ v ] else v

let in_domain names (e : C.expr) go =
  let broken : Fact.domain -> R.operator = function
    | Nonzero -> Equal
    | Nonnegative -> Less
    | Positive -> Less_equal
  in
  let domain_of = Host.unproven_domain names e in
  fun x ->
    match domain_of x with
    | None -> go x
    | Some (domain, violation) ->
      R.call
        "rp_domain"
        [ go x
        ; R.Function ([ "rp_x" ], R.Binary (broken domain, R.Name "rp_x", R.Number "0"))
        ; R.String violation
        ]
;;

let structural (t : T.t) =
  t.shape = Some Vector
  ||
  match representation t with
  | Atomic _ -> false
  | Generic | Listed -> true
;;

let concatenated pieces =
  let rec joined = function
    | R.String a :: R.String b :: rest -> joined (R.String (a ^ b) :: rest)
    | piece :: rest -> piece :: joined rest
    | [] -> []
  in
  match joined pieces with
  | [ (R.String _ as text) ] -> text
  | pieces -> R.call "paste0" pieces
;;

let separated first last pieces =
  let rec commas = function
    | piece :: (_ :: _ as rest) -> piece @ (R.String ", " :: commas rest)
    | [ piece ] -> piece
    | [] -> []
  in
  (R.String first :: commas pieces) @ [ R.String last ]
;;

let level_names levels = R.call "c" (List.map (fun level -> R.String level) levels)

let position levels v =
  let index tag rest =
    List.find_index (String.equal tag) levels
    |> Option.fold ~none:rest ~some:(fun i -> R.Number (string_of_int (i + 1)))
  in
  let looked_up = R.call "match" [ v; level_names levels ] in
  match R.unlocated v with
  | R.String tag -> index tag looked_up
  | _ -> looked_up
;;

let named_once name v body =
  match R.unlocated v with
  | R.Name _ -> body v
  | _ -> R.Call (R.Function ([ name ], body (R.Name name)), [ R.Positional v ])
;;

let rec pieces digits (shape : Host.display) v =
  let around first last = [ R.String first; v; R.String last ] in
  match shape with
  | Integer -> [ Dplyr.integer_text v ]
  | Floating -> [ R.call "rp_float" [ v; digits ] ]
  | Quoted -> [ R.call "rp_quote" [ v ] ]
  | Boolean -> [ R.If (v, R.String "TRUE", R.String "FALSE") ]
  | Date -> [ R.String "d\""; Dplyr.date_text v; R.String "\"" ]
  | Time -> [ R.String "t\""; R.call "as.character" [ v ]; R.String "\"" ]
  | Regex -> around "r\"" "\""
  | Duration -> around "days(" ")"
  | Period -> around "months(" ")"
  | Enumerated -> [ v ]
  | Wrapped (name, value) ->
    (R.String (name ^ "(") :: pieces digits value v) @ [ R.String ")" ]
  | Function -> [ R.String "<function>" ]
  | Dynamic | Option Dynamic -> [ R.call "rp_dynamic" [ v; digits ] ]
  | Option inner ->
    let missing =
      match inner with
      | List _ | Tuple _ | Record _ | Function -> is_null v
      | _ -> R.call "is.na" [ v ]
    in
    [ R.If (missing, R.String "None", concatenated (pieces digits inner v)) ]
  | List element ->
    let items =
      R.call
        "vapply"
        [ v
        ; R.Function ([ "item" ], written digits element (R.Name "item"))
        ; R.String ""
        ]
    in
    [ R.String "["
    ; R.Call (R.Name "paste", [ R.Positional items; R.Named ("collapse", R.String ", ") ])
    ; R.String "]"
    ]
  | Tuple elements ->
    separated
      "("
      ")"
      (List.mapi
         (fun i element ->
            pieces digits element (R.Element (v, R.Number (string_of_int (i + 1)))))
         elements)
  | Record fields ->
    separated
      "{"
      "}"
      (List.map
         (fun (name, field) ->
            R.String (name ^ " = ") :: pieces digits field (R.Element (v, R.String name)))
         fields)

and written digits shape v =
  match shape with
  | Host.Option _ | Tuple _ | Record _ ->
    named_once "value" v (fun v -> concatenated (pieces digits shape v))
  | _ -> concatenated (pieces digits shape v)
;;

let converter = function
  | Real | Whole | Day | Clock -> "as.numeric"
  | Logical -> "as.logical"
  | Character -> "as.character"
;;

let rec equal (t : T.t) a b =
  let fields parts =
    match
      List.map (fun (t, key) -> equal t (R.Element (a, key)) (R.Element (b, key))) parts
    with
    | [] -> R.Logical true
    | first :: rest ->
      List.fold_left (fun both part -> R.Binary (Both_scalar, both, part)) first rest
  in
  let plain = t.shape <> Some Vector && not (T.is_optional t) in
  match t.base with
  | Nested t when plain -> equal t a b
  | Tuple parts when plain ->
    fields (List.mapi (fun i t -> t, R.Number (string_of_int (i + 1))) parts)
  | Record row when plain && row.rest = None ->
    fields (List.map (fun (n, t) -> t, R.String n) row.fields)
  | _ when plain && not (structural t) -> R.Binary (Equal, a, b)
  | _ ->
    (match representation t, t.shape with
     | Atomic atom, Some shape when not (shape = Vector && T.is_optional t) ->
       let bare v = R.call (converter atom) [ v ] in
       R.call "identical" [ bare a; bare b ]
     | _ -> R.call "rp_equal" [ a; b ])
;;

let equal t a b =
  match t.T.base with
  | Tuple _ | Record _ ->
    named_once "left" a (fun a -> named_once "right" b (fun b -> equal t a b))
  | _ -> equal t a b
;;

let byte_order = {|invisible(Sys.setlocale("LC_COLLATE", "C"))|}

module Make (Tables : Dplyr.TABLES) = struct
  module D = Dplyr.Make (Tables)

  let texts_of_enums (t : C.table) table =
    match List.filter (fun (_, typ) -> T.levels typ <> None) t.schema with
    | [] -> table
    | columns ->
      let text (name, _) = R.Named (name, R.call "as.character" [ R.Column name ]) in
      R.pipe table (R.Call (R.Name "mutate", List.map text columns))
  ;;

  let rec value names (e : C.expr) = R.Located (e.span, node names e)

  and node names (e : C.expr) : R.expr =
    let go = value names in
    let name id = R.Name (Host.name names id) in
    match e.node with
    | Constant c -> Dplyr.constant c
    | Absent -> none e.typ
    | Variable { stamp = 0; name } ->
      let lambda params body =
        let ps = List.mapi (fun i _ -> "x" ^ string_of_int (i + 1)) params in
        R.Function (ps, body (List.map (fun p -> R.Name p) ps))
      in
      (match Prelude.find name, e.typ.base with
       | Some (Row row), Arrow (params, result) ->
         lambda params (builtin row ~checked:(Host.checked names) ~types:params ~result)
       | Some (Library f), Arrow (params, _) ->
         lambda params (fun args -> Dplyr.filled args (Function.native f).r)
       | _ -> R.Name name)
    | Variable id -> name id
    | Absolute_path location -> Dplyr.file_path names location
    | Builtin (Parse (Date_text, invalid), [ s; { node = Constant (Picture p); _ } ]) ->
      let text = go s in
      let day = Dplyr.parse_date text p in
      dated
        names
        (match invalid with
         | Fails -> Dplyr.parsed_value ~checked:(Host.checked names) Date_text text day
         | Is_missing -> day)
    | Builtin (Parse ((Stored_value [] as expected), _), [ x ]) ->
      let missing = R.call "as.character" [ R.Name "NA" ] in
      Dplyr.parsed_value ~checked:(Host.checked names) expected (go x) missing
    | Builtin (Parse ((Stored_value mapping as expected), invalid), [ x ]) ->
      let levels = Host.stored e.span mapping in
      let checked = Host.checked names in
      let value = go x in
      if invalid = Fails && (not checked) && Host.stored_as_named levels
      then value
      else (
        let stored = R.call "c" (List.map (fun (_, s) -> Dplyr.constant s) levels) in
        let named =
          R.Index (level_names (List.map fst levels), R.call "match" [ value; stored ])
        in
        match invalid with
        | Fails -> Dplyr.parsed_value ~checked expected value named
        | Is_missing -> named)
    | Builtin (Sorted, [ x ]) when T.levels x.typ <> None ->
      let levels = Option.get (T.levels x.typ) in
      R.Index
        ( level_names levels
        , R.Call
            ( R.Name "sort"
            , [ R.Positional (position levels (go x))
              ; R.Named ("na.last", R.Logical true)
              ] ) )
    | Builtin ((Replace _ as row), args) ->
      let x, every, r = Option.get (Host.replacement row args) in
      let x = go x in
      let changed () =
        R.Function
          ( List.map (fun (id, _) -> Host.name names id) (Replacement.fields r)
          , go (Replacement.body r) )
      in
      let numbers =
        List.map (fun (_, n) -> Dplyr.group_number r n) (Replacement.fields r)
      in
      (match Dplyr.replacement_text ~dialect:Icu r with
       | Some text -> Dplyr.replaced_text ~dialect:Icu ~every x r text
       | None when every ->
         let found = R.Name "rp_found" in
         let column i = R.Matrix_column (found, i + 1) in
         let values =
           match numbers with
           | [] -> R.call "rep" [ go (Replacement.body r); R.call "nrow" [ found ] ]
           | _ ->
             R.call
               "as.character"
               [ R.call "mapply" (changed () :: List.map column numbers) ]
         in
         let one matches = R.Element (matches, R.Number "1") in
         R.Call
           ( R.Function
               ( [ "rp_found" ]
               , Dplyr.pasted
                   ~collapse:""
                   [ one (Dplyr.between_matches x r); R.call "c" [ values; R.String "" ] ]
               )
           , [ R.Positional (one (Dplyr.all_matches x r)) ] )
       | None ->
         let around = Dplyr.around_match r in
         let part = Dplyr.extracted x around in
         let value =
           match numbers with
           | [] -> go (Replacement.body r)
           | _ ->
             R.Call (changed (), List.map (fun i -> R.Positional (part (i + 1))) numbers)
         in
         R.If
           ( R.call "is.na" [ part 1 ]
           , x
           , Dplyr.pasted [ part 1; value; part (Dplyr.after_match r) ] ))
    | Builtin (row, args) ->
      builtin
        row
        ~checked:(Host.checked names)
        ~types:(List.map (fun (a : C.expr) -> a.typ) args)
        ~result:e.typ
        (List.map (in_domain names e go) (Host.patterns Icu row args))
    | Invoke (f, _, args) ->
      Dplyr.filled (List.map (in_domain names e go) args) (Function.native f).r
    | Unary (Not, x) -> R.Not (go x)
    | Unary (Negate, x) -> R.Negate (go x)
    | Binary (Approx, a, b) -> Dplyr.approximately (go a) (go b)
    | Binary (((Add | Sub | Mul) as op), a, b)
      when Host.checked names && Host.integer a && Host.integer b ->
      R.call "rp_int" [ R.Binary (operator op, go a, go b) ]
    | Binary (((Less | Less_equal | Greater | Greater_equal) as op), a, b)
      when T.levels a.typ <> None ->
      let position = position (Option.get (T.levels a.typ)) in
      R.Binary (operator op, position (go a), position (go b))
    | Binary (Equal, a, b) when structural a.typ -> equal a.typ (go a) (go b)
    | Binary (Not_equal, a, b) when structural a.typ -> R.Not (equal a.typ (go a) (go b))
    | Binary (Power, a, b) when Host.unproven names e <> [] ->
      R.call "rp_power" [ go a; go b; R.String (Fact.violation_text (Fact.Power (a, b))) ]
    | Binary (op, a, b) ->
      let go = in_domain names e go in
      (match
         Dplyr.date_arithmetic
           ~add_months:Dplyr.add_months
           ~add_days:Dplyr.add_days
           op
           a.typ
           b.typ
           (go a)
           (go b)
       with
       | Some v when T.scalar e.typ = Date -> dated names v
       | Some v -> v
       | None -> R.Binary (operator op, go a, go b))
    | Convert x ->
      (match T.scalar x.typ, T.scalar e.typ with
       | Bool, _ -> Dplyr.double (go x)
       | Float, Int when Host.checked names -> R.call "rp_whole" [ go x ]
       | _ -> go x)
    | Nominal x -> go x
    | Lift (bound, body)
      when strict body
           && List.for_all
                (fun (_, (x : C.expr)) ->
                   match representation x.typ with
                   | Atomic _ -> true
                   | Generic | Listed -> false)
                bound -> go (Dialect.lifted bound body)
    | Lift (bound, body) ->
      Host.bind names bound;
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
    | Each ([ (id, xs) ], body) when only_converts id body -> go xs
    | Each (bound, body) when vectorised names bound body ->
      go (List.fold_left (fun body (id, xs) -> C.replace [ id, xs ] body) body bound)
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
    | Coalesce (a, b) ->
      let value = go a in
      R.If (absent a.typ value, go b, value)
    | Require x -> go x
    | Match (subject, arms) -> match_ names subject arms
    | Lambda (ids, body) ->
      (match C.called ids body with
       | Some helper when not (Host.needs_inline names body) ->
         go (C.remake e (Variable helper))
       | _ -> R.Function (List.map (Host.name names) ids, go body))
    | Apply (f, args) -> R.Call (go f, List.map (fun a -> R.Positional (go a)) args)
    | Call { inline = body; _ } when Host.needs_inline names body -> go body
    | Call { helper; args; _ } ->
      R.Call
        (go (C.remake e (Variable helper)), List.map (fun a -> R.Positional (go a)) args)
    | Construct (tag, []) when T.levels e.typ <> None -> R.String tag
    | Construct (tag, args) ->
      let shapes =
        `List (List.map (fun (a : C.expr) -> Host.descriptor (Host.display a.typ)) args)
      in
      R.Call
        ( R.Name "structure"
        , [ R.Positional (R.call "list" (List.map go args))
          ; R.Named ("tag", R.String tag)
          ]
          @
          if Host.prints_natively names
          then []
          else [ R.Named ("shapes", R.String (Yojson.Basic.to_string shapes)) ] )
    | Let (id, v, body) ->
      Host.bind names [ id, v ];
      R.Block ([ Host.name names id, go v ], go body)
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
               ; R.Function ([ "rp_item" ], R.call "rp_equal" [ R.Name "rp_item"; go x ])
               ; R.Logical true
               ]
           ])
    | Text pieces ->
      R.call
        "paste0"
        (List.concat_map
           (function
             | C.Fixed s -> [ R.String s ]
             | Shown (x, Some (Date_picture p)) -> Dplyr.format_date (go x) p
             | Shown (x, Some (Number_format spec)) ->
               [ Dplyr.format_number (go x) (Host.number_format x spec) ]
             | Shown (x, None) ->
               [ (match T.scalar x.typ with
                  | String | Path | Regex -> go x
                  | Int -> Dplyr.integer_text (go x)
                  | Float -> R.call "rp_float" [ go x ]
                  | Bool -> R.If (go x, R.String "TRUE", R.String "FALSE")
                  | Date -> Dplyr.date_text (go x)
                  | Time -> R.call "as.character" [ go x ]
                  | _ -> R.call "rp_dynamic" [ go x ])
               ])
           (Host.inserted_text pieces))
    | Embedded (Transform (Table t)) -> D.table ~scalar:(value names) names t
    | Embedded (Transform (Lookup t)) ->
      named_once
        "row"
        (texts_of_enums t (D.tibble ~scalar:(value names) names t))
        (fun row ->
           R.If
             ( R.Binary (Equal, R.call "nrow" [ row ], R.Number "0")
             , R.Null
             , R.call "as.list" [ row ] ))
    | Embedded (Transform (Pull t)) ->
      let pulled = R.call "pull" [ D.tibble ~scalar:(value names) names t ] in
      if T.levels e.typ = None then pulled else R.call "as.character" [ pulled ]
    | Foreign (m, f, _) ->
      Diagnostic.fail
        ~span:e.span
        Dialect_capability
        ("R target cannot execute the Python capability " ^ m ^ "." ^ f)
    | Window (Shift { positions; input; default }, []) when C.shape e = Scalar ->
      R.qualified
        "dplyr"
        (if positions < 0 then "lead" else "lag")
        ([ R.Positional (go input)
         ; R.Named ("n", R.Number (string_of_int (abs positions)))
         ]
         @ Option.to_list (Option.map (fun d -> R.Named ("default", go d)) default))
    | Window (((Ranking { input; decision; _ } | Running { input; decision; _ }) as w), [])
      when C.shape e = Scalar ->
      let checked = Host.checked names in
      let x = R.Name "rp_x" in
      let checks =
        if checked && C.decided decision = Fail && T.is_optional input.typ
        then [ "rp_x", R.call "rp_complete" [ x ] ]
        else []
      in
      let checks, result =
        match w with
        | Ranking { ties; _ } -> checks, Dplyr.ranking ~vector:true ties input decision x
        | Running { average; _ } ->
          let skips = T.is_optional input.typ && C.decided decision <> Keep in
          let total =
            if C.decided decision = Keep
            then
              R.call
                "rp_int"
                [ Dplyr.running
                    ~vector:true
                    ~average:false
                    ~skips:false
                    (R.call "abs" [ x ])
                ]
            else R.call "rp_int_sum" [ x ]
          in
          let checks =
            if not checked
            then checks
            else if Host.integer input
            then checks @ [ "rp_total", total ]
            else if average
            then (
              let sum = Dplyr.running ~vector:true ~average:false ~skips x in
              checks @ [ "rp_total", R.call "rp_finite" [ sum ] ])
            else checks
          in
          let result = Dplyr.running ~vector:true ~average ~skips x in
          checks, if checked then R.call "rp_finite" [ result ] else result
        | _ -> assert false
      in
      R.Call
        ( R.Function ([ "rp_x" ], R.Block (checks, result))
        , [ R.Positional
              (Option.fold (T.levels input.typ) ~none:Fun.id ~some:position (go input))
          ] )
    | Reduce ((Fold (Least | Greatest) as r), C.Decided policy, x)
      when C.shape x = Scalar && T.levels x.typ <> None ->
      let levels = Option.get (T.levels x.typ) in
      R.Index
        ( level_names levels
        , Dplyr.vector_reduction
            ~checked:(Host.checked names)
            r
            policy
            x
            (position levels (go x)) )
    | Reduce (r, C.Decided policy, x) when C.shape x = Scalar ->
      Dplyr.vector_reduction ~checked:(Host.checked names) r policy x (go x)
    | Column _ | Reduce _ | Rowwise _ | Window _ | Count ->
      Diagnostic.fail
        ~span:e.span
        Column_required
        "A column expression needs a table verb"

  and match_ names subject arms =
    let go = value names in
    let rec pattern ?(typ = T.anything) path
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
      | Equals c -> [ R.call "isTRUE" [ R.Binary (Equal, path, Dplyr.constant c) ] ], []
      | Level tag -> [ R.call "isTRUE" [ R.Binary (Equal, path, R.String tag) ] ], []
      | Between (low, high) ->
        ( Option.to_list
            (Option.map
               (fun (l, closed) ->
                  R.Binary ((if closed then Less_equal else Less), Dplyr.constant l, path))
               low)
          @ Option.to_list
              (Option.map
                 (fun (h, closed) ->
                    R.Binary
                      ((if closed then Less_equal else Less), path, Dplyr.constant h))
                 high)
        , [] )
      | Tag (tag, ps) ->
        let tests, bound = elements path ps in
        ( R.call "identical" [ R.call "attr" [ path; R.String "tag" ]; R.String tag ]
          :: tests
        , bound )
      | Unwrapped p -> pattern ~typ path p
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
    | Embedded (Transform (Table t)) ->
      R.call "print" [ D.tibble ~scalar:(value names) names t ]
    | _ when Host.prints_natively names -> R.call "print" [ value names e ]
    | _ ->
      let v = checked names (value names e) in
      R.Call
        ( R.Name "cat"
        , [ R.Positional
              (match
                 Host.printed_constant ~digits:(Host.digits names) e, Host.display e.typ
               with
               | Some text, _ -> R.String text
               | None, shape ->
                 written (R.Number (string_of_int (Host.digits names))) shape v)
          ; R.Positional (R.String "\n")
          ; R.Named ("sep", R.String "")
          ] )
  ;;

  let statement names : C.item -> R.statement option = function
    | Define (id, e) ->
      let v =
        match e.node with
        | Lambda _ | Embedded _ -> value names e
        | _ -> checked names (value names e)
      in
      Some (R.Assign (Host.name names id, v))
    | Variant _ -> None
    | Show e -> Some (R.Expression (show names e))
    | Write (e, path) ->
      (match e.node with
       | Embedded (Transform (Table t)) ->
         Some (R.Expression (D.write ~scalar:(value names) names t ~path))
       | _ -> None)
  ;;

  let statements names items = List.filter_map (statement names) items

  let here_root =
    R.Verbatim
      (Printf.sprintf
         "rp_root <- (function() {\n\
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

  let plain = lazy (Preamble.helpers Adapters.r)
  let tabular = lazy (Preamble.helpers (Adapters.r ^ Tables.adapters))

  let script ?(printing = Host.Native) root items =
    let names = Host.printing printing (names root) in
    let body = statements names items in
    let body =
      match Host.uses_root names, Host.root names with
      | true, Project ->
        R.Expression (R.qualified "here" "i_am" [ R.Positional (R.String "rupam.toml") ])
        :: body
      | true, Here -> here_root :: body
      | _ -> body
    in
    let helpers = Lazy.force (if C.tabular items then tabular else plain) in
    let setup = [ R.Verbatim (Preamble.used helpers (R.used_names body)) ] in
    let setup =
      if C.texts_ordered items then setup @ [ R.Verbatim byte_order ] else setup
    in
    R.program (setup @ body)
  ;;

  let result names (t : C.table) ~path =
    R.Expression
      (R.call
         "cat"
         [ R.call
             "rp_result"
             [ D.table ~scalar:(value names) names t
             ; R.String path
             ; R.strings (Dplyr.integer_columns t)
             ]
         ])
  ;;

  let table names t = D.table ~scalar:(value names) names t
end
