open Rupam
open Rupam_native
module C = Program
module T = Ground

type value = other Value.t

and other =
  | Closure of C.id list * C.expr * env
  | Primitive of string
  | Frame of frame

and frame =
  { columns : (string * value array) list
  ; rows : int
  }

and env = (int * value) list

type rows =
  { frame : frame
  ; group : int array
  ; row : int
  }

open Value

let fail (e : C.expr) code message = Diagnostic.fail ~span:e.span code message

let written =
  Value.written ~other:(function
    | Closure _ | Primitive _ -> "<function>"
    | Frame f -> Printf.sprintf "<table of %d rows>" f.rows)
;;

let exact = written (Printf.sprintf "%h")

let refuse (e : C.expr) failure =
  let code, message = explain ~integral:(T.scalar e.typ = Int) failure in
  fail e code message
;;

let guarded e f =
  match f () with
  | v -> v
  | exception Failed failure -> refuse e failure
;;

let checked e f = guarded e (fun () -> Value.checked f)
let binary e op a b = guarded e (fun () -> Value.binary op a b)
let invoke e f args = guarded e (fun () -> Value.invoke f args)
let defines = Value.defines

let rec wrapped (typ : T.t) v =
  match T.vector_element typ, typ.base, v with
  | _, _, Missing -> Missing
  | Some element, _, List vs -> List (List.map (wrapped element) vs)
  | Some _, _, v -> v
  | None, Nested typ, v -> wrapped typ v
  | None, Newtype { name; _ }, v -> Wrapped (name, v)
  | None, Tuple types, Tuple vs -> Tuple (List.map2 wrapped types vs)
  | None, Record row, Record fields ->
    let field (n, v) =
      n, Option.fold (List.assoc_opt n row.fields) ~none:v ~some:(fun t -> wrapped t v)
    in
    Record (List.map field fields)
  | None, _, v -> v
;;

let rec in_type_order (typ : T.t) v =
  match T.vector_element typ, typ.base, v with
  | Some element, _, List vs -> List (List.map (in_type_order element) vs)
  | None, Nested typ, v -> in_type_order typ v
  | None, Record row, Record fields ->
    Record (List.map (fun (n, t) -> n, in_type_order t (List.assoc n fields)) row.fields)
  | _ -> v
;;

let display typ v = written (Display.digits Display.default_digits) (wrapped typ v)

let rows = function
  | Other (Frame f) ->
    Some
      ( List.map fst f.columns
      , List.init f.rows (fun i ->
          List.map (fun (_, column) -> written Display.float column.(i)) f.columns) )
  | _ -> None
;;

let compare_rows keys i j =
  List.fold_left
    (fun c (value, direction) ->
       if c <> 0
       then c
       else (
         match value i, value j with
         | Missing, Missing -> 0
         | Missing, _ -> 1
         | _, Missing -> -1
         | a, b ->
           if direction = C.Descending then compare_values b a else compare_values a b))
    0
    keys
;;

let builtin (e : C.expr) call (row : Prelude.row) args =
  match row, args with
  | Parse (Stored_value _, _), [ Missing ] -> Missing
  | Parse ((Stored_value mapping as expected), invalid), [ value ] ->
    let same (_, (stored : C.constant)) =
      match value, stored with
      | Int a, (Int b | Number b) -> a = b
      | Float a, Float b -> a = b
      | Float a, (Int b | Number b) -> a = Integer.to_float b
      | Text a, Text b -> a = b
      | Bool a, Bool b -> a = b
      | Date a, Date b -> a = b
      | Time a, Time b -> a = b
      | _ -> false
    in
    let position tag =
      Option.get (List.find_index (String.equal tag) (Option.get (Ground.levels e.typ)))
    in
    (match List.find_opt same (Host.stored e.span mapping), invalid with
     | Some (tag, _), _ -> Level (position tag, tag)
     | None, Is_missing -> Missing
     | None, Fails -> fail e Parse_failure ("Text is not " ^ Prelude.expected expected))
  | _ -> guarded e (fun () -> Value.builtin ~call row args)
;;

let mean xs =
  let per_value total = total /. float_of_int (List.length xs) in
  let middle = per_value (List.fold_left ( +. ) 0. xs) in
  middle +. per_value (List.fold_left (fun total x -> total +. (x -. middle)) 0. xs)
;;

let aggregate e (reduction : Prelude.reduction) policy values =
  if policy = C.Fail && Array.mem Missing values
  then fail e Missing_under_error "A reduction met a missing value and missing = error"
  else if
    policy = C.Keep && (not (Prelude.reads_missing reduction)) && Array.mem Missing values
  then Missing
  else (
    let xs = List.filter (( <> ) Missing) (Array.to_list values) in
    match reduction, xs with
    | Count, _ -> Int (Integer.of_int (Array.length values))
    | (First | Last), _ ->
      let kept = if policy = C.Keep then Array.to_list values else xs in
      (match if reduction = First then kept else List.rev kept with
       | v :: _ -> v
       | [] -> Missing)
    | Distinct, _ ->
      let kept = if policy = C.Keep then Array.to_list values else xs in
      Int (Integer.of_int (List.length (List.sort_uniq compare kept)))
    | Fold ((Either | Both) as f), _ ->
      let decisive = Bool (f = Either) in
      if List.mem decisive xs
      then decisive
      else if policy = C.Keep && Array.mem Missing values
      then Missing
      else Bool (f = Both)
    | _, [] -> Missing
    | Fold Add, Int _ :: _ ->
      checked e (fun () -> Int (Integer.sum (List.map integer xs)))
    | Fold f, x :: rest ->
      let combine a b =
        match f with
        | Add -> Float (number a +. number b)
        | Multiply -> Float (number a *. number b)
        | Least -> if compare_values a b <= 0 then a else b
        | Greatest -> if compare_values a b >= 0 then a else b
        | Either | Both -> invalid_arg "Reference.aggregate: any and all are above"
      in
      checked e (fun () -> List.fold_left combine x rest)
    | Defined _, _ -> invalid_arg "Reference.aggregate: defined in Rupam")
;;

type _ Effect.t += Validated : Validation.t -> unit Effect.t

(* What a transform gives at a row holding [mine], having read [read]. *)
let absent_under e decision ~mine ~read result =
  match C.decided decision with
  | C.Fail when List.mem Missing read ->
    fail e Missing_under_error "A reduction met a missing value and missing = error"
  | Keep when List.mem Missing read -> Missing
  | Fail | Keep | Skip -> if mine = Missing then Missing else result ()
;;

let definition =
  let kept = Hashtbl.create 4 in
  fun ((r, policy) as key) ->
    match Hashtbl.find_opt kept key with
    | Some d -> d
    | None ->
      let d = Option.get (Elaborate.definition (Prelude.reduction_name r) policy) in
      Hashtbl.add kept key d;
      d
;;

let selects (selection : C.selection) v =
  match selection with
  | Holds -> truth v
  | Fails -> not (truth v)
  | Is_missing -> v = Missing
  | Is_present -> v <> Missing
  | Not_false -> v <> Bool false
  | Not_true -> v <> Bool true
;;

let decided eval e =
  match C.operands e with
  | (Same_rows, decider) :: sides ->
    let v = eval decider in
    let active (demand, side) =
      match (demand : _ C.demand) with
      | Selected decisions when List.for_all (fun (_, s) -> selects s v) decisions ->
        Some side
      | _ -> None
    in
    v, List.find_map active sides
  | _ -> invalid_arg "Nothing decides this expression"
;;

let rec eval env ?rows (e : C.expr) =
  let here = eval env ?rows in
  match e.node with
  | Constant c ->
    (match c, T.scalar e.typ with
     | Number i, Float -> Float (Integer.to_float i)
     | c, _ -> constant c)
  | Absent -> Missing
  | Variable { stamp = 0; name } -> Other (Primitive name)
  | Variable id ->
    (match List.assoc_opt id.stamp env with
     | Some v -> v
     | None -> fail e Unknown_name ("Unbound " ^ id.name))
  | Column n ->
    (match rows with
     | Some { frame; row; _ } -> (List.assoc n frame.columns).(row)
     | None -> invalid_arg "A column outside a table")
  | Count ->
    (match rows with
     | Some { group; _ } -> Int (Integer.of_int (Array.length group))
     | None -> invalid_arg "n() outside a table")
  | Window ((Ranking { input; _ } | Running { input; _ }), []) when C.shape e = Scalar ->
    let xs =
      match here input with
      | List xs -> Array.of_list xs
      | _ -> invalid_arg "A vector transform needs a vector"
    in
    let frame = { columns = [ "x", xs ]; rows = Array.length xs } in
    let group = Array.init frame.rows Fun.id in
    let column = C.remake ~typ:(T.beside e.typ input.typ) input (Column "x") in
    let window = C.map (fun _ -> column) (C.retype (T.beside e.typ e.typ) e) in
    List (List.init frame.rows (fun row -> eval env ~rows:{ frame; group; row } window))
  | Window (Shift { positions; input; default }, []) when C.shape e = Scalar ->
    let xs =
      match here input with
      | List xs -> Array.of_list xs
      | _ -> invalid_arg "A vector transform needs a vector"
    in
    let length = Array.length xs in
    List
      (List.init length (fun place ->
         let source = place - positions in
         if source >= 0 && source < length
         then xs.(source)
         else Option.fold ~none:Missing ~some:here default))
  | Window (window, order) ->
    (match rows with
     | None -> invalid_arg "A window outside a table"
     | Some ({ group; row; _ } as at) ->
       let value x row = eval env ~rows:{ at with row } x in
       let keys = List.map (fun (x, d) -> value x, d) order in
       let sorted = Array.copy group in
       Array.stable_sort (compare_rows keys) sorted;
       let place = Option.get (Array.find_index (( = ) row) sorted) in
       (match window with
        | Position -> Int (Integer.of_int (place + 1))
        | Rank ->
          let first =
            Option.get (Array.find_index (fun i -> compare_rows keys i row = 0) sorted)
          in
          Int (Integer.of_int (first + 1))
        | Ranking { ties; input; decision } ->
          let mine = value input row in
          let xs = Array.to_list (Array.map (value input) group) in
          let present = List.filter (( <> ) Missing) xs in
          absent_under e decision ~mine ~read:xs (fun () ->
            let count f = List.length (List.filter f present) in
            let below = count (fun x -> compare_values x mine < 0)
            and same = count (fun x -> compare_values x mine = 0) in
            match ties with
            | Average_ties -> Float (float_of_int ((2 * below) + same + 1) /. 2.)
            | Min_ties -> Int (Integer.of_int (below + 1))
            | Max_ties -> Int (Integer.of_int (below + same))
            | Dense_ties ->
              let smaller = List.filter (fun x -> compare_values x mine < 0) present in
              Int
                (Integer.of_int (List.length (List.sort_uniq compare_values smaller) + 1)))
        | Running { average; input; decision } ->
          let mine = value input row in
          let xs = List.map (value input) (Array.to_list sorted) in
          (match C.decided decision with
           | Fail when List.mem Missing xs ->
             fail
               e
               Missing_under_error
               "A reduction met a missing value and missing = error"
           | _ -> ());
          let read = List.filteri (fun i _ -> i <= place) xs in
          absent_under e decision ~mine ~read (fun () ->
            let total = aggregate e (Fold Add) Skip (Array.of_list read) in
            let present = List.filter (( <> ) Missing) read in
            if average then Float (mean (List.map number present)) else total)
        | Shift { positions; input; default } ->
          let source = place - positions in
          if source >= 0 && source < Array.length sorted
          then value input sorted.(source)
          else Option.fold ~none:Missing ~some:here default))
  | Rowwise { values; body } ->
    let xs = Array.of_list (List.map here values) in
    let frame = { columns = [ C.row_value, xs ]; rows = Array.length xs } in
    eval env ~rows:{ frame; group = Array.init frame.rows Fun.id; row = 0 } body
  | Reduce ((Defined _ as r), decision, x) ->
    let values =
      match rows with
      | Some at when Ground.vector_element x.typ = None ->
        List (Array.to_list (each_row env at x))
      | Some _ | None -> here x
    in
    let id, body = definition (r, C.decided decision) in
    eval
      [ id.stamp, values ]
      (C.rewrite (fun (inner : C.expr) -> C.respan e.span inner) body)
  | Reduce (r, decision, x) ->
    let policy = C.decided decision in
    (match rows with
     | Some at when Ground.vector_element x.typ = None ->
       aggregate e r policy (each_row env at x)
     | Some _ | None ->
       (match here x with
        | List xs -> aggregate e r policy (Array.of_list xs)
        | _ -> invalid_arg "A reduction outside a table"))
  | Builtin (row, xs) -> builtin e (apply e) row (List.map here xs)
  | Invoke (f, None, xs) -> invoke e f (List.map here xs)
  | Invoke (_, Some { parameters; meaning }, xs) ->
    let given = List.map here xs in
    if List.mem Missing given
    then Missing
    else
      eval
        (List.map2 (fun ((id : C.id), _) v -> id.stamp, v) parameters given)
        (C.rewrite (fun (inner : C.expr) -> C.respan e.span inner) meaning)
  | Unary (op, x) -> Value.unary op (here x)
  | Binary (((And | Or) as op), _, _) ->
    (match decided here e with
     | v, Some side -> binary e op v (here side)
     | v, None -> v)
  | Binary (op, a, b) -> binary e op (here a) (here b)
  | Convert x ->
    (match here x, T.scalar e.typ with
     | Int i, Float -> Float (Integer.to_float i)
     | Bool b, Float -> Float (if b then 1. else 0.)
     | Bool b, Int -> Int (if b then Integer.one else Integer.zero)
     | Float f, Int ->
       if Float.abs f > Integer.to_float Integer.max
       then refuse e Outside_conversion
       else Int (Integer.of_int (Float.to_int f))
     | Level (_, tag), _ ->
       let listing = Option.get (Ground.levels e.typ) in
       Level (Option.get (List.find_index (String.equal tag) listing), tag)
     | v, _ -> v)
  | Nominal x -> here x
  | Lift (bound, body) ->
    let values = List.map (fun (id, x) -> id.C.stamp, here x) bound in
    if List.exists (fun (_, v) -> v = Missing) values
    then Missing
    else eval (values @ env) ?rows body
  | Each (bound, body) ->
    let vectors =
      List.map
        (fun ((id : C.id), x) ->
           match here x with
           | List xs -> id.stamp, xs
           | _ -> invalid_arg "Element-wise lifting over a value that is not a vector")
        bound
    in
    (match List.sort_uniq compare (List.map (fun (_, xs) -> List.length xs) vectors) with
     | [] | [ _ ] -> ()
     | lengths -> refuse e (Unequal_lengths lengths));
    let length = List.length (snd (List.hd vectors)) in
    List
      (List.init length (fun i ->
         eval
           (List.map (fun (stamp, xs) -> stamp, List.nth xs i) vectors @ env)
           ?rows
           body))
  | If _ | Coalesce _ ->
    (match decided here e with
     | _, Some side -> here side
     | v, None -> v)
  | Halt message -> fail e Assertion_failed (text (here message))
  | Require x ->
    (match here x with
     | Missing -> refuse e Missing_condition
     | v -> v)
  | Match (x, arms) ->
    let v = here x in
    (match
       List.find_map
         (fun (arm : C.arm) ->
            Option.bind (matches env arm.pattern v) (fun inner ->
              match arm.guard with
              | Some g when not (truth (eval inner ?rows g)) -> None
              | _ -> Some (inner, arm.body)))
         arms
     with
     | Some (inner, body) -> eval inner ?rows body
     | None -> refuse e Unmatched)
  | Lambda (ids, body) -> Other (Closure (ids, body, env))
  | Apply (f, xs) -> apply e (here f) (List.map here xs)
  | Call { helper; args; _ } ->
    apply e (here (C.remake e (Variable helper))) (List.map here args)
  | Construct (n, []) when Ground.levels e.typ <> None ->
    let levels = Option.get (Ground.levels e.typ) in
    Level (Option.get (List.find_index (String.equal n) levels), n)
  | Construct (n, xs) ->
    Variant (n, List.map (fun (x : C.expr) -> wrapped x.typ (here x)) xs)
  | Let (id, v, body) -> eval ((id.stamp, here v) :: env) ?rows body
  | Tuple xs -> Tuple (List.map here xs)
  | List xs -> List (List.map here xs)
  | Sequence (a, b) ->
    (match here a, here b with
     | Int a, Int b ->
       let a = Integer.to_int a in
       List
         (List.init
            (max 0 (Integer.to_int b - a + 1))
            (fun k -> Int (Integer.of_int (a + k))))
     | _ -> invalid_arg "Expected integers")
  | Element (x, i) ->
    (match here x with
     | List items ->
       let n = List.length items in
       let i = Option.fold ~none:n ~some:(fun i -> Integer.to_int (integer (here i))) i in
       guarded e (fun () -> item items i)
     | _ -> invalid_arg "Expected a list")
  | Slice (x, a, b) ->
    (match here x with
     | List items ->
       let n = List.length items in
       let a = Option.fold ~none:1 ~some:(fun i -> Integer.to_int (integer (here i))) a in
       let b = Option.fold ~none:n ~some:(fun i -> Integer.to_int (integer (here i))) b in
       guarded e (fun () -> slice items a b)
     | _ -> invalid_arg "Expected a list")
  | Record fs -> Record (List.map (fun (n, x) -> n, here x) fs)
  | Field (x, n) ->
    (match here x with
     | Record fs -> List.assoc n fs
     | Missing -> Missing
     | _ -> invalid_arg "Expected a record")
  | Member (x, set) ->
    (match here x, here set with
     | Missing, _ -> Missing
     | v, List items -> Bool (List.exists (equal_values v) items)
     | _ -> invalid_arg "Expected a list")
  | Foreign (_, "sqrt", [ x ]) -> invoke e (Function.named "sqrt") [ here x ]
  | Foreign (m, f, _) ->
    fail e Dialect_capability (m ^ "." ^ f ^ " has no reference semantics")
  | Text pieces ->
    let parts =
      List.map
        (function
          | C.Fixed s -> Some s
          | Shown (x, Some (Date_picture picture)) ->
            (match here x with
             | Missing -> None
             | Date d -> Some (Date_format.render picture d)
             | _ -> fail x Unsupported_feature "A date spec needs a date")
          | Shown (x, Some (Number_format _)) ->
            fail x Unsupported_feature "Format specs are not in the reference evaluator"
          | Shown (x, None) ->
            (match here x with
             | Missing -> None
             | v -> Some (Value.shown ~other:(fun _ -> invalid_arg "Shown") v)))
        pieces
    in
    if List.mem None parts
    then Missing
    else Text (String.concat "" (List.filter_map Fun.id parts))
  | Embedded (Transform (Table t)) -> Other (Frame (table env t))
  | Embedded (Transform (Lookup t)) ->
    let frame = table env t in
    if frame.rows = 0
    then Missing
    else Record (List.map (fun (n, cells) -> n, cells.(0)) frame.columns)
  | Embedded (Transform (Pull t)) ->
    List (Array.to_list (snd (List.hd (table env t).columns)))
  | Absolute_path _ -> invalid_arg "Reference.run resolves absolute() before evaluating"

and each_row env ({ group; _ } as at) x =
  Array.map (fun row -> eval env ~rows:{ at with row } x) group

and apply e f args =
  match f with
  | Other (Closure (ids, body, captured)) ->
    eval (List.map2 (fun (id : C.id) v -> id.stamp, v) ids args @ captured) body
  | Other (Primitive name) ->
    (match Prelude.find name with
     | Some (Row row) -> builtin e (apply e) row args
     | Some (Library f) -> invoke e f args
     | Some Coalesce ->
       (match args with
        | [ Missing; b ] -> b
        | [ a; _ ] -> a
        | _ -> invalid_arg "coalesce takes two values")
     | _ -> invalid_arg ("Cannot apply " ^ name))
  | _ -> invalid_arg "Expected a function"

and table env (t : C.table) : frame =
  let frame =
    match t.source with
    | Read file | Load { file; _ } -> read file
    | Bound id ->
      (match List.assoc_opt id.stamp env with
       | Some (Other (Frame f)) -> f
       | _ -> invalid_arg ("Unbound table " ^ id.name))
    | Join j -> join env j
    | Bind_rows tables -> bind env tables
    | Rows columns ->
      let column (c : C.literal_column) =
        ( c.column
        , Array.of_list (List.map (fun e -> in_type_order c.holds (eval env e)) c.cells) )
      in
      { rows = List.length (List.hd columns).cells; columns = List.map column columns }
  in
  List.fold_left (fun frame (s : C.stage) -> stage env frame s.step) frame (C.stages t)

and bind env tables =
  let frames = List.map (table env) tables in
  let names =
    List.fold_left
      (fun names (t : C.table) ->
         names @ List.filter (fun n -> not (List.mem n names)) (C.names t))
      []
      tables
  in
  let column name =
    let widened =
      List.exists
        (fun (t : C.table) ->
           match List.assoc_opt name t.schema with
           | Some typ -> T.scalar typ = Float
           | None -> false)
        tables
    in
    let promoted = function
      | Int i when widened -> Float (Integer.to_float i)
      | v -> v
    in
    ( name
    , Array.concat
        (List.map
           (fun frame ->
              match List.assoc_opt name frame.columns with
              | Some values -> Array.map promoted values
              | None -> Array.make frame.rows Missing)
           frames) )
  in
  { rows = List.fold_left (fun n frame -> n + frame.rows) 0 frames
  ; columns = List.map column names
  }

and read (file : Ground.t C.file) =
  let reader =
    match file.format with
    | Parquet -> "read_parquet"
    | Csv | Tsv -> "read_csv"
  in
  let texts =
    List.filter_map
      (fun (n, typ) ->
         match T.scalar typ, file.format with
         | String, (Csv | Tsv) -> Some (Data_file.literal n ^ ": 'VARCHAR'")
         | _ -> None)
      file.columns
  in
  let options =
    if texts = [] then "" else ", types = {" ^ String.concat ", " texts ^ "}"
  in
  let names, rows =
    Data_file.query
      ("SELECT * FROM " ^ reader ^ "(" ^ Data_file.literal file.path ^ options ^ ")")
  in
  let parse typ = function
    | None -> Missing
    | Some s ->
      (match T.scalar typ with
       | Int ->
         (match Integer.of_string s with
          | Some i -> Int i
          | None ->
            Diagnostic.fail
              Int_range
              (s ^ " in " ^ file.path ^ " is outside the Int range"))
       | Float ->
         let f = float_of_string s in
         if Float.is_nan f then Missing else Float f
       | Bool -> Bool (String.lowercase_ascii s = "true")
       | Date -> Date (Option.get (Date_format.of_iso s))
       | Time -> Time (Option.get (Time_of_day.of_iso s))
       | _ -> Text s)
  in
  { rows = Array.length rows
  ; columns =
      List.map
        (fun (n, typ) ->
           let i = Option.get (Array.find_index (String.equal n) names) in
           n, Array.map (fun row -> parse typ row.(i)) rows)
        file.columns
  }

and join env (j : C.join) =
  let left = table env j.left
  and right = table env j.right in
  let key frame =
    let columns = List.map (fun n -> List.assoc n frame.columns) j.on in
    Array.init frame.rows (fun row -> List.map (fun column -> column.(row)) columns)
  in
  let lk = key left
  and rk = key right in
  let missing = List.mem Missing in
  let normal =
    List.map (function
      | Float f when f = 0. -> Float 0.
      | v -> v)
  in
  let counts keys =
    let counts = Hashtbl.create (Array.length keys) in
    Array.iter
      (fun v ->
         if not (missing v)
         then (
           let v = normal v in
           Hashtbl.replace
             counts
             v
             (1 + Option.value (Hashtbl.find_opt counts v) ~default:0)))
      keys;
    counts
  in
  let left_counts = counts lk
  and right_counts = counts rk in
  let matched other v = (not (missing v)) && Hashtbl.mem other (normal v) in
  let uncovered keys other = Array.exists (fun v -> not (matched other v)) keys in
  if
    j.covered
    &&
    match j.kind with
    | Left -> uncovered lk right_counts
    | Right -> uncovered rk left_counts
    | Inner | Full | Semi | Anti -> uncovered lk right_counts || uncovered rk left_counts
  then
    Diagnostic.fail
      Join_keys
      ("A join with unmatched = error found rows with no match on "
       ^ String.concat ", " j.on);
  (match j.relationship with
   | None | Some Many_to_many -> ()
   | Some r ->
     let repeated counts other =
       Hashtbl.fold
         (fun v n found -> found || (n > 1 && Hashtbl.mem other v))
         counts
         false
     in
     let once_per_left = r = One_to_one || r = Many_to_one
     and once_per_right = r = One_to_one || r = One_to_many in
     if
       (once_per_left && repeated right_counts left_counts)
       || (once_per_right && repeated left_counts right_counts)
     then
       Diagnostic.fail
         Join_relationship
         ("Rows match more than once on "
          ^ String.concat ", " j.on
          ^ ", which relationship = "
          ^ C.relationship_name r
          ^ " does not allow"));
  let index = Hashtbl.create right.rows in
  for k = right.rows - 1 downto 0 do
    if not (missing rk.(k)) then Hashtbl.add index (normal rk.(k)) k
  done;
  let matches i = if missing lk.(i) then [] else Hashtbl.find_all index (normal lk.(i)) in
  let pairs =
    List.concat_map
      (fun i ->
         match matches i, j.kind with
         | [], (Left | Full | Anti) -> [ Some i, None ]
         | [], (Inner | Right | Semi) -> []
         | _, Anti -> []
         | _, Semi -> [ Some i, None ]
         | ks, _ -> List.map (fun k -> Some i, Some k) ks)
      (List.init left.rows Fun.id)
  in
  let unmatched_right =
    match j.kind with
    | Right | Full ->
      List.filter_map
        (fun k -> if matched left_counts rk.(k) then None else Some (None, Some k))
        (List.init right.rows Fun.id)
    | Left | Inner | Semi | Anti -> []
  in
  let pairs = Array.of_list (pairs @ unmatched_right) in
  let pick frame side n =
    Array.map
      (fun pair ->
         match side pair with
         | Some i -> (List.assoc n frame.columns).(i)
         | None -> Missing)
      pairs
  in
  let columns =
    List.map
      (fun (n, _) ->
         if List.mem n j.on
         then
           ( n
           , Array.map
               (function
                 | Some i, _ -> (List.assoc n left.columns).(i)
                 | None, Some k -> (List.assoc n right.columns).(k)
                 | None, None -> Missing)
               pairs )
         else n, pick left fst n)
      j.left.schema
    @
    match j.kind with
    | Semi | Anti -> []
    | _ ->
      List.filter_map
        (fun (n, _) -> if List.mem n j.on then None else Some (n, pick right snd n))
        j.right.schema
  in
  { rows = Array.length pairs; columns }

and stage env frame (step : C.step) =
  let all = Array.init frame.rows Fun.id in
  let column ?(group = all) x =
    Array.map (fun row -> eval env ~rows:{ frame; group; row } x) group
  in
  let subset indices =
    { rows = Array.length indices
    ; columns =
        List.map (fun (n, vs) -> n, Array.map (Array.get vs) indices) frame.columns
    }
  in
  let groups keys =
    let table = Hashtbl.create 16
    and order = ref [] in
    Array.iter
      (fun i ->
         let key = List.map (fun k -> (List.assoc k frame.columns).(i)) keys in
         match Hashtbl.find_opt table key with
         | Some rows -> Hashtbl.replace table key (i :: rows)
         | None ->
           order := key :: !order;
           Hashtbl.replace table key [ i ])
      all;
    List.rev_map
      (fun key -> key, Array.of_list (List.rev (Hashtbl.find table key)))
      !order
  in
  match step with
  | Filter x ->
    subset
      (Array.of_seq (Seq.filter (fun i -> (column x).(i) = Bool true) (Array.to_seq all)))
  | Mutate { name; value; by } ->
    let out = Array.make frame.rows Missing in
    let groups = if by = [] then [ [], all ] else groups by in
    List.iter
      (fun (_, group) ->
         Array.iteri (fun k i -> out.(i) <- (column ~group value).(k)) group)
      groups;
    let columns =
      if List.mem_assoc name frame.columns
      then List.map (fun (n, vs) -> n, if n = name then out else vs) frame.columns
      else frame.columns @ [ name, out ]
    in
    { frame with columns }
  | Select names ->
    { frame with columns = List.map (fun n -> n, List.assoc n frame.columns) names }
  | Rename changes ->
    { frame with
      columns =
        List.map
          (fun (n, vs) ->
             match List.find_opt (fun (_, old) -> old = n) changes with
             | Some (fresh, _) -> fresh, vs
             | None -> n, vs)
          frame.columns
    }
  | Summarize { by; measures } ->
    let groups = if by = [] then [ [], all ] else groups by in
    let keyed =
      List.mapi
        (fun k n -> n, Array.of_list (List.map (fun (key, _) -> List.nth key k) groups))
        by
    in
    let measured =
      List.map
        (fun (n, x) ->
           ( n
           , Array.of_list
               (List.map
                  (fun (_, group) ->
                     eval
                       env
                       ~rows:
                         { frame
                         ; group
                         ; row = (if Array.length group = 0 then 0 else group.(0))
                         }
                       x)
                  groups) ))
        measures
    in
    { rows = List.length groups; columns = keyed @ measured }
  | Arrange keys ->
    let keys = List.map (fun (x, d) -> Array.get (column x), d) keys in
    let order = Array.copy all in
    Array.stable_sort (compare_rows keys) order;
    subset order
  | Sample { n; seed; by } ->
    let whole x =
      match eval env x with
      | Int i -> Integer.to_int i
      | _ -> invalid_arg "Reference.stage: a sample takes whole numbers"
    in
    let keys = List.map (fun (_, cells) -> Array.get cells, C.Ascending) frame.columns in
    let shuffled = Array.copy all in
    Array.stable_sort (compare_rows keys) shuffled;
    let state = Random.State.make [| whole seed |] in
    for last = frame.rows - 1 downto 1 do
      let chosen = Random.State.int state (last + 1) in
      let row = shuffled.(last) in
      shuffled.(last) <- shuffled.(chosen);
      shuffled.(chosen) <- row
    done;
    let n = whole n in
    let first group =
      let drawn = Array.to_seq shuffled |> Seq.filter (fun row -> Array.mem row group) in
      List.of_seq (Seq.take n drawn)
    in
    let groups = if by = [] then [ all ] else List.map snd (groups by) in
    subset (Array.of_list (List.concat_map first groups))
  | Take n -> subset (Array.sub all 0 (min n frame.rows))
  | Distinct names ->
    let selected =
      { frame with columns = List.map (fun n -> n, List.assoc n frame.columns) names }
    in
    let seen = Hashtbl.create 16 in
    let keep =
      Array.of_seq
        (Seq.filter
           (fun i ->
              let key = List.map (fun (_, vs) -> vs.(i)) selected.columns in
              if Hashtbl.mem seen key
              then false
              else (
                Hashtbl.add seen key ();
                true))
           (Array.to_seq all))
    in
    { rows = Array.length keep
    ; columns =
        List.map (fun (n, vs) -> n, Array.map (Array.get vs) keep) selected.columns
    }
  | Assert_key names ->
    let seen = Hashtbl.create 16 in
    Array.iter
      (fun i ->
         let key = List.map (fun n -> (List.assoc n frame.columns).(i)) names in
         if List.mem Missing key
         then
           Diagnostic.fail
             Not_a_key
             (String.concat ", " names ^ " is not a key: some rows are missing it");
         if Hashtbl.mem seen key
         then
           Diagnostic.fail
             Not_a_key
             (String.concat ", " names ^ " is not a key: some rows repeat it");
         Hashtbl.add seen key ())
      all;
    frame
  | Assert_present names ->
    if
      List.exists
        (fun n -> Array.exists (( = ) Missing) (List.assoc n frame.columns))
        names
    then
      Diagnostic.fail
        Missing_under_error
        (Printf.sprintf
           "Some rows are missing %s and missing = error"
           (String.concat ", " names));
    frame
  | Assert_cutoff { place; count; columns } ->
    let edge i =
      match (List.assoc place frame.columns).(i) with
      | Int p -> List.mem (Integer.to_int p) [ count; count + 1 ]
      | _ -> false
    in
    if
      List.exists
        (fun (_, rows) -> List.length (List.filter edge (Array.to_list rows)) > 1)
        (groups columns)
    then
      Diagnostic.fail
        Unordered_slice
        (Printf.sprintf
           "Rows tie on %s where the slice ends, so which to keep is not decided. Break \
            the tie with order_by =, or keep them all with ties = keep"
           (String.concat ", " columns));
    frame
  | Assert_total names ->
    if List.exists (fun (_, rows) -> Array.length rows > 1) (groups names)
    then
      Diagnostic.fail
        Unordered_slice
        (Printf.sprintf
           "Some rows tie on %s, so their order is not decided. Add columns to the sort \
            until no two rows tie"
           (String.concat ", " names));
    frame
  | Assert_aligned names ->
    let held name i =
      match (List.assoc name frame.columns).(i) with
      | List items -> Some (List.length items)
      | _ -> None
    in
    Array.iter
      (fun i ->
         let sizes = List.map (fun name -> name, held name i) names in
         if List.exists (fun (_, size) -> size <> snd (List.hd sizes)) sizes
         then (
           let show = function
             | name, Some size -> Printf.sprintf "%d in %s" size name
             | name, None -> "a missing vector in " ^ name
           in
           Diagnostic.fail
             Length_mismatch
             (Printf.sprintf
                "unnest takes the items of %s in pairs, but one row holds %s. Make the \
                 vectors the same length, or unnest the columns in separate steps to \
                 combine every item with every other"
                (String.concat ", " names)
                (String.concat " and " (List.map show sizes)))))
      all;
    frame
  | Unnest { columns; keep_empty } ->
    let opened (name, _) =
      let items = function
        | List [] when not keep_empty -> []
        | List (_ :: _ as items) -> items
        | _ -> [ Missing ]
      in
      name, Array.map items (List.assoc name frame.columns)
    in
    let opened = List.map opened columns in
    let sizes = Array.map List.length (snd (List.hd opened)) in
    let spread (name, cells) =
      let rows =
        match List.assoc_opt name opened with
        | Some items -> Array.to_list items
        | None -> List.init frame.rows (fun i -> List.init sizes.(i) (fun _ -> cells.(i)))
      in
      name, Array.of_list (List.concat rows)
    in
    { rows = Array.fold_left ( + ) 0 sizes; columns = List.map spread frame.columns }
  | Pivot_longer { ids; columns; names_to; values_to; promotes } ->
    let ids = List.map (fun n -> n, List.assoc n frame.columns) ids in
    let promoted = function
      | Int i when promotes -> Float (Integer.to_float i)
      | v -> v
    in
    let width = List.length columns in
    let rows = frame.rows * width in
    let at i = i / width
    and which i = List.nth columns (i mod width) in
    { rows
    ; columns =
        List.map (fun (n, vs) -> n, Array.init rows (fun i -> vs.(at i))) ids
        @ [ names_to, Array.init rows (fun i -> Text (which i))
          ; ( values_to
            , Array.init rows (fun i ->
                promoted (List.assoc (which i) frame.columns).(at i)) )
          ]
    }
  | Pivot_wider { ids; names_from; values_from; levels; fill; discovered = _ } ->
    let absent =
      match fill with
      | Some { cell; _ } -> eval env cell
      | None -> Missing
    in
    let groups = groups ids in
    let names = List.assoc names_from frame.columns
    and values = List.assoc values_from frame.columns in
    let named i =
      match names.(i) with
      | Text name | Level (_, name) -> Some name
      | _ -> None
    in
    let cell group level =
      match List.filter (fun i -> named i = Some level) (Array.to_list group) with
      | [] -> absent
      | [ i ] -> values.(i)
      | _ -> Diagnostic.fail Duplicate_pivot_cell "Two rows produce the same pivot cell"
    in
    Array.iter
      (fun i ->
         match named i with
         | Some l when List.mem l levels -> ()
         | _ -> Diagnostic.fail Pivot_shape "A pivot key is not one of the levels")
      all;
    { rows = List.length groups
    ; columns =
        List.mapi
          (fun k n -> n, Array.of_list (List.map (fun (key, _) -> List.nth key k) groups))
          ids
        @ List.map
            (fun l -> l, Array.of_list (List.map (fun (_, g) -> cell g l) groups))
            levels
    }
  | Validate checks ->
    List.map (fun (check, x) -> check, Array.to_list (column x)) checks
    |> List.iter (fun (check, found) ->
      let count v = List.length (List.filter (( = ) v) found) in
      let report : Validation.t =
        { check
        ; passed = count (Bool true)
        ; failed = count (Bool false)
        ; unknown = count Missing
        }
      in
      Effect.perform (Validated report);
      Validation.enforce report);
    frame
  | Expand grid -> expand env frame grid
  | Complete { grid; fill; everywhere } ->
    let names = C.grid_columns grid in
    let combinations = expand env frame grid in
    let at (f : frame) names i = List.map (fun n -> (List.assoc n f.columns).(i)) names in
    let same = List.for_all2 (fun a b -> equal_values a b) in
    let existing = List.map (at frame names) (Array.to_list all) in
    let fresh =
      List.init combinations.rows (at combinations names)
      |> List.filter (fun key -> not (List.exists (same key) existing))
    in
    let fill = List.map (fun (n, x) -> n, eval env x) fill in
    let filled n = Option.value (List.assoc_opt n fill) ~default:Missing in
    { rows = frame.rows + List.length fresh
    ; columns =
        List.map
          (fun (n, vs) ->
             let old =
               if everywhere && not (List.mem n names)
               then Array.map (fun v -> if v = Missing then filled n else v) vs
               else vs
             in
             let added =
               List.map
                 (fun key ->
                    match List.assoc_opt n (List.combine names key) with
                    | Some v -> v
                    | None -> filled n)
                 fresh
             in
             n, Array.append old (Array.of_list added))
          frame.columns
    }

and expand env frame (grid : C.grid) =
  let same = List.for_all2 (fun a b -> equal_values a b) in
  let once keys =
    List.fold_left
      (fun seen key -> if List.exists (same key) seen then seen else key :: seen)
      []
      keys
    |> List.rev
  in
  let read names i = List.map (fun n -> (List.assoc n frame.columns).(i)) names in
  let rows = List.init frame.rows Fun.id in
  let kept keys =
    if grid.present then List.filter (fun k -> not (List.mem Missing k)) keys else keys
  in
  let groups =
    if grid.within = [] then [ [] ] else kept (once (List.map (read grid.within) rows))
  in
  let combinations group =
    let mine = List.filter (fun i -> same (read grid.within i) group) rows in
    List.fold_left
      (fun partial domain ->
         let values =
           match (domain : C.domain) with
           | Observed names -> kept (once (List.map (read names) mine))
           | Supplied { values; _ } when mine = [] && C.reads_rows values -> []
           | Supplied { values; _ } ->
             let rows =
               match mine with
               | row :: _ when C.reads_rows values ->
                 Some { frame; group = Array.of_list mine; row }
               | _ -> None
             in
             (match eval env ?rows values with
              | List vs -> once (List.map (fun v -> [ v ]) vs)
              | _ -> invalid_arg "A domain is a vector")
         in
         List.concat_map (fun row -> List.map (fun v -> row @ v) values) partial)
      [ group ]
      grid.domains
  in
  let found = List.concat_map combinations groups in
  { rows = List.length found
  ; columns =
      List.mapi
        (fun k n -> n, Array.of_list (List.map (fun row -> List.nth row k) found))
        (C.grid_columns grid)
  }
;;

let run ?(report = ignore) ~root env items =
  let reporting work =
    Effect.Deep.try_with
      work
      ()
      { effc =
          (fun (type a) (e : a Effect.t) ->
            match e with
            | Validated r ->
              Some
                (fun (k : (a, _) Effect.Deep.continuation) ->
                  report r;
                  Effect.Deep.continue k ())
            | _ -> None)
      }
  in
  reporting
  @@ fun () ->
  let resolve =
    C.rewrite (fun e ->
      match e.node with
      | Absolute_path p -> C.remake e (Constant (Text (Location.absolute ~root p)))
      | _ -> e)
  in
  let eval env e = eval env (resolve e) in
  List.fold_left
    (fun (env, shown) -> function
       | C.Define (id, e) -> (id.stamp, eval env e) :: env, shown
       | Variant _ -> env, shown
       | Show e -> env, shown @ [ e, eval env e ]
       | Write (e, _) -> env, shown @ [ e, eval env e ])
    (env, [])
    items
;;
