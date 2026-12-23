open Sexplib0.Sexp_conv

type id =
  { name : string
  ; stamp : int
  }
[@@deriving sexp_of]

type shape =
  | Scalar
  | Columnar
[@@deriving sexp_of]

type policy =
  | Skip
  | Keep
  | Fail
[@@deriving sexp_of]

type decision =
  | Decided of policy
  | Pending of int

let sexp_of_decision = function
  | Decided p -> sexp_of_policy p
  | Pending stamp -> Sexplib0.Sexp.List [ Atom "Pending"; sexp_of_int stamp ]
;;

type constant =
  | Int of Integer.t
  | Float of float
  | Number of Integer.t
  | Text of string
  | Path of string
  | Bool of bool
  | Date of int
  | Time of int
  | Regex of Regex.t
  | Picture of Date_format.t
[@@deriving sexp_of]

type format =
  | Number_format of string
  | Date_picture of Date_format.t
[@@deriving sexp_of]

type direction =
  | Ascending
  | Descending
[@@deriving sexp_of]

(* A column identity within the current schema. Projection remaps these
   positions, while renaming leaves them intact. *)
type column_id = int [@@deriving sexp_of]

type join_kind =
  | Inner
  | Left
  | Right
  | Full
  | Semi
  | Anti
[@@deriving sexp_of]

type combination =
  | Difference
  | Sum
[@@deriving sexp_of]

type relationship =
  | One_to_one
  | Many_to_one
  | One_to_many
  | Many_to_many
[@@deriving sexp_of]

type expr =
  { node : node
  ; typ : Types.t
  ; span : Syntax.span
  }

and node =
  | Constant of constant
  | Absent
  | Variable of id
  | Column of string
  | Builtin of Prelude.row * expr list
  | Absolute_path of string
  | Reduce of Prelude.reduction * decision * expr
  | Window of window * (expr * direction) list
  | Count
  | Unary of Syntax.unary * expr
  | Binary of Syntax.binary * expr * expr
  | Convert of expr
  | Lift of (id * expr) list * expr
  | Each of (id * expr) list * expr
  | If of expr * expr * expr
  | Coalesce of expr * expr
  | Require of expr
  | Guarded of expr * expr
  | Match of expr * arm list
  | Lambda of id list * expr
  | Apply of expr * expr list
  | Call of call
  | Construct of string * expr list
  | Let of id * expr * expr
  | Tuple of expr list
  | List of expr list
  | Record of (string * expr) list
  | Field of expr * string
  | Member of expr * expr
  | Sequence of expr * expr
  | Element of expr * expr option
  | Slice of expr * expr option * expr option
  | Foreign of string * string * expr list
  | Text of piece list
  | Table of table

and window =
  | Shift of
      { positions : int
      ; input : expr
      ; default : expr option
      }
  | Position
  | Rank

and call =
  { helper : id
  ; args : expr list
  ; body : expr option
  ; inline : expr option
  }

and arm =
  { pattern : pattern
  ; guard : expr option
  ; body : expr
  }

and pattern =
  | Wildcard
  | Bind of id
  | Equals of constant
  | Missing
  | Present of pattern
  | Between of (constant * bool) option * (constant * bool) option
  | Tag of string * pattern list
  | Elements of pattern list
  | Fields of (string * id) list
  | Either of pattern list
  | Named of id * pattern

and piece =
  | Fixed of string
  | Shown of expr * format option

and table =
  { source : source
  ; stages_rev : stage list
  ; schema : (string * Types.t) list
  ; rest : Types.base option
  ; keys : string list list
  ; order : order option
  ; restricted : string list
  ; refinements : (string * (Interval.t[@sexp.opaque])) list
  ; relations : (string * combination * string * (Interval.t[@sexp.opaque])) list
  }

and order =
  { sorted : (column_id * direction) list
  ; whole : bool
  ; total : bool
  }

and source =
  | Read of file
  | Load of
      { contract : (Contract.t[@sexp.opaque])
      ; table : (Contract.table[@sexp.opaque])
      ; file : file
      }
  | Bound of id
  | Join of join

and file =
  { path : string
  ; location : string
  ; digest : string
  ; format : Input.format
  ; columns : (string * Types.t) list
  }

and join =
  { left : table
  ; right : table
  ; key : string
  ; kind : join_kind
  ; relationship : relationship option
  ; covered : bool
  }

and stage =
  { step : step
  ; at : Syntax.span
  }

and step =
  | Filter of expr
  | Mutate of
      { name : string
      ; value : expr
      ; by : string list
      }
  | Select of string list
  | Rename of (string * string) list
  | Summarize of
      { by : string list
      ; measures : (string * expr) list
      }
  | Arrange of (expr * direction) list
  | Take of int
  | Distinct of string list
  | Pivot_longer of
      { ids : string list
      ; columns : string list
      ; names_to : string
      ; values_to : string
      ; promotes : bool
      }
  | Pivot_wider of
      { ids : string list
      ; names_from : string
      ; values_from : string
      ; levels : string list
      }
  | Assert_key of string list
  | Assert_present of string list
  | Assert_total of string list
  | Assert_cutoff of
      { place : string
      ; count : int
      ; columns : string list
      }
[@@deriving sexp_of]

type item =
  | Define of id * expr
  | Variant of string * (string * int) list
  | Show of expr
  | Write of expr * string
[@@deriving sexp_of]

let direction_name = function
  | Ascending -> "asc"
  | Descending -> "desc"
;;

let join_name = function
  | Inner -> "inner"
  | Left -> "left"
  | Right -> "right"
  | Full -> "full"
  | Semi -> "semi"
  | Anti -> "anti"
;;

let relationship_name = function
  | One_to_one -> "one_to_one"
  | Many_to_one -> "many_to_one"
  | One_to_many -> "one_to_many"
  | Many_to_many -> "many_to_many"
;;

let relationships =
  List.map
    (fun r -> relationship_name r, r)
    [ One_to_one; Many_to_one; One_to_many; Many_to_many ]
;;

let policy_name = function
  | Skip -> "skip"
  | Keep -> "keep"
  | Fail -> "error"
;;

let policies = List.map (fun p -> policy_name p, p) [ Skip; Keep; Fail ]

let decided = function
  | Decided p -> p
  | Pending _ -> invalid_arg "A reduction reached lowering with an undischarged policy"
;;

let shape e =
  match Types.shape_now e.typ.shape with
  | Some Column -> Columnar
  | Some (Scalar | Vector) | None -> Scalar
;;

let names table = List.map fst table.schema
let stages table = List.rev table.stages_rev
let add_stage at step table = { table with stages_rev = { step; at } :: table.stages_rev }
let column_id table name = List.find_index (fun (n, _) -> n = name) table.schema
let column_name table id = fst (List.nth table.schema id)

let constant_text = function
  | Int i | Number i -> Integer.to_string i
  | Float f -> Display.float f
  | Text s | Path s -> s
  | Bool b -> Display.bool b
  | Date d -> Calendar.to_iso d
  | Time t -> Time_of_day.to_iso t
  | Regex r -> Regex.source r
  | Picture p -> Date_format.picture p
;;

let unique table columns =
  List.exists (List.for_all (fun c -> List.mem c columns)) table.keys
;;

let sorted_by table =
  Option.map
    (fun order -> List.map (fun (id, _) -> column_name table id) order.sorted)
    table.order
;;

type totality =
  | Unordered
  | Total
  | Unproved of string list
  | Unprovable

let totality ?(by = []) table =
  match table.order, sorted_by table with
  | None, _ | _, None -> Unordered
  | Some { total = true; _ }, _ -> Total
  | Some { whole; _ }, Some sorted ->
    let columns = by @ List.filter (fun c -> not (List.mem c by)) sorted in
    if unique table columns then Total else if whole then Unproved columns else Unprovable
;;

let keep_order table keep =
  Option.map
    (fun order ->
       let rec prefix = function
         | [] -> []
         | (id, direction) :: rest ->
           (match keep id with
            | None -> []
            | Some id -> (id, direction) :: prefix rest)
       in
       let sorted = prefix order.sorted in
       { sorted
       ; whole = order.whole && List.compare_lengths sorted order.sorted = 0
       ; total = totality table = Total
       })
    table.order
;;

let project_order table columns =
  keep_order table (fun id -> List.find_index (( = ) id) columns)
;;

let row table = { Types.fields = table.schema; rest = table.rest }

let rec exists f e =
  f e
  ||
  let any = List.exists (exists f) in
  match e.node with
  | Constant _ | Absent | Absolute_path _ | Variable _ | Column _ | Count -> false
  | Table t -> exists_table f t
  | Builtin (_, xs) | Construct (_, xs) | Foreign (_, _, xs) | Tuple xs | List xs ->
    any xs
  | Reduce (_, _, x) | Unary (_, x) | Convert x | Require x | Lambda (_, x) | Field (x, _)
    -> exists f x
  | Binary (_, a, b)
  | Coalesce (a, b)
  | Let (_, a, b)
  | Member (a, b)
  | Sequence (a, b)
  | Guarded (a, b) -> any [ a; b ]
  | Element (x, i) -> any (x :: Option.to_list i)
  | Slice (x, a, b) -> any ((x :: Option.to_list a) @ Option.to_list b)
  | If (a, b, c) -> any [ a; b; c ]
  | Lift (bound, body) | Each (bound, body) -> any (body :: List.map snd bound)
  | Match (x, arms) ->
    any (x :: List.concat_map (fun (a : arm) -> a.body :: Option.to_list a.guard) arms)
  | Apply (g, xs) -> any (g :: xs)
  | Call c -> any (c.args @ Option.to_list c.body)
  | Window (window, order) ->
    any
      ((match window with
        | Shift { input; default; _ } -> input :: Option.to_list default
        | Position | Rank -> [])
       @ List.map fst order)
  | Record fs -> any (List.map snd fs)
  | Text pieces ->
    any
      (List.filter_map
         (function
           | Shown (x, _) -> Some x
           | Fixed _ -> None)
         pieces)

and exists_table f t =
  (match t.source with
   | Join j -> exists_table f j.left || exists_table f j.right
   | Read _ | Load _ | Bound _ -> false)
  || List.exists
       (fun s ->
          match s.step with
          | Filter x | Mutate { value = x; _ } -> exists f x
          | Summarize { measures; _ } -> List.exists (fun (_, x) -> exists f x) measures
          | Arrange keys -> List.exists (fun (x, _) -> exists f x) keys
          | Select _
          | Rename _
          | Take _
          | Distinct _
          | Pivot_longer _
          | Pivot_wider _
          | Assert_key _
          | Assert_present _
          | Assert_total _
          | Assert_cutoff _ -> false)
       (stages t)
;;

let columns e =
  let found = ref [] in
  ignore
    (exists
       (fun e ->
          (match e.node with
           | Column n when not (List.mem n !found) -> found := n :: !found
           | _ -> ());
          false)
       e);
  List.rev !found
;;

let reduces =
  exists (fun e ->
    match e.node with
    | Reduce _ | Window _ | Count -> true
    | _ -> false)
;;

let rec inlined e =
  match e.node with
  | Call { body = Some body; _ } -> inlined body
  | _ -> e
;;

let rec sources table =
  match table.source with
  | Read file -> [ file.path ]
  | Load { contract; file; _ } -> [ contract.path; file.path ]
  | Bound _ -> []
  | Join { left; right; _ } -> sources left @ sources right
;;

let rec files table =
  match table.source with
  | Read file -> [ file ]
  | Load _ | Bound _ -> []
  | Join { left; right; _ } -> files left @ files right
;;

let rec loaded_by table =
  match table.source with
  | Load { contract; _ } -> [ contract ]
  | Read _ | Bound _ -> []
  | Join { left; right; _ } -> loaded_by left @ loaded_by right
;;

let contracts table = List.map (fun (c : Contract.t) -> c.path) (loaded_by table)

let loaded items =
  let found = ref [] in
  let visit e =
    ignore
      (exists
         (fun e ->
            (match e.node with
             | Table t -> found := loaded_by t @ !found
             | _ -> ());
            false)
         e)
  in
  List.iter
    (function
      | Define (_, e) | Show e | Write (e, _) -> visit e
      | Variant _ -> ())
    items;
  List.sort_uniq (fun (a : Contract.t) b -> compare a.path b.path) !found
;;

let rec map_table f t =
  let step = function
    | Filter x -> Filter (f x)
    | Mutate m -> Mutate { m with value = f m.value }
    | Summarize s ->
      Summarize { s with measures = List.map (fun (n, x) -> n, f x) s.measures }
    | Arrange keys -> Arrange (List.map (fun (x, d) -> f x, d) keys)
    | ( Select _
      | Rename _
      | Take _
      | Distinct _
      | Pivot_longer _
      | Pivot_wider _
      | Assert_key _
      | Assert_present _
      | Assert_total _
      | Assert_cutoff _ ) as s -> s
  in
  let source =
    match t.source with
    | Join j -> Join { j with left = map_table f j.left; right = map_table f j.right }
    | s -> s
  in
  let stages_rev =
    List.fold_left (fun rev s -> { s with step = step s.step } :: rev) [] (stages t)
  in
  { t with source; stages_rev }
;;

let map_arms f arms =
  List.map
    (fun (a : arm) -> { a with guard = Option.map f a.guard; body = f a.body })
    arms
;;

let map f e =
  let node : node =
    match e.node with
    | (Constant _ | Absent | Absolute_path _ | Variable _ | Column _ | Count | Table _) as
      node -> node
    | Builtin (r, xs) -> Builtin (r, List.map f xs)
    | Reduce (r, d, x) -> Reduce (r, d, f x)
    | Window (window, order) ->
      Window
        ( (match window with
           | Shift s ->
             Shift { s with input = f s.input; default = Option.map f s.default }
           | (Position | Rank) as w -> w)
        , List.map (fun (x, d) -> f x, d) order )
    | Unary (op, x) -> Unary (op, f x)
    | Binary (op, a, b) -> Binary (op, f a, f b)
    | Convert x -> Convert (f x)
    | Lift (bound, body) -> Lift (List.map (fun (id, x) -> id, f x) bound, f body)
    | Each (bound, body) -> Each (List.map (fun (id, x) -> id, f x) bound, f body)
    | If (a, b, c) -> If (f a, f b, f c)
    | Coalesce (a, b) -> Coalesce (f a, f b)
    | Require x -> Require (f x)
    | Guarded (s, x) -> Guarded (f s, f x)
    | Match (x, arms) -> Match (f x, map_arms f arms)
    | Lambda (ids, body) -> Lambda (ids, f body)
    | Apply (g, xs) -> Apply (f g, List.map f xs)
    | Call c ->
      Call
        { c with
          args = List.map f c.args
        ; body = Option.map f c.body
        ; inline = Option.map f c.inline
        }
    | Construct (n, xs) -> Construct (n, List.map f xs)
    | Let (id, v, body) -> Let (id, f v, f body)
    | Tuple xs -> Tuple (List.map f xs)
    | List xs -> List (List.map f xs)
    | Record fs -> Record (List.map (fun (n, x) -> n, f x) fs)
    | Field (x, n) -> Field (f x, n)
    | Member (x, set) -> Member (f x, f set)
    | Sequence (a, b) -> Sequence (f a, f b)
    | Element (x, i) -> Element (f x, Option.map f i)
    | Slice (x, a, b) -> Slice (f x, Option.map f a, Option.map f b)
    | Foreign (m, g, xs) -> Foreign (m, g, List.map f xs)
    | Text pieces ->
      Text
        (List.map
           (function
             | Shown (x, s) -> Shown (f x, s)
             | p -> p)
           pieces)
  in
  { e with node }
;;

let children e =
  let found = ref [] in
  ignore
    (map
       (fun x ->
          found := x :: !found;
          x)
       e);
  List.rev !found
;;

let rec rewrite f e =
  let e = map (rewrite f) (f e) in
  match e.node with
  | Table t -> { e with node = Table (map_table (rewrite f) t) }
  | _ -> e
;;

let iter f e =
  ignore
    (rewrite
       (fun x ->
          f x;
          x)
       e)
;;

let rec pattern_ids = function
  | Wildcard | Equals _ | Missing | Between _ -> []
  | Bind id -> [ id ]
  | Named (id, p) -> id :: pattern_ids p
  | Present p -> pattern_ids p
  | Fields fields -> List.map snd fields
  | Tag (_, ps) | Elements ps | Either ps -> List.concat_map pattern_ids ps
;;

let binders e =
  let found = ref [] in
  iter
    (fun x ->
       let bound =
         match x.node with
         | Lift (bound, _) | Each (bound, _) -> List.map fst bound
         | Let (id, _, _) -> [ id ]
         | Lambda (ids, _) -> ids
         | Match (_, arms) -> List.concat_map (fun a -> pattern_ids a.pattern) arms
         | _ -> []
       in
       List.iter
         (fun (id : id) ->
            if not (List.exists (fun (b : id) -> b.stamp = id.stamp) !found)
            then found := id :: !found)
         bound)
    e;
  List.rev !found
;;

let rename f =
  let rec pattern = function
    | (Wildcard | Equals _ | Missing | Between _) as p -> p
    | Bind i -> Bind (f i)
    | Named (i, p) -> Named (f i, pattern p)
    | Present p -> Present (pattern p)
    | Fields fields -> Fields (List.map (fun (n, i) -> n, f i) fields)
    | Tag (t, ps) -> Tag (t, List.map pattern ps)
    | Elements ps -> Elements (List.map pattern ps)
    | Either ps -> Either (List.map pattern ps)
  in
  let bound = List.map (fun (i, x) -> f i, x) in
  rewrite (fun e ->
    let node =
      match e.node with
      | Variable v -> Variable (f v)
      | Lift (b, body) -> Lift (bound b, body)
      | Each (b, body) -> Each (bound b, body)
      | Let (i, v, body) -> Let (f i, v, body)
      | Lambda (ids, body) -> Lambda (List.map f ids, body)
      | Match (s, arms) ->
        Match (s, List.map (fun a -> { a with pattern = pattern a.pattern }) arms)
      | node -> node
    in
    { e with node })
;;

let rec substitute (id : id) (value : expr) (e : expr) : expr =
  match e.node with
  | Variable v when v.stamp = id.stamp -> { e with node = value.node }
  | _ -> map (substitute id value) e
;;

let rec integer_arithmetic e =
  exists
    (fun e ->
       match e.node with
       | Binary ((Add | Sub | Mul), _, _) -> Types.scalar e.typ = Int
       | Call { inline = Some body; _ } -> integer_arithmetic body
       | _ -> false)
    e
;;

let called ids body =
  match body.node with
  | Call { helper; args; body = None; _ }
    when List.length ids = List.length args
         && List.for_all2
              (fun (id : id) arg ->
                 match arg.node with
                 | Variable v -> v.stamp = id.stamp
                 | _ -> false)
              ids
              args -> Some helper
  | _ -> None
;;

let rec unnamed (e : expr) =
  match e.node with
  | Let (id, value, body) -> substitute id value (unnamed body)
  | _ -> e
;;

let rec replace (bindings : (id * expr) list) (e : expr) : expr =
  match e.node with
  | Variable v ->
    (match List.find_opt (fun ((id : id), _) -> id.stamp = v.stamp) bindings with
     | Some (_, value) -> value
     | None -> e)
  | _ -> map (replace bindings) e
;;

let mentions ids =
  exists (fun e ->
    match e.node with
    | Variable v -> List.exists (fun (id : id) -> id.stamp = v.stamp) ids
    | _ -> false)
;;

let any_expression f items =
  List.exists
    (function
      | Define (_, e) | Show e | Write (e, _) -> exists f e
      | Variant _ -> false)
    items
;;

let tabular =
  any_expression (fun e ->
    match e.node with
    | Table _ -> true
    | _ -> false)
;;

let rec bounds_text = function
  | Between (low, high) ->
    List.exists
      (function
        | Some ((Text _ : constant), _) -> true
        | _ -> false)
      [ low; high ]
  | Present p | Named (_, p) -> bounds_text p
  | Tag (_, ps) | Elements ps | Either ps -> List.exists bounds_text ps
  | Wildcard | Bind _ | Equals _ | Missing | Fields _ -> false
;;

let orders_text =
  any_expression (fun e ->
    match e.node with
    | Binary ((Less | Less_equal | Greater | Greater_equal), a, _) ->
      Types.repr (Types.scalar a.typ) = String
    | Reduce (Fold (Least | Greatest), _, x) -> Types.repr (Types.scalar x.typ) = String
    | Match (_, arms) -> List.exists (fun arm -> bounds_text arm.pattern) arms
    | _ -> false)
;;
