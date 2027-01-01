open Sexplib0.Sexp_conv
open Core

type column_id = int [@@deriving sexp_of]

type join_kind =
  | Inner
  | Left
  | Right
  | Full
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

type check =
  { condition : string
  ; policy : policy
  ; warn_above : float option
  ; stop_above : float option
  }
[@@deriving sexp_of]

type ('t, 'e) relation =
  { source : ('t, 'e) origin
  ; stages_rev : ('t, 'e) staged list
  ; schema : (string * 't) list
  ; rest : 't option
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

and ('t, 'e) origin =
  | Read of 't file
  | Load of
      { contract : (Contract.t[@sexp.opaque])
      ; table : (Contract.table[@sexp.opaque])
      ; file : 't file
      }
  | Bound of id
  | Join of ('t, 'e) pairing
  | Bind_rows of ('t, 'e) relation list
  | Rows of ('t, 'e) literal list
  | Called of ('t, 'e) called

and ('t, 'e) input =
  { id : id
  ; table : ('t, 'e) relation
  }

and ('t, 'e) call =
  | Semi_join of
      { left : ('t, 'e) input
      ; right : ('t, 'e) input
      ; by : (string * string) list
      }

and ('t, 'e) called =
  { call : ('t, 'e) call
  ; meaning : ('t, 'e) relation
  }

and ('t, 'e) axis =
  | Observed of string list
  | Supplied of
      { name : string
      ; holds : 't
      ; values : 'e
      }

and ('t, 'e) cross =
  { among : (string * 't) list
  ; within : string list
  ; domains : ('t, 'e) axis list
  ; present : bool
  }

and ('t, 'e) literal =
  { column : string
  ; holds : 't
  ; cells : 'e list
  }

and 't file =
  { path : string
  ; location : string
  ; digest : string
  ; format : Input.format
  ; columns : (string * 't) list
  }

and ('t, 'e) pairing =
  { left : ('t, 'e) relation
  ; right : ('t, 'e) relation
  ; on : string list
  ; kind : join_kind
  ; relationship : relationship option
  ; covered : bool
  }

and ('t, 'e) staged =
  { step : ('t, 'e) operation
  ; at : Syntax.span
  }

and ('t, 'e) filling =
  { cell : 'e
  ; beside_missing : bool
  }

and ('t, 'e) operation =
  | Filter of 'e
  | Mutate of
      { name : string
      ; value : 'e
      ; by : string list
      }
  | Select of string list
  | Rename of (string * string) list
  | Summarize of
      { by : string list
      ; measures : (string * 'e) list
      }
  | Arrange of ('e * direction) list
  | Take of int
  | Sample of
      { n : 'e
      ; seed : 'e
      ; by : string list
      }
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
      ; fill : ('t, 'e) filling option
      ; discovered : bool
      }
  | Expand of ('t, 'e) cross
  | Complete of
      { grid : ('t, 'e) cross
      ; fill : (string * 'e) list
      ; everywhere : bool
      }
  | Validate of (check * 'e) list
  | Assert_key of string list
  | Assert_present of string list
  | Assert_total of string list
  | Assert_cutoff of
      { place : string
      ; count : int
      ; columns : string list
      }
[@@deriving sexp_of]

type ('t, 'e) query =
  | Table of ('t, 'e) relation
  | Lookup of ('t, 'e) relation
  | Pull of ('t, 'e) relation
[@@deriving sexp_of]

let join_name = function
  | Inner -> "inner"
  | Left -> "left"
  | Right -> "right"
  | Full -> "full"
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

let names table = List.map fst table.schema

let grid_columns g =
  g.within
  @ List.concat_map
      (function
        | Observed names -> names
        | Supplied { name; _ } -> [ name ])
      g.domains
;;

let grid_expressions g =
  List.filter_map
    (function
      | Observed _ -> None
      | Supplied { values; _ } -> Some values)
    g.domains
;;

let convert_grid ~typ f { among; within; domains; present } =
  { among = List.map (fun (name, t) -> name, typ t) among
  ; within
  ; present
  ; domains =
      List.map
        (function
          | Observed names -> Observed names
          | Supplied { name; holds; values } ->
            Supplied { name; holds = typ holds; values = f values })
        domains
  }
;;

let stages table = List.rev table.stages_rev
let inputs = function Semi_join { left; right; _ } -> [ left; right ]
let call_name = function Semi_join _ -> "semi_join"

let rec reads_only ids table =
  match table.source with
  | Bound id -> List.exists (fun known -> known.stamp = id.stamp) ids
  | Join { left; right; _ } -> reads_only ids left && reads_only ids right
  | Bind_rows tables -> List.for_all (reads_only ids) tables
  | Called { call; meaning } ->
    let given = inputs call in
    List.for_all (fun input -> reads_only ids input.table) given
    && reads_only (List.map (fun input -> input.id) given) meaning
  | Read _ | Load _ | Rows _ -> true
;;

let fits = function
  | Semi_join { left; right; by } ->
    by <> []
    && List.for_all
         (fun (l, r) ->
            List.mem_assoc l left.table.schema && List.mem_assoc r right.table.schema)
         by
;;

let called call ~meaning =
  if not (fits call)
  then invalid_arg ("TransformIR.called: " ^ call_name call ^ " names a column it lacks");
  if not (reads_only (List.map (fun input -> input.id) (inputs call)) meaning)
  then invalid_arg ("TransformIR.called: " ^ call_name call ^ " reads another table");
  { meaning with source = Called { call; meaning }; stages_rev = [] }
;;

let map_call f = function
  | Semi_join { left; right; by } ->
    let left = { left with table = f left.table } in
    Semi_join { left; right = { right with table = f right.table }; by }
;;

let map_called f { call; meaning } = { call = map_call f call; meaning = f meaning }

let performed { call; meaning } =
  let given = inputs call in
  let rec filled table =
    match table.source with
    | Bound id ->
      (match List.find_opt (fun input -> input.id.stamp = id.stamp) given with
       | Some { table = input; _ } ->
         { table with
           source = input.source
         ; stages_rev = table.stages_rev @ input.stages_rev
         }
       | None -> table)
    | Join j ->
      { table with source = Join { j with left = filled j.left; right = filled j.right } }
    | Bind_rows tables -> { table with source = Bind_rows (List.map filled tables) }
    | Called { call; meaning } ->
      { table with source = Called { call = map_call filled call; meaning } }
    | Read _ | Load _ | Rows _ -> table
  in
  filled meaning
;;

let add_stage at step table = { table with stages_rev = { step; at } :: table.stages_rev }

let table_span table =
  match table.stages_rev with
  | { at; _ } :: _ -> at
  | [] -> Lexing.dummy_pos, Lexing.dummy_pos
;;

let distinct_values table name =
  let typ = List.assoc name table.schema in
  { (add_stage
       (table_span table)
       (Distinct [ name ])
       (add_stage (table_span table) (Select [ name ]) table))
    with
    schema = [ name, typ ]
  ; keys = []
  ; order = None
  ; refinements = []
  ; relations = []
  }
;;

let column_id table name = List.find_index (fun (n, _) -> n = name) table.schema
let column_name table id = fst (List.nth table.schema id)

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

let operands = function
  | Filter x | Mutate { value = x; _ } -> [ x ]
  | Sample { n; seed; _ } -> [ n; seed ]
  | Summarize { measures; _ } -> List.map snd measures
  | Arrange keys -> List.map fst keys
  | Pivot_wider { fill = Some { cell; _ }; _ } -> [ cell ]
  | Validate checks -> List.map snd checks
  | Expand grid -> grid_expressions grid
  | Complete { grid; fill; _ } -> List.map snd fill @ grid_expressions grid
  | Select _ | Rename _ | Take _ | Distinct _ | Pivot_longer _
  | Pivot_wider { fill = None; _ }
  | Assert_key _ | Assert_present _ | Assert_total _ | Assert_cutoff _ -> []
;;

let columns_after step before =
  match step with
  | Filter _
  | Arrange _
  | Take _
  | Sample _
  | Distinct _
  | Complete _
  | Validate _
  | Assert_key _
  | Assert_present _
  | Assert_total _
  | Assert_cutoff _ -> Some before
  | Mutate { name; _ } -> Some (name :: before)
  | Select kept -> Some kept
  | Rename changes ->
    Some
      (List.map
         (fun name ->
            match List.find_opt (fun (_, old) -> old = name) changes with
            | Some (renamed, _) -> renamed
            | None -> name)
         before)
  | Summarize { by; measures } -> Some (by @ List.map fst measures)
  | Pivot_longer { ids; names_to; values_to; _ } -> Some (names_to :: values_to :: ids)
  | Pivot_wider { discovered = true; _ } -> None
  | Pivot_wider { ids; levels; _ } -> Some (ids @ levels)
  | Expand grid -> Some (grid_columns grid)
;;

let change : _ operation -> Rows.change = function
  | Mutate _
  | Select _
  | Rename _
  | Validate _
  | Assert_key _
  | Assert_present _
  | Assert_total _
  | Assert_cutoff _ -> Kept
  | Filter _ | Take _ | Sample _ | Distinct _ -> Chosen
  | Arrange _ -> Reordered
  | Summarize _ | Pivot_wider _ -> Collapsed
  | Pivot_longer _ | Expand _ | Complete _ -> Generated
;;

let rec exists_table f t =
  (match t.source with
   | Join j -> exists_table f j.left || exists_table f j.right
   | Bind_rows tables -> List.exists (exists_table f) tables
   | Rows columns -> List.exists (fun c -> List.exists f c.cells) columns
   | Called { call; meaning } ->
     List.exists (fun input -> exists_table f input.table) (inputs call)
     || exists_table f meaning
   | Read _ | Load _ | Bound _ -> false)
  || List.exists (fun s -> List.exists f (operands s.step)) (stages t)
;;

let rec sources table =
  match table.source with
  | Read file -> [ file.path ]
  | Load { contract; file; _ } -> [ contract.path; file.path ]
  | Bound _ -> []
  | Join { left; right; _ } -> sources left @ sources right
  | Bind_rows tables -> List.concat_map sources tables
  | Called { call; _ } -> List.concat_map (fun input -> sources input.table) (inputs call)
  | Rows _ -> []
;;

let rec files table =
  match table.source with
  | Read file -> [ file ]
  | Load _ | Bound _ | Rows _ -> []
  | Join { left; right; _ } -> files left @ files right
  | Bind_rows tables -> List.concat_map files tables
  | Called { call; _ } -> List.concat_map (fun input -> files input.table) (inputs call)
;;

let rec loaded_by table =
  match table.source with
  | Load { contract; _ } -> [ contract ]
  | Read _ | Bound _ | Rows _ -> []
  | Join { left; right; _ } -> loaded_by left @ loaded_by right
  | Bind_rows tables -> List.concat_map loaded_by tables
  | Called { call; _ } ->
    List.concat_map (fun input -> loaded_by input.table) (inputs call)
;;

let contracts table = List.map (fun (c : Contract.t) -> c.path) (loaded_by table)

let convert_step ~typ f = function
  | Filter x -> Filter (f x)
  | Mutate { name; value; by } -> Mutate { name; value = f value; by }
  | Summarize { by; measures } ->
    Summarize { by; measures = List.map (fun (n, x) -> n, f x) measures }
  | Arrange keys -> Arrange (List.map (fun (x, d) -> f x, d) keys)
  | Pivot_wider { ids; names_from; values_from; levels; fill; discovered } ->
    let fill =
      Option.map (fun { cell; beside_missing } -> { cell = f cell; beside_missing }) fill
    in
    Pivot_wider { ids; names_from; values_from; levels; fill; discovered }
  | Validate checks -> Validate (List.map (fun (c, x) -> c, f x) checks)
  | Sample { n; seed; by } ->
    let n = f n in
    Sample { n; seed = f seed; by }
  | Expand grid -> Expand (convert_grid ~typ f grid)
  | Complete { grid; fill; everywhere } ->
    Complete
      { grid = convert_grid ~typ f grid
      ; fill = List.map (fun (n, x) -> n, f x) fill
      ; everywhere
      }
  | ( Select _
    | Rename _
    | Take _
    | Distinct _
    | Pivot_longer _
    | Assert_key _
    | Assert_present _
    | Assert_total _
    | Assert_cutoff _ ) as s -> s
;;

let convert_schema typ = List.map (fun (name, t) -> name, typ t)

let convert_file ~typ { path; location; digest; format; columns } =
  { path; location; digest; format; columns = convert_schema typ columns }
;;

let rec convert_table ~typ f t =
  let source =
    match t.source with
    | Read file -> Read (convert_file ~typ file)
    | Load { contract; table; file } ->
      Load { contract; table; file = convert_file ~typ file }
    | Bound id -> Bound id
    | Join { left; right; on; kind; relationship; covered } ->
      Join
        { left = convert_table ~typ f left
        ; right = convert_table ~typ f right
        ; on
        ; kind
        ; relationship
        ; covered
        }
    | Bind_rows tables -> Bind_rows (List.map (convert_table ~typ f) tables)
    | Called { call = Semi_join { left; right; by }; meaning } ->
      let input { id; table } = { id; table = convert_table ~typ f table } in
      let left = input left in
      let call = Semi_join { left; right = input right; by } in
      Called { call; meaning = convert_table ~typ f meaning }
    | Rows columns ->
      Rows
        (List.map
           (fun { column; holds; cells } ->
              { column; holds = typ holds; cells = List.map (f Rows.none) cells })
           columns)
  in
  let _, stages_rev =
    List.fold_left
      (fun (rows, rev) { step; at } ->
         ( Rows.after (change step) rows
         , { step = convert_step ~typ (f rows) step; at } :: rev ))
      (Rows.fresh (), [])
      (stages t)
  in
  { source
  ; stages_rev
  ; schema = convert_schema typ t.schema
  ; rest = Option.map typ t.rest
  ; keys = t.keys
  ; order = t.order
  ; restricted = t.restricted
  ; refinements = t.refinements
  ; relations = t.relations
  }
;;

let map_table f = convert_table ~typ:Fun.id (fun _ -> f)

let exists f = function
  | Table t | Lookup t | Pull t -> exists_table f t
;;

let convert ~typ f = function
  | Table t -> Table (convert_table ~typ f t)
  | Lookup t -> Lookup (convert_table ~typ f t)
  | Pull t -> Pull (convert_table ~typ f t)
;;

let map f = convert ~typ:Fun.id (fun _ -> f)

let changes (Table t | Lookup t | Pull t) =
  let source : Rows.change list =
    match t.source with
    | Join _ | Bind_rows _ | Called _ -> [ Combined ]
    | Read _ | Load _ | Bound _ | Rows _ -> [ Generated ]
  in
  source @ List.map (fun s -> change s.step) (stages t)
;;

let reads (Table t | Lookup t | Pull t) = sources t

let violation ~typed (typ : Ground.t) query =
  let named (row : Ground.row) t =
    let schema : Ground.row = Ground.closed t.schema in
    t.rest <> None
    || Ground.agree (Ground.single (Record row)) (Ground.single (Record schema))
  in
  let rec keyed t =
    match t.source with
    | Join { left; right; on; _ } ->
      let agrees key =
        match List.assoc_opt key left.schema, List.assoc_opt key right.schema with
        | Some a, Some b -> Ground.agree a b
        | None, _ -> left.rest <> None
        | _, None -> right.rest <> None
      in
      List.for_all agrees on && keyed left && keyed right
    | Bind_rows tables -> List.for_all keyed tables
    | Called { call; meaning } ->
      List.for_all (fun input -> keyed input.table) (inputs call) && keyed meaning
    | Read _ | Load _ | Bound _ | Rows _ -> true
  in
  let result, table =
    match query, Ground.payload typ with
    | Table t, Table row | Lookup t, Record row -> named row t, t
    | Pull t, _ ->
      ( (match t.schema with
         | [ (_, cell) ] -> Ground.agree typ (Ground.vector (Ground.element cell))
         | _ -> false)
      , t )
    | (Table t | Lookup t), _ -> false, t
  in
  let conditions = function
    | Filter x -> Ground.holds Bool (typed x)
    | Validate checks -> List.for_all (fun (_, x) -> Ground.holds Bool (typed x)) checks
    | _ -> true
  and together step =
    match List.filter_map (fun x -> Ground.rows (typed x)) (operands step) with
    | [] -> true
    | first :: rest -> List.for_all (Rows.same first) rest
  in
  let steps = List.map (fun s -> s.step) table.stages_rev in
  if not result
  then Some "a table term has the type of its schema"
  else if not (keyed table)
  then Some "both sides of a join have its key, with one type"
  else if not (List.for_all conditions steps)
  then Some "a filter or a validation takes a Bool"
  else if not (List.for_all together steps)
  then Some "the columns of one stage have the same rows"
  else None
;;
