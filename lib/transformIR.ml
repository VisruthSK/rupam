open Sexplib0.Sexp_conv
open Core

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

type check =
  { condition : string
  ; policy : policy
  ; warn_above : float option
  ; stop_above : float option
  }
[@@deriving sexp_of]

type 'e relation =
  { source : 'e origin
  ; stages_rev : 'e staged list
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

and 'e origin =
  | Read of file
  | Load of
      { contract : (Contract.t[@sexp.opaque])
      ; table : (Contract.table[@sexp.opaque])
      ; file : file
      }
  | Bound of id
  | Join of 'e pairing
  | Bind_rows of 'e relation list
  | Rows of 'e literal list

and 'e axis =
  | Observed of string list
  | Supplied of
      { name : string
      ; holds : Types.t
      ; values : 'e
      }

and 'e cross =
  { among : string list
  ; within : string list
  ; domains : 'e axis list
  ; present : bool
  }

and 'e literal =
  { column : string
  ; holds : Types.t
  ; cells : 'e list
  }

and file =
  { path : string
  ; location : string
  ; digest : string
  ; format : Input.format
  ; columns : (string * Types.t) list
  }

and 'e pairing =
  { left : 'e relation
  ; right : 'e relation
  ; key : string
  ; kind : join_kind
  ; relationship : relationship option
  ; covered : bool
  }

and 'e staged =
  { step : 'e operation
  ; at : Syntax.span
  }

and 'e filling =
  { cell : 'e
  ; beside_missing : bool
  }

and 'e operation =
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
      ; fill : 'e filling option
      ; discovered : bool
      }
  | Expand of 'e cross
  | Complete of
      { grid : 'e cross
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

type 'e query =
  | Table of 'e relation
  | Lookup of 'e relation
[@@deriving sexp_of]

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

let map_grid f g =
  { g with
    domains =
      List.map
        (function
          | Observed _ as d -> d
          | Supplied s -> Supplied { s with values = f s.values })
        g.domains
  }
;;

let stages table = List.rev table.stages_rev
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

let row table = { Types.fields = table.schema; rest = table.rest }

let rec exists_table f t =
  (match t.source with
   | Join j -> exists_table f j.left || exists_table f j.right
   | Bind_rows tables -> List.exists (exists_table f) tables
   | Rows columns -> List.exists (fun c -> List.exists f c.cells) columns
   | Read _ | Load _ | Bound _ -> false)
  || List.exists
       (fun s ->
          match s.step with
          | Filter x | Mutate { value = x; _ } -> f x
          | Summarize { measures; _ } -> List.exists (fun (_, x) -> f x) measures
          | Arrange keys -> List.exists (fun (x, _) -> f x) keys
          | Pivot_wider { fill = Some { cell; _ }; _ } -> f cell
          | Validate checks -> List.exists (fun (_, x) -> f x) checks
          | Expand grid -> List.exists f (grid_expressions grid)
          | Complete { grid; fill; _ } ->
            List.exists f (List.map snd fill @ grid_expressions grid)
          | Select _ | Rename _ | Take _ | Distinct _ | Pivot_longer _
          | Pivot_wider { fill = None; _ }
          | Assert_key _ | Assert_present _ | Assert_total _ | Assert_cutoff _ -> false)
       (stages t)
;;

let rec sources table =
  match table.source with
  | Read file -> [ file.path ]
  | Load { contract; file; _ } -> [ contract.path; file.path ]
  | Bound _ -> []
  | Join { left; right; _ } -> sources left @ sources right
  | Bind_rows tables -> List.concat_map sources tables
  | Rows _ -> []
;;

let rec files table =
  match table.source with
  | Read file -> [ file ]
  | Load _ | Bound _ | Rows _ -> []
  | Join { left; right; _ } -> files left @ files right
  | Bind_rows tables -> List.concat_map files tables
;;

let rec loaded_by table =
  match table.source with
  | Load { contract; _ } -> [ contract ]
  | Read _ | Bound _ | Rows _ -> []
  | Join { left; right; _ } -> loaded_by left @ loaded_by right
  | Bind_rows tables -> List.concat_map loaded_by tables
;;

let contracts table = List.map (fun (c : Contract.t) -> c.path) (loaded_by table)

let rec map_table f t =
  let step = function
    | Filter x -> Filter (f x)
    | Mutate m -> Mutate { m with value = f m.value }
    | Summarize s ->
      Summarize { s with measures = List.map (fun (n, x) -> n, f x) s.measures }
    | Arrange keys -> Arrange (List.map (fun (x, d) -> f x, d) keys)
    | Pivot_wider p ->
      Pivot_wider
        { p with fill = Option.map (fun fill -> { fill with cell = f fill.cell }) p.fill }
    | Validate checks -> Validate (List.map (fun (c, x) -> c, f x) checks)
    | Expand grid -> Expand (map_grid f grid)
    | Complete c ->
      Complete
        { c with grid = map_grid f c.grid; fill = List.map (fun (n, x) -> n, f x) c.fill }
    | ( Select _
      | Rename _
      | Take _
      | Distinct _
      | Pivot_longer _
      | Assert_key _
      | Assert_present _
      | Assert_total _
      | Assert_cutoff _ ) as s -> s
  in
  let source =
    match t.source with
    | Join j -> Join { j with left = map_table f j.left; right = map_table f j.right }
    | Bind_rows tables -> Bind_rows (List.map (map_table f) tables)
    | Rows columns ->
      Rows (List.map (fun c -> { c with cells = List.map f c.cells }) columns)
    | (Read _ | Load _ | Bound _) as s -> s
  in
  let stages_rev =
    List.fold_left (fun rev s -> { s with step = step s.step } :: rev) [] (stages t)
  in
  { t with source; stages_rev }
;;

let exists f = function
  | Table t | Lookup t -> exists_table f t
;;

let map f = function
  | Table t -> Table (map_table f t)
  | Lookup t -> Lookup (map_table f t)
;;
