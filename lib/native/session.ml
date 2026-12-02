type accepted =
  { source : Syntax.item
  ; items : TransformIR.item list
  }

type revision =
  { number : int
  ; env : Scope.env
  ; accepted : accepted list
  }

type host =
  { worker : Worker.t
  ; names : Host.names
  ; established : (int, unit) Hashtbl.t
  ; validated : (string, Digest.t) Hashtbl.t
  ; definitions : (int, TransformIR.table) Hashtbl.t
  ; mutable held : int
  ; mutable target : Target.t
  }

type published =
  { file : string
  ; arrow : Arrow_result.t
  }

type windows =
  { rows : offset:int -> limit:int -> published
  ; column : string -> published
  ; release : unit -> unit
  ; lock : Mutex.t
  ; mutable window : (int * published) option
  ; mutable columns : (string * published) list
  }

type contents =
  | Published of published
  | Windowed of windows

type result =
  { table : TransformIR.table
  ; ordering : string
  ; total : int
  ; contents : contents
  }

type reload =
  { changed : string list
  ; lost : Diagnostic.t list
  }

type t =
  { directory : string
  ; mutable project : Project.t
  ; mutable path : string option
  ; mutable current : revision
  ; mutable past : revision list
  ; mutable future : revision list
  ; mutable host : host option
  ; mutable saved : int option
  ; mutable results : (string * result) list
  ; snapshots : Snapshots.t
  ; mutable counter : int
  }

type draft =
  { preview_session : t
  ; active_worker : Worker.t option Atomic.t
  ; cancelled : bool Atomic.t
  }

type event =
  | Bound of string * string
  | Output of string
  | Value of string * Types.t
  | Table of Page.t
  | Viewed of Syntax.expr * result
  | Schema of int * (string * Types.t) list
  | Typed of Types.t
  | Histogram of string * Arrow_result.summary
  | Bars of string * Arrow_result.frequencies
  | Inspection_failed of Diagnostic.t
  | Reloaded of reload

let history_limit = 100
let result_limit = 8
let column_limit = 8
let remove path = if Sys.file_exists path then Sys.remove path

let drop (p : published) =
  Arrow_result.close p.arrow;
  remove p.file
;;

let discard r =
  match r.contents with
  | Published p -> drop p
  | Windowed w ->
    Mutex.protect w.lock (fun () ->
      Option.iter (fun (_, p) -> drop p) w.window;
      List.iter (fun (_, p) -> drop p) w.columns;
      w.window <- None;
      w.columns <- []);
    w.release ()
;;

let bytes r =
  match r.contents with
  | Published p -> (Unix.LargeFile.stat p.file).st_size |> Int64.to_int
  | Windowed _ -> 0
;;

let create ~project ~directory =
  let snapshots = Snapshots.create () in
  { directory
  ; project
  ; path = None
  ; current =
      { number = 0
      ; env =
          Scope.empty
            ~inputs:(Snapshots.inputs snapshots)
            ~directory
            ~strict:project.Project.strict.value
            ()
      ; accepted = []
      }
  ; past = []
  ; future = []
  ; host = None
  ; saved = None
  ; results = []
  ; snapshots
  ; counter = 0
  }
;;

let env t = t.current.env
let directory t = t.directory
let project t = t.project
let path t = t.path
let revision t = t.current.number
let items t = List.concat_map (fun a -> a.items) t.current.accepted
let target t = t.project.target.value

let close t =
  Option.iter (fun h -> Worker.stop h.worker) t.host;
  List.iter (fun (_, r) -> discard r) t.results;
  t.results <- []
;;

let stop t =
  close t;
  t.host <- None
;;

let cache_bytes t = t.project.cache_mb.value * 1024 * 1024

let host ?(started = fun _ -> ()) t =
  let target = Project.require_target t.project in
  match t.host with
  | Some h when h.target.language = target.language ->
    started h.worker;
    if h.target <> target
    then (
      let module B = (val Backend.of_target target) in
      Worker.send h.worker B.preamble;
      h.target <- target);
    h
  | _ ->
    stop t;
    let worker =
      Worker.start (Runtime.resolve t.project target.language) target.language
    in
    let module B = (val Backend.of_target target) in
    let h =
      { worker
      ; names = Host.checking (B.names ())
      ; established = Hashtbl.create 64
      ; validated = Hashtbl.create 8
      ; definitions = Hashtbl.create 64
      ; held = 0
      ; target
      }
    in
    t.host <- Some h;
    started worker;
    Worker.send worker B.preamble;
    Worker.send
      worker
      (B.settings ~convert_csv:t.project.convert_csv.value ~cache_bytes:(cache_bytes t));
    h
;;

let fingerprint (contract : Contract.t) =
  let directory = Filename.dirname contract.path in
  let state path =
    match Unix.stat path with
    | s -> Printf.sprintf "%s %d %d %h %h" path s.st_size s.st_ino s.st_mtime s.st_ctime
    | exception Unix.Unix_error _ -> path ^ " missing"
  in
  let sources =
    List.filter_map
      (fun (table : Contract.table) ->
         Option.map
           (fun parquet -> state (Filename.concat directory parquet))
           table.parquet)
      contract.tables
  in
  Digest.string (String.concat "\n" (state contract.path :: sources))
;;

let validate h contracts =
  List.iter
    (fun (contract : Contract.t) ->
       let current = fingerprint contract in
       if Hashtbl.find_opt h.validated contract.path <> Some current
       then (
         Data_dict.validate contract.path;
         Hashtbl.replace h.validated contract.path current))
    contracts
;;

let run h items =
  match items with
  | [] -> ""
  | _ ->
    validate h (TransformIR.loaded items);
    List.iter
      (function
        | TransformIR.Define (id, { node = Table table; _ }) ->
          Hashtbl.replace h.definitions id.stamp table
        | _ -> ())
      items;
    let module B = (val Backend.of_target h.target) in
    Worker.evaluate h.worker (B.statements h.names items)
;;

let defined = function
  | TransformIR.Define (id, _) -> Some id.TransformIR.stamp
  | _ -> None
;;

let establish ?started t =
  let h = host ?started t in
  let pending =
    List.filter
      (fun item ->
         match item with
         | TransformIR.Define (id, _) -> not (Hashtbl.mem h.established id.stamp)
         | _ -> false)
      (items t)
  in
  ignore (run h pending);
  List.iter
    (fun i -> Option.iter (fun s -> Hashtbl.replace h.established s ()) (defined i))
    pending;
  h
;;

let commit t revision =
  t.past <- List.filteri (fun i _ -> i < history_limit) (t.current :: t.past);
  t.future <- [];
  t.current <- revision
;;

let ordering t (table : TransformIR.table) =
  let open TransformIR in
  let rec directions table =
    match
      List.find_map
        (function
          | { step = Arrange keys; _ } -> Some (List.map snd keys)
          | _ -> None)
        (List.rev table.stages)
    with
    | Some keys -> keys
    | None ->
      (match table.source with
       | Bound source ->
         List.find_map
           (function
             | Define (id, { node = Table table; _ }) when id = source ->
               Some (directions table)
             | _ -> None)
           (items t)
         |> Option.value ~default:[]
       | Read _ | Load _ | Join _ -> [])
  in
  match table.order with
  | None -> "unordered"
  | Some names ->
    let order = directions table in
    let keys =
      List.map2
        (fun name direction ->
           if List.mem name table.restricted
           then None
           else
             Some
               (Identifier.quote name
                ^
                match direction with
                | Ascending -> " asc"
                | Descending -> " desc"))
        (List.filteri (fun i _ -> i < List.length order) names)
        (List.filteri (fun i _ -> i < List.length names) order)
      |> List.filter_map Fun.id
    in
    (match keys with
     | [] -> "ordered"
     | _ -> "ordered by (" ^ String.concat ", " keys ^ ")")
;;

let definition h (table : TransformIR.table) =
  match table.source with
  | Bound id -> Hashtbl.find_opt h.definitions id.stamp
  | Read _ | Load _ | Join _ -> None
;;

let rec windowed h (table : TransformIR.table) =
  Windowed.rowwise table
  &&
  match table.source, definition h table with
  | Bound _, Some source -> windowed h source
  | Bound _, None -> false
  | (Read _ | Load _ | Join _), _ -> true
;;

let rec inputs h (table : TransformIR.table) =
  match table.source with
  | Read file | Load { file; _ } -> [ file ]
  | Bound _ -> Option.fold ~none:[] ~some:(inputs h) (definition h table)
  | Join { left; right; _ } -> inputs h left @ inputs h right
;;

let unchanged t h table =
  List.iter
    (fun (file : TransformIR.file) ->
       if
         Snapshots.changed t.snapshots ~missing:file.missing file.path ~digest:file.digest
       then Diagnostic.fail Input_changed (file.path ^ " changed on disk. Run this again"))
    (inputs h table)
;;

let steady t h table f =
  unchanged t h table;
  let value = f () in
  match unchanged t h table with
  | () -> value
  | exception exn ->
    drop value;
    raise exn
;;

let publish t h table render =
  steady t h table (fun () ->
    let file = Filename.temp_file "rupam" ".arrow" in
    match
      ignore (Worker.evaluate h.worker (render file));
      Arrow_result.open_ipc file
    with
    | arrow -> { file; arrow }
    | exception exn ->
      remove file;
      raise exn)
;;

let hold h (table : TransformIR.table) =
  match table.source, table.stages with
  | Bound _, [] -> table, ignore
  | _ ->
    let module B = (val Backend.of_target h.target) in
    h.held <- h.held + 1;
    let id : TransformIR.id = { name = "view"; stamp = -h.held } in
    let span = Lexing.dummy_pos, Lexing.dummy_pos in
    ignore
      (run
         h
         [ Define
             ( id
             , { node = Table table
               ; typ = Table (TransformIR.row table)
               ; shape = Scalar
               ; span
               } )
         ]);
    ( { table with source = Bound id; stages = [] }
    , fun () ->
        Hashtbl.remove h.definitions id.stamp;
        Worker.discard h.worker (B.release h.names id) )
;;

let count t h (table : TransformIR.table) ~computed =
  let module B = (val Backend.of_target h.target) in
  let counted = publish t h table (fun path -> B.rows h.names table ~computed ~path) in
  Fun.protect
    ~finally:(fun () -> drop counted)
    (fun () ->
       match Arrow_result.value counted.arrow 0 0 with
       | Int n -> Int64.to_int n
       | _ -> failwith "The backend returned no row count")
;;

let materialize t h ~ordering (table : TransformIR.table) =
  validate h (TransformIR.loaded_by table);
  let module B = (val Backend.of_target h.target) in
  let whole table = publish t h table (fun path -> B.result h.names table ~path) in
  if windowed h table
  then (
    let computed =
      match table.stages, definition h table with
      | [], Some source -> Windowed.computed source
      | _ -> Windowed.computed table
    in
    let held, release = hold h table in
    match count t h held ~computed with
    | exception exn ->
      release ();
      raise exn
    | total ->
      let rows ~offset ~limit =
        publish t h held (fun path -> B.window h.names held ~offset ~limit ~path)
      in
      let column name =
        let at = Lexing.dummy_pos, Lexing.dummy_pos in
        whole
          { held with
            stages = [ { step = Select [ name ]; at } ]
          ; schema = [ name, List.assoc name held.schema ]
          }
      in
      { table
      ; ordering
      ; total
      ; contents =
          Windowed
            { rows; column; release; lock = Mutex.create (); window = None; columns = [] }
      })
  else (
    let p = whole table in
    { table; ordering; total = Arrow_result.rows p.arrow; contents = Published p })
;;

let retain t =
  let _, _, kept, evicted =
    List.fold_left
      (fun (count, size, kept, evicted) (key, r) ->
         let size = size + bytes r in
         if count = 0 || (count < result_limit && size <= cache_bytes t)
         then count + 1, size, (key, r) :: kept, evicted
         else count + 1, size, kept, r :: evicted)
      (0, 0, [], [])
      t.results
  in
  t.results <- List.rev kept;
  List.iter discard evicted
;;

let result t (table : TransformIR.table) =
  let h = establish t in
  let key =
    Target.name h.target ^ Sexplib0.Sexp.to_string (TransformIR.sexp_of_table table)
    |> Digest.string
    |> Digest.to_hex
  in
  match List.assoc_opt key t.results with
  | Some r ->
    unchanged t h table;
    t.results <- (key, r) :: List.remove_assoc key t.results;
    r
  | None ->
    let r = materialize t h ~ordering:(ordering t table) table in
    t.results <- (key, r) :: t.results;
    retain t;
    r
;;

let column_index arrow name =
  let names = Arrow_result.names arrow in
  let rec find i =
    if i >= Array.length names
    then Diagnostic.fail Unknown_column ("!hist has no column " ^ name)
    else if names.(i) = name
    then i
    else find (i + 1)
  in
  find 0
;;

let ordering_of r = r.ordering
let total r = r.total

let window_rows r =
  let width = max 1 (List.length r.table.schema) in
  max 256 (min 4096 (131_072 / width))
;;

let covers r ~offset ~limit (first, (p : published)) =
  first <= offset && min r.total (offset + limit) <= first + Arrow_result.rows p.arrow
;;

let fetched w r ~offset ~limit =
  match w.window with
  | Some found when covers r ~offset ~limit found -> found
  | _ ->
    let size = max (window_rows r) limit in
    let first = max 0 (min (offset - ((size - limit) / 2)) (r.total - size)) in
    let p = w.rows ~offset:first ~limit:size in
    Option.iter (fun (_, old) -> drop old) w.window;
    w.window <- Some (first, p);
    first, p
;;

let ready r ~offset ~limit =
  match r.contents with
  | Published _ -> true
  | Windowed w ->
    limit <= 0
    || offset >= r.total
    || (Mutex.try_lock w.lock
        && Fun.protect
             ~finally:(fun () -> Mutex.unlock w.lock)
             (fun () -> Option.fold ~none:false ~some:(covers r ~offset ~limit) w.window)
       )
;;

let prepare r ~offset ~limit =
  match r.contents with
  | Published _ -> ()
  | Windowed w ->
    if limit > 0 && offset < r.total
    then Mutex.protect w.lock (fun () -> ignore (fetched w r ~offset ~limit))
;;

let page ?columns r ~offset ~limit =
  match r.contents with
  | Published p ->
    Page.of_arrow ?columns p.arrow ~ordering:r.ordering ~offset ~limit r.table.schema
  | Windowed w ->
    if columns = Some []
    then
      { Page.columns = []
      ; offset
      ; total = r.total
      ; ordering = r.ordering
      ; width = List.length r.table.schema
      }
    else
      Mutex.protect w.lock (fun () ->
        let first, p = fetched w r ~offset ~limit in
        let page =
          Page.of_arrow
            ?columns
            p.arrow
            ~ordering:r.ordering
            ~offset:(offset - first)
            ~limit
            r.table.schema
        in
        { page with offset; total = r.total })
;;

let with_column r name f =
  let open_column (p : published) =
    let arrow = Arrow_result.open_ipc p.file in
    Fun.protect
      ~finally:(fun () -> Arrow_result.close arrow)
      (fun () -> f arrow (column_index arrow name))
  in
  match r.contents with
  | Published p -> open_column p
  | Windowed w ->
    if not (List.mem_assoc name r.table.schema)
    then Diagnostic.fail Unknown_column ("!hist has no column " ^ name);
    Mutex.protect w.lock (fun () ->
      match List.assoc_opt name w.columns with
      | Some p -> open_column p
      | None ->
        let p = w.column name in
        List.iteri (fun i (_, old) -> if i >= column_limit - 1 then drop old) w.columns;
        w.columns <- (name, p) :: List.filteri (fun i _ -> i < column_limit - 1) w.columns;
        open_column p)
;;

let column_summary r name =
  if List.mem name r.table.restricted
  then Diagnostic.fail Restricted_output "This column is restricted";
  with_column r name (fun arrow column ->
    match Types.repr (Types.present (List.assoc name r.table.schema)) with
    | Float -> Arrow_result.Numeric (Arrow_result.summary arrow ~column)
    | Int ->
      let summary = Arrow_result.summary arrow ~column in
      let counts = Arrow_result.frequencies arrow ~column in
      Numeric { summary with distinct = counts.distinct }
    | String | Bool | Variant _ -> Frequencies (Arrow_result.frequencies arrow ~column)
    | _ -> Diagnostic.fail Unsupported_column_type "This column has no scalar summary")
;;

let bins (summary : Arrow_result.summary) =
  let h = summary.histogram in
  let present = Array.fold_left ( + ) 0 h.counts in
  let range = h.high -. h.low in
  if present < 2 || range <= 0.
  then 1
  else (
    let n = float_of_int present in
    let sturges = int_of_float (Float.ceil (Float.log2 n)) + 1 in
    let freedman =
      match summary.q1, summary.q3 with
      | Some q1, Some q3 when q3 > q1 ->
        int_of_float (Float.ceil (range /. (2. *. (q3 -. q1) /. Float.cbrt n)))
      | _ -> 0
    in
    max 1 (min 200 (max sturges freedman)))
;;

let histogram r name =
  with_column r name (fun arrow column ->
    let summary = Arrow_result.summary arrow ~column in
    { summary with histogram = Arrow_result.histogram arrow ~column ~bins:(bins summary) })
;;

let frequencies r name =
  with_column r name (fun arrow column -> Arrow_result.frequencies arrow ~column)
;;

let cell r ~row name =
  if List.mem name r.table.restricted
  then Diagnostic.fail Restricted_output "This column is restricted";
  let typ = List.assoc name r.table.schema in
  let value =
    match r.contents with
    | Published p -> Arrow_result.value p.arrow row (column_index p.arrow name)
    | Windowed w ->
      Mutex.protect w.lock (fun () ->
        let first, p = fetched w r ~offset:row ~limit:1 in
        Arrow_result.value p.arrow (row - first) (column_index p.arrow name))
  in
  ( typ
  , match Types.repr (Types.present typ), value with
    | Date, Int days -> Arrow_result.Date (Int64.to_int days)
    | _, value -> value )
;;

let table_of_result r = r.table
let preview t table ~offset ~limit = page (result t table) ~offset ~limit

let describe env (d : Syntax.declaration) =
  match d with
  | Let (name, _, _) ->
    (match Scope.lookup env name with
     | Some (Table_value _) | None -> []
     | Some b ->
       Option.fold ~none:[] ~some:(fun s -> [ Bound (name, s) ]) (Scope.describe b))
  | _ -> []
;;

let declare t (env, accepted, events) (source : Syntax.item) =
  let d = source.declaration in
  let env, items = Elaborate.item env source in
  let effects =
    List.filter
      (function
        | TransformIR.Define _ | Write _ -> true
        | Show _ | Variant _ -> false)
      items
  in
  let deferred =
    target t = None
    && List.for_all
         (function
           | TransformIR.Define _ -> true
           | _ -> false)
         effects
  in
  let events =
    if effects = [] || deferred
    then events
    else (
      let h = establish t in
      let output = run h effects in
      List.iter
        (fun i -> Option.iter (fun s -> Hashtbl.replace h.established s ()) (defined i))
        effects;
      if output = "" then events else Output output :: events)
  in
  let events = List.rev_append (describe env d) events in
  let events =
    match d, deferred with
    | Let (name, _, _), false ->
      (match Scope.lookup env name with
       | Some (Table_value { table; _ }) ->
         Schema (total (result t table), table.schema) :: events
       | _ -> events)
    | _ -> events
  in
  let events =
    List.fold_left
      (fun events (item : TransformIR.item) ->
         match item with
         | Show { node = Table table; _ } ->
           Table (preview t table ~offset:0 ~limit:20) :: events
         | Show e ->
           let h = establish t in
           Value (String.trim (run h [ item ]), e.typ) :: events
         | Define _ | Write _ | Variant _ -> events)
      events
      items
  in
  let accepted =
    match d with
    | Evaluate _
      when not
             (List.exists
                (function
                  | TransformIR.Write _ -> true
                  | _ -> false)
                items) -> accepted
    | _ -> { source; items } :: accepted
  in
  env, accepted, events
;;

let inspect t env (tap : Tap.t) =
  let _, shown =
    Elaborate.item env { declaration = Evaluate tap.subject; span = tap.subject.span }
  in
  match tap.kind, shown, tap.arguments with
  | Print, [ Show { node = Table table; _ } ], [] ->
    Table (preview t table ~offset:0 ~limit:20)
  | Print, [ (Show e as item) ], [] ->
    Value (String.trim (run (establish t) [ item ]), e.typ)
  | View, [ Show { node = Table table; _ } ], [] -> Viewed (tap.subject, result t table)
  | Schema, [ Show { node = Table table; _ } ], [] ->
    Schema (total (result t table), table.schema)
  | Schema, [ Show e ], [] -> Typed e.typ
  | Hist, [ Show { node = Table table; _ } ], [ (None, { form = Name (_, column); _ }) ]
    ->
    let r = result t table in
    Histogram (column, histogram r column)
  | Bar, [ Show { node = Table table; _ } ], [ (None, { form = Name (_, column); _ }) ] ->
    Bars (column, frequencies (result t table) column)
  | (View | Hist | Bar), _, _ ->
    Diagnostic.fail
      ~span:tap.subject.span
      Not_a_table
      "!view, !hist(column) and !bar(column) inspect a table"
  | _ ->
    Diagnostic.fail
      ~span:tap.subject.span
      Wrong_arguments
      "Unexpected arguments to an inspection"
;;

let step t (env, accepted, events) item =
  let item, taps = Tap.split item in
  let observe tap =
    match inspect t env tap with
    | event -> event
    | exception exn -> Inspection_failed (Diagnostic.of_exn exn)
  in
  let events = List.rev_append (List.map observe taps) events in
  match item with
  | Some item -> declare t (env, accepted, events) item
  | None -> env, accepted, events
;;

let submit t declarations =
  let env, accepted, events =
    List.fold_left (step t) (t.current.env, List.rev t.current.accepted, []) declarations
  in
  t.counter <- t.counter + 1;
  commit t { number = t.counter; env; accepted = List.rev accepted };
  List.rev events
;;

let changed_inputs t =
  let digest (file : TransformIR.file) =
    match (Snapshots.inputs t.snapshots).read ~missing:file.missing file.path with
    | snapshot -> Some snapshot.digest
    | exception (Diagnostic.Error _ | Sys_error _ | Failure _) -> None
  in
  let found = ref [] in
  let visit table =
    List.iter
      (fun (file : TransformIR.file) ->
         if not (List.mem file.path !found)
         then (
           match digest file with
           | Some current when current <> file.digest -> found := file.path :: !found
           | Some _ | None -> ()))
      (TransformIR.data table)
  in
  List.iter
    (function
      | TransformIR.Define (_, e) | Show e | Write (e, _) ->
        ignore
          (TransformIR.exists
             (fun e ->
                (match e.node with
                 | Table table -> visit table
                 | _ -> ());
                false)
             e)
      | Variant _ -> ())
    (items t);
  List.rev !found
;;

let reload t changed =
  let empty =
    { (Scope.empty
         ~inputs:t.current.env.inputs
         ~directory:t.directory
         ~strict:t.current.env.strict
         ())
      with
      supply = t.current.env.supply
    }
  in
  let env, accepted, lost =
    List.fold_left
      (fun (env, accepted, lost) { source; _ } ->
         match Elaborate.item env source with
         | env, items -> env, { source; items } :: accepted, lost
         | exception Diagnostic.Error d -> env, accepted, d :: lost)
      (empty, [], [])
      t.current.accepted
  in
  stop t;
  t.counter <- t.counter + 1;
  commit t { number = t.counter; env; accepted = List.rev accepted };
  { changed; lost = List.rev lost }
;;

let sync t =
  match changed_inputs t with
  | [] -> None
  | changed -> Some (reload t changed)
;;

let load t path =
  ignore
    (submit
       t
       (Frontend.read ~file:path (In_channel.with_open_text path In_channel.input_all)));
  t.path <- Some path;
  t.saved <- Some t.current.number
;;

let verify t items =
  let h = host t in
  let definitions =
    List.filter
      (function
        | TransformIR.Define _ -> true
        | _ -> false)
      items
  in
  ignore (run h definitions);
  List.iter
    (function
      | TransformIR.Define (id, { node = Table table; _ }) ->
        discard
          (materialize t h ~ordering:"" { table with source = Bound id; stages = [] })
      | _ -> ())
    definitions
;;

let check t (i : Syntax.item) = snd (Elaborate.item t.current.env i)

let established_table t source =
  let env = { t.current.env with inputs = Snapshots.established t.snapshots } in
  match Frontend.read source with
  | [ ({ declaration = Evaluate _; _ } as i) ] ->
    (match snd (Elaborate.item env i) with
     | [ Show { node = Table table; _ } ] -> Some table
     | _ -> None
     | exception Diagnostic.Error _ -> None)
  | _ -> None
  | exception Diagnostic.Error _ -> None
;;

let table_of t (e : Syntax.expr) =
  match check t { declaration = Evaluate e; span = e.span } with
  | [ Show { node = Table table; _ } ] -> table
  | _ -> Diagnostic.fail ~span:e.span Not_a_table "Expected a table expression"
;;

let table t source =
  match Frontend.read source with
  | [ ({ declaration = Evaluate _; _ } as i) ] ->
    (match check t i with
     | [ Show { node = Table table; _ } ] -> table
     | _ -> Diagnostic.fail Not_a_table "Expected a table expression")
  | _ -> Diagnostic.fail Not_a_table "Expected a table expression"
;;

let open_draft t =
  { preview_session = { t with host = None; results = []; past = []; future = [] }
  ; active_worker = Atomic.make None
  ; cancelled = Atomic.make false
  }
;;

let cancel_draft draft =
  Atomic.set draft.cancelled true;
  Option.iter Worker.cancel (Atomic.get draft.active_worker)
;;

let close_draft draft = stop draft.preview_session

let reset_cancelled_draft draft =
  if Atomic.get draft.cancelled
  then (
    close_draft draft;
    Atomic.set draft.active_worker None;
    Atomic.set draft.cancelled false)
;;

let preview_draft draft source =
  if Atomic.get draft.cancelled then raise Sys.Break;
  let t = draft.preview_session in
  let started worker =
    Atomic.set draft.active_worker (Some worker);
    if Atomic.get draft.cancelled
    then (
      Worker.cancel worker;
      raise Sys.Break)
  in
  ignore (sync t);
  let env = { t.current.env with supply = ref !(t.current.env.supply) } in
  let _, expr = Frontend.table_draft source in
  match snd (Elaborate.item env { declaration = Evaluate expr; span = expr.span }) with
  | [ Show { node = Table table; _ } ] ->
    materialize t (establish ~started t) ~ordering:(ordering t table) table
  | _ -> Diagnostic.fail ~span:expr.span Not_a_table "Expected a table expression"
;;

let release_draft = discard

type code =
  | Definition
  | Full
  | Expression

let code t ?(mode = Definition) target source =
  let target = Option.value target ~default:(Project.require_target t.project) in
  let module B = (val Backend.of_target target) in
  let names =
    match t.host with
    | Some h when h.target.language = target.language -> Host.unchecked h.names
    | _ -> B.names ()
  in
  let items = items t in
  let defined name =
    List.find_index
      (function
        | TransformIR.Define (id, _) -> id.name = name
        | _ -> false)
      (List.rev items)
    |> Option.map (fun i -> List.length items - 1 - i)
  in
  match mode, defined (String.trim source) with
  | Definition, Some i -> B.statements names [ List.nth items i ]
  | Full, Some i -> fst (B.script (List.filteri (fun j _ -> j <= i) items))
  | (Definition | Full | Expression), _ -> B.table names (table t source)
;;

let warm t =
  match host t with
  | _ -> ()
  | exception Diagnostic.Error _ -> ()
;;

let set_target t target ~origin =
  t.project
  <- { t.project with target = { value = Some target; origin = Project.Session origin } };
  warm t
;;

let undo t =
  match t.past with
  | [] -> false
  | previous :: rest ->
    t.future <- t.current :: t.future;
    t.past <- rest;
    t.current <- previous;
    true
;;

let redo t =
  match t.future with
  | [] -> false
  | next :: rest ->
    t.past <- t.current :: t.past;
    t.future <- rest;
    t.current <- next;
    true
;;

let source t = Format.program (List.map (fun a -> a.source) t.current.accepted)

let save t path =
  Out_channel.with_open_bin path (fun ch -> output_string ch (source t ^ "\n"));
  t.path <- Some path;
  t.saved <- Some t.current.number
;;

let lock t =
  Snapshots.forget t.snapshots;
  ignore (sync t);
  match t.path, t.saved with
  | Some source, Some saved when saved = t.current.number ->
    Lock.establish ~project:t.project ~source (items t)
  | _ -> Diagnostic.fail Unsaved_analysis "Save the analysis with :save before locking it"
;;

let unsaved t = t.saved <> Some t.current.number
