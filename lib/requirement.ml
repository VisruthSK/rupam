module T = Types
module C = Draft

type kind =
  | Policy
  | Order
  | Group

type t =
  { stamp : int
  ; kind : kind
  ; reduced : T.t
  ; result : T.presence_var option
  ; depends : C.id list
  ; origin : Syntax.span
  ; reader : string
  ; via : (string * Syntax.span) option
  }

type ledger =
  { parameters : C.id list option
  ; locals : (int * C.id list) list ref
  ; pending : t list ref
  ; fresh : unit -> int
  }

let ledger ?parameters ~stamp () =
  { parameters; locals = ref []; pending = ref []; fresh = stamp }
;;

let outside ledger = { ledger with parameters = None }
let defining ledger = ledger.parameters <> None
let raised ledger = List.rev !(ledger.pending)
let same (a : C.id) (b : C.id) = a.stamp = b.stamp
let by_stamp (a : C.id) (b : C.id) = compare a.stamp b.stamp

let depends ledger (e : C.expr) =
  match ledger.parameters with
  | None -> []
  | Some parameters ->
    let found = ref [] in
    let add (id : C.id) =
      if not (List.exists (same id) !found) then found := id :: !found
    in
    C.iter
      (fun x ->
         match x.node with
         | Variable v ->
           List.iter (fun id -> if same id v then add id) parameters;
           Option.iter (List.iter add) (List.assoc_opt v.stamp !(ledger.locals))
         | _ -> ())
      e;
    List.rev !found
;;

let remember ledger (id : C.id) value =
  match depends ledger value with
  | [] -> ()
  | sources -> ledger.locals := (id.stamp, sources) :: !(ledger.locals)
;;

let record ledger r =
  let r = { r with stamp = ledger.fresh () } in
  ledger.pending := r :: !(ledger.pending);
  C.Pending r.stamp
;;

let flag presence = { (T.single T.Bool) with presence }

let decided ?result (policy : C.policy) (reduced : T.t) =
  Option.iter
    (fun result ->
       match policy with
       | Skip | Fail -> T.set_presence result false
       | Keep -> T.unify (flag result) (flag reduced.presence))
    result;
  C.Decided (if T.presence_now reduced.presence = Some false then Skip else policy)
;;

let reading ?result ledger origin ~name ~positional missing (v : C.expr) =
  let depends = depends ledger v in
  let record kind =
    record
      ledger
      { stamp = 0
      ; kind
      ; reduced = v.typ
      ; result
      ; depends
      ; origin
      ; reader = name
      ; via = None
      }
  in
  let policy =
    match missing with
    | Some p -> decided ?result p v.typ
    | None -> record Policy
  in
  if positional then ignore (record Order);
  if defining ledger && depends <> [] then ignore (record Group);
  policy
;;

let transform ledger = reading ledger

let reduction ?result ledger origin reduction =
  reading
    ?result
    ledger
    origin
    ~name:(Prelude.reduction_name reduction)
    ~positional:(Prelude.positional reduction)
;;

let discharge decisions =
  C.rewrite (fun (e : C.expr) ->
    match e.node with
    | Reduce (r, Pending stamp, x) when List.mem_assoc stamp decisions ->
      C.remake e (Reduce (r, List.assoc stamp decisions, x))
    | Window (Ranking ({ decision = Pending stamp; _ } as r), order)
      when List.mem_assoc stamp decisions ->
      C.remake
        e
        (Window
           ( Ranking
               { ties = r.ties; input = r.input; decision = List.assoc stamp decisions }
           , order ))
    | Window (Called ({ decision = Pending stamp; _ } as c), order)
      when List.mem_assoc stamp decisions ->
      C.remake e (Window (Called { c with decision = List.assoc stamp decisions }, order))
    | Window (So_far ({ decision = Pending stamp; _ } as s), order)
      when List.mem_assoc stamp decisions ->
      C.remake e (Window (So_far { s with decision = List.assoc stamp decisions }, order))
    | _ -> e)
;;

let instantiate ledger ~via ~parameters ~arguments ~copy ~missing requirements =
  let settled r = Option.map (fun p -> (copy (flag p)).T.presence) r.result in
  let again r =
    let sources =
      List.concat_map
        (fun (p, v) -> if List.exists (same p) r.depends then depends ledger v else [])
        (List.combine parameters arguments)
    in
    record
      ledger
      { r with
        reduced = copy r.reduced
      ; result = settled r
      ; depends = List.sort_uniq by_stamp sources
      ; via = (if defining ledger then None else Some via)
      }
  in
  let decisions =
    List.filter_map
      (fun r ->
         match r.kind, missing with
         | Policy, Some p -> Some (r.stamp, decided ?result:(settled r) p (copy r.reduced))
         | Policy, None -> Some (r.stamp, again r)
         | Order, _ ->
           ignore (again r);
           None
         | Group, _ ->
           if defining ledger then ignore (again r);
           None)
      requirements
  in
  discharge decisions
;;

let policy_message ?helper name =
  (match helper with
   | Some h -> h ^ " reduces a column that can be missing, through " ^ name ^ ". "
   | None -> name ^ " reads a column that can be missing. ")
  ^ "Say what to do with missing values: missing = skip ignores them, missing = keep \
     makes the result missing, missing = error stops the run"
;;

let decide r =
  match r.via with
  | _ when not (T.is_optional r.reduced) ->
    r.stamp, decided ?result:r.result Skip r.reduced
  | Some (helper, site) ->
    Diagnostic.fail
      ~span:site
      ~related:[ r.origin, r.reader ^ " reduces the column here" ]
      Missing_policy_required
      (policy_message ~helper r.reader)
  | None when T.shape_now r.reduced.shape = Some Vector ->
    Diagnostic.fail
      ~span:r.origin
      Missing_policy_required
      (r.reader
       ^ " reads a vector that can hold None. Say what to do with them: missing = skip, \
          keep or error")
  | None ->
    Diagnostic.fail ~span:r.origin Missing_policy_required (policy_message r.reader)
;;

let close ledger (e : C.expr) =
  C.iter (fun x -> T.default_numbers x.typ) e;
  List.iter (fun r -> T.default r.reduced) !(ledger.pending);
  discharge (List.map decide (List.filter (fun r -> r.kind = Policy) (raised ledger))) e
;;
