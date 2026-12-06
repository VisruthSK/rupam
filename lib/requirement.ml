module T = Types
module C = TransformIR

type kind =
  | Policy
  | Order
  | Group

type t =
  { stamp : int
  ; kind : kind
  ; reduced : T.t
  ; depends : C.id list
  ; origin : Syntax.span
  ; reduction : Prelude.reduction
  ; via : (string * Syntax.span) option
  }

type ledger =
  { parameters : C.id list option
  ; locals : (int * C.id list) list ref
  ; pending : t list ref
  ; fresh : unit -> int
  }

type mark = t list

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

let raise ledger r =
  let r = { r with stamp = ledger.fresh () } in
  ledger.pending := r :: !(ledger.pending);
  C.Pending r.stamp
;;

let decided policy (reduced : T.t) =
  C.Decided (if T.presence_now reduced.presence = Some false then Skip else policy)
;;

let reduction ledger origin reduction missing (v : C.expr) =
  let depends = depends ledger v in
  let raise kind =
    raise
      ledger
      { stamp = 0; kind; reduced = v.typ; depends; origin; reduction; via = None }
  in
  let policy =
    match missing with
    | Some p -> decided p v.typ
    | None -> raise Policy
  in
  if Prelude.positional reduction then ignore (raise Order);
  if defining ledger && depends <> [] then ignore (raise Group);
  policy
;;

let discharge decisions =
  C.rewrite (fun (e : C.expr) ->
    match e.node with
    | Reduce (r, Pending stamp, x) when List.mem_assoc stamp decisions ->
      { e with node = Reduce (r, List.assoc stamp decisions, x) }
    | _ -> e)
;;

let instantiate ledger ~via ~parameters ~arguments ~copy ~missing requirements =
  let again r =
    let sources =
      List.concat_map
        (fun (p, v) -> if List.exists (same p) r.depends then depends ledger v else [])
        (List.combine parameters arguments)
    in
    raise
      ledger
      { r with
        reduced = copy r.reduced
      ; depends = List.sort_uniq by_stamp sources
      ; via = (if defining ledger then None else Some via)
      }
  in
  let decisions =
    List.filter_map
      (fun r ->
         match r.kind, missing with
         | Policy, Some p -> Some (r.stamp, decided p (copy r.reduced))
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

let mark ledger = !(ledger.pending)

let raised_since ledger mark kind =
  let rec since = function
    | rs when rs == mark -> false
    | r :: rest -> r.kind = kind || since rest
    | [] -> false
  in
  since !(ledger.pending)
;;

let fail span code message = Diagnostic.fail ~span code message

let policy_message ?helper reduction =
  let name = Prelude.name (Reduction reduction) in
  (match helper with
   | Some h -> h ^ " reduces a column that can be missing, through " ^ name ^ ". "
   | None -> name ^ " reads a column that can be missing. ")
  ^ "Say what to do with missing values: missing = skip ignores them, missing = keep \
     makes the result missing, missing = error stops the run"
;;

let decide r =
  match r.via with
  | _ when not (T.is_optional r.reduced) -> r.stamp, C.Decided C.Skip
  | Some (helper, site) ->
    Diagnostic.fail
      ~span:site
      ~related:
        [ r.origin, Prelude.name (Reduction r.reduction) ^ " reduces the column here" ]
      Missing_policy_required
      (policy_message ~helper r.reduction)
  | None when T.shape_now r.reduced.shape = Some Vector ->
    fail
      r.origin
      Missing_policy_required
      (Prelude.name (Reduction r.reduction)
       ^ " reads a vector that can hold None. Say what to do with them: missing = skip, \
          keep or error")
  | None -> fail r.origin Missing_policy_required (policy_message r.reduction)
;;

let close ledger (e : C.expr) =
  C.iter (fun x -> T.default_numbers x.typ) e;
  List.iter (fun r -> T.default r.reduced) !(ledger.pending);
  discharge (List.map decide (List.filter (fun r -> r.kind = Policy) (raised ledger))) e
;;
