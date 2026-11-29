module T = Types
module C = TransformIR

type parameter =
  { name : string
  ; id : C.id
  }

type requirement =
  { stamp : int
  ; reduced : T.t
  ; depends : C.id list
  ; origin : Syntax.span
  ; reduction : Prelude.reduction
  ; via : (string * Syntax.span) option
  }

type lift =
  { over_vectors : bool
  ; over_absence : bool
  }

type helper =
  { id : C.id
  ; parameters : parameter list
  ; scheme : T.scheme
  ; body : C.expr
  ; requirements : requirement list
  ; empty : T.presence_var
  ; shared : bool
  ; lifts : lift list
  }

type template =
  { params : string list
  ; body : Syntax.expr
  ; closure : env
  }

and binding =
  | Value of
      { id : C.id
      ; scheme : T.scheme
      }
  | Table_value of
      { id : C.id
      ; table : C.table
      }
  | Helper of helper
  | Table_function of template
  | Constructor of
      { scheme : T.scheme
      ; arity : int
      }
  | Inline of C.expr
  | Contract of Contract.t
  | Module of string

and env =
  { names : (string * binding) list
  ; inputs : inputs
  ; types : (string * T.scheme) list
  ; variants : (string * (string * T.scheme) list) list
  ; missing : C.policy option
  ; group_missing : C.policy option
  ; directory : string
  ; strict : bool
  ; supply : int ref
  ; elaborated : int ref
  }

and inputs =
  { columns : string -> Input.column list
  ; digest : string -> string
  ; contract : string -> Contract.t
  }

let unresolved path =
  Diagnostic.fail
    Unreadable_input
    ("The compiler was given no way to read " ^ path ^ "; resolve inputs before checking")
;;

let offline = { columns = unresolved; digest = unresolved; contract = unresolved }

let empty ?(inputs = offline) ~directory ~strict () =
  { names = []
  ; inputs
  ; types = []
  ; variants = []
  ; missing = None
  ; group_missing = None
  ; directory
  ; strict
  ; supply = ref 0
  ; elaborated = ref 0
  }
;;

let fresh_id env name =
  incr env.supply;
  { C.name; stamp = !(env.supply) }
;;

let fail span code message = Diagnostic.fail ~span code message
let bind env name binding = { env with names = (name, binding) :: env.names }

let table_parameters template =
  let piped = ref [] in
  let rec visit (x : Syntax.expr) =
    (match x.form with
     | Pipe ({ form = Name (Bare, p); _ }, _) -> piped := p :: !piped
     | _ -> ());
    ignore
      (Syntax.map
         (fun child ->
            visit child;
            child)
         x)
  in
  visit template.body;
  List.filter (fun p -> List.mem p !piped) template.params
;;

let signature (h : helper) = T.display h.scheme.body

let clauses (h : helper) uses =
  let in_order names =
    List.filter_map
      (fun (p : parameter) -> if List.mem p.name names then Some p.name else None)
      h.parameters
  in
  let per_names =
    List.fold_left
      (fun groups (names, reduction) ->
         let reduction = Prelude.name (Reduction reduction) in
         match List.assoc_opt names groups with
         | Some reductions ->
           List.map
             (fun (n, rs) ->
                if n = names
                then n, List.sort_uniq compare (reduction :: reductions)
                else n, rs)
             groups
         | None -> groups @ [ names, [ reduction ] ])
      []
      uses
  in
  List.fold_left
    (fun merged (names, reductions) ->
       if List.exists (fun (_, rs) -> rs = reductions) merged
       then
         List.map
           (fun (ns, rs) -> if rs = reductions then in_order (ns @ names), rs else ns, rs)
           merged
       else merged @ [ in_order names, reductions ])
    []
    per_names
;;

let reduced (h : helper) =
  let locals = ref [] in
  let sources (e : C.expr) =
    List.filter_map
      (fun (p : parameter) ->
         let through (id, names) = List.mem p.name names && C.mentions [ id ] e in
         if C.mentions [ p.id ] e || List.exists through !locals
         then Some p.name
         else None)
      h.parameters
  in
  let found = ref [] in
  ignore
    (C.exists
       (fun (e : C.expr) ->
          (match e.node with
           | Let (id, value, _) -> locals := (id, sources value) :: !locals
           | Reduce (r, _, x) ->
             (match sources x with
              | [] -> ()
              | names -> found := (names, r) :: !found)
           | _ -> ());
          false)
       h.body);
  List.rev !found
;;

let needs (h : helper) =
  let named (id : C.id) =
    List.find_map
      (fun (p : parameter) -> if p.id.stamp = id.stamp then Some p.name else None)
      h.parameters
  in
  let reductions = reduced h in
  let listed reductions = String.concat ", " reductions in
  let columnar =
    match T.repr h.scheme.body with
    | Arrow (types, _) ->
      List.filter_map
        (fun ((p : parameter), t) ->
           match T.repr t with
           | Column _ | Var _ -> Some p.name
           | Shaped (s, _) when T.allows s Column -> Some p.name
           | _ -> None)
        (List.combine h.parameters types)
    | _ -> []
  in
  let grouped =
    clauses
      h
      (List.filter
         (fun (names, _) -> List.exists (fun n -> List.mem n columnar) names)
         reductions)
  in
  let per_group =
    List.map
      (fun (names, reductions) ->
         Printf.sprintf
           "reduces %s per group (%s)"
           (String.concat " and " names)
           (listed reductions))
      grouped
  in
  let order =
    match
      List.filter_map
        (fun (_, r) -> if Prelude.positional r then Some r else None)
        reductions
      |> List.sort_uniq compare
      |> List.map (fun r -> Prelude.name (Reduction r))
    with
    | [] -> []
    | positional -> [ Printf.sprintf "needs row order (%s)" (listed positional) ]
  in
  let missing =
    List.map
      (fun (names, reductions) ->
         let which =
           if List.mem (names, reductions) grouped
           then ""
           else " (" ^ listed reductions ^ ")"
         in
         Printf.sprintf
           "needs missing = when %s can be missing%s"
           (String.concat " or " names)
           which)
      (clauses
         h
         (List.map
            (fun (r : requirement) ->
               List.sort_uniq compare (List.filter_map named r.depends), r.reduction)
            h.requirements))
  in
  per_group @ order @ missing
;;

let describe = function
  | Value { scheme; _ } -> Some (T.display scheme.body)
  | Table_value { table; _ } -> Some (T.display (T.Table (T.closed table.schema)))
  | Helper h -> Some (String.concat "; " (signature h :: needs h))
  | Table_function template ->
    let tables = table_parameters template in
    let kind p = p ^ ": " ^ if List.mem p tables then "Table" else "column" in
    Some
      ("("
       ^ String.concat ", " (List.map kind template.params)
       ^ ") -> "
       ^ if tables = [] then "column" else "Table")
  | Constructor { scheme; _ } -> Some (T.display scheme.body)
  | Contract _ -> Some "contract"
  | Module m -> Some ("module " ^ m)
  | Inline _ -> None
;;

let bindings env =
  let seen = Hashtbl.create 16 in
  List.filter_map
    (fun (n, b) ->
       if Hashtbl.mem seen n
       then None
       else (
         Hashtbl.add seen n ();
         Option.map (fun d -> n, b, d) (describe b)))
    env.names
  |> List.rev
;;

let lookup env name = List.assoc_opt name env.names

let helper env (id : C.id) =
  List.find_map
    (function
      | _, Helper h when h.id.stamp = id.stamp -> Some h
      | _ -> None)
    env.names
;;

let rec origin env (t : C.table) =
  match t.source with
  | Read f -> Filename.basename f.path ^ ", schema read from the file"
  | Load { table; contract; _ } ->
    Printf.sprintf "%s in %s" table.name (Filename.basename contract.path)
  | Bound id ->
    (match
       List.find_map
         (function
           | _, Table_value { id = bound; table } when bound.stamp = id.stamp ->
             Some table
           | _ -> None)
         env.names
     with
     | Some table -> origin env table
     | None -> id.name)
  | Join j ->
    Printf.sprintf
      "%s join of %s and %s on %s"
      (C.join_name j.kind)
      (origin env j.left)
      (origin env j.right)
      j.key
;;
