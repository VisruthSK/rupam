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

type helper =
  { id : C.id
  ; parameters : parameter list
  ; scheme : T.scheme
  ; body : C.expr
  ; requirements : requirement list
  ; empty : T.presence_var
  ; shared : bool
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

let parameter_types (h : helper) =
  match T.repr h.scheme.body with
  | Arrow (types, _) -> types
  | _ -> []
;;

let clauses (h : helper) uses =
  List.fold_left
    (fun groups (p : parameter) ->
       match
         List.sort_uniq
           compare
           (List.filter_map (fun (n, r) -> if n = p.name then Some r else None) uses)
       with
       | [] -> groups
       | rs when List.mem_assoc rs groups ->
         List.map
           (fun (k, names) -> k, if k = rs then names @ [ p.name ] else names)
           groups
       | rs -> groups @ [ rs, [ p.name ] ])
    []
    h.parameters
;;

let reduced (h : helper) =
  let locals = ref [] in
  let sources (e : C.expr) =
    List.filter
      (fun (p : parameter) ->
         C.mentions [ p.id ] e
         || List.exists (fun (id, ps) -> List.memq p ps && C.mentions [ id ] e) !locals)
      h.parameters
  in
  let found = ref [] in
  ignore
    (C.exists
       (fun (e : C.expr) ->
          (match e.node with
           | Let (id, value, _) -> locals := (id, sources value) :: !locals
           | Reduce (r, _, x) -> found := List.map (fun p -> p, r) (sources x) @ !found
           | _ -> ());
          false)
       h.body);
  !found
;;

let needs (h : helper) =
  let name r = Prelude.name (Reduction r) in
  let listed = String.concat ", " in
  let columnar =
    List.filter_map
      (fun ((p : parameter), t) ->
         match T.repr t with
         | Column _ | Var _ -> Some p
         | Shaped (s, _) when T.allows s Column -> Some p
         | _ -> None)
      (List.combine h.parameters (parameter_types h))
  in
  let reduced = reduced h in
  let grouped =
    clauses
      h
      (List.filter_map
         (fun (p, r) -> if List.memq p columnar then Some (p.name, name r) else None)
         reduced)
  in
  let positional =
    List.sort_uniq
      compare
      (List.filter_map
         (fun (_, r) -> if Prelude.positional r then Some (name r) else None)
         reduced)
  in
  let missing =
    clauses
      h
      (List.concat_map
         (fun (r : requirement) ->
            List.filter_map
              (fun (p : parameter) ->
                 if List.exists (fun (id : C.id) -> id.stamp = p.id.stamp) r.depends
                 then Some (p.name, name r.reduction)
                 else None)
              h.parameters)
         h.requirements)
  in
  List.map
    (fun (rs, names) ->
       Printf.sprintf
         "reduces %s per group (%s)"
         (String.concat " and " names)
         (listed rs))
    grouped
  @ (if positional = [] then [] else [ "needs row order (" ^ listed positional ^ ")" ])
  @ List.map
      (fun (rs, names) ->
         Printf.sprintf
           "needs missing = when %s can be missing%s"
           (String.concat " or " names)
           (if List.mem (rs, names) grouped then "" else " (" ^ listed rs ^ ")"))
      missing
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
