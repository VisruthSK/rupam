module T = Types
module C = TransformIR

type role =
  | Ordinary
  | Deferred

type parameter =
  { name : string
  ; id : C.id
  ; role : role
  }

type requirement =
  { stamp : int
  ; element : T.t
  ; depends : C.id list
  ; origin : Syntax.span
  ; reduction : Prelude.reduction
  }

type helper =
  { id : C.id
  ; parameters : parameter list
  ; scheme : T.scheme
  ; result : C.shape
  ; body : C.expr
  ; requirements : requirement list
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

let signature (h : helper) =
  match h.scheme.body with
  | Arrow (params, result) ->
    T.signature
      (List.map2 (fun p (t : T.t) -> t, p.role = Deferred) h.parameters params)
      (result, h.result = Columnar)
  | t -> T.display t
;;

let needs (h : helper) =
  let named (id : C.id) =
    List.find_map
      (fun (p : parameter) -> if p.id.stamp = id.stamp then Some p.name else None)
      h.parameters
  in
  let groups =
    List.fold_left
      (fun groups (r : requirement) ->
         let names = List.sort_uniq compare (List.filter_map named r.depends) in
         let reduction = Prelude.name (Reduction r.reduction) in
         match List.assoc_opt names groups with
         | Some reductions when List.mem reduction reductions -> groups
         | Some reductions ->
           (names, reductions @ [ reduction ]) :: List.remove_assoc names groups
         | None -> groups @ [ names, [ reduction ] ])
      []
      h.requirements
  in
  List.map
    (fun (names, reductions) ->
       Printf.sprintf
         "needs missing = when %s can be missing (%s)"
         (String.concat " or " names)
         (String.concat ", " reductions))
    groups
;;

let describe = function
  | Value { scheme; _ } -> Some (T.display scheme.body)
  | Table_value { table; _ } -> Some (T.display (T.Table (T.closed table.schema)))
  | Helper h -> Some (String.concat "; " (signature h :: needs h))
  | Table_function template ->
    let tables = table_parameters template in
    let role p = p ^ ": " ^ if List.mem p tables then "Table" else "column" in
    Some
      ("("
       ^ String.concat ", " (List.map role template.params)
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
