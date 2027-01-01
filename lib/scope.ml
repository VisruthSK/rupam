module T = Types
module C = Draft
module Stamps = Map.Make (Int)

type pack_columns =
  | Any_columns
  | Named_columns

type pack =
  { name : string
  ; columns : pack_columns
  }

type parameter =
  { name : string
  ; id : C.id
  }

type helper =
  { id : C.id
  ; parameters : parameter list
  ; scheme : T.scheme
  ; body : C.expr
  ; requirements : Requirement.t list
  ; requires : (Draft.id * Interval.t) list
  ; constants : (Draft.id * Prelude.row) list
  ; obligations : Types.t Fact.obligation list
  ; empty : T.presence_var
  ; shared : bool
  }

type defined =
  { base : T.base
  ; of_one_value : bool
  ; counts_truth : bool
  }

type template =
  { params : string list
  ; pack : pack option
  ; keys : string list
  ; tables : string list
  ; gives_table : bool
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
  | Shared_constructor of string list
  | Wrapper of T.newtype
  | Inline of
      { value : C.expr
      ; rows : Rows.t
      }
  | Contract of Contract.t
  | Module of string

and env =
  { names : (string * binding) list
  ; library : (string * binding) list
  ; defined : (string * defined) list
  ; inputs : inputs
  ; types : (string * T.scheme) list
  ; refined : (string * Interval.t) list
  ; aliases : (string * (string list * Syntax.annotation)) list
  ; known : Interval.t Stamps.t
  ; constants : Constant.known
  ; variants : (string * (string * T.scheme) list) list
  ; missing : C.policy option
  ; group_missing : C.policy option
  ; directory : string
  ; strict : bool
  ; supply : int ref
  ; elaborated : int ref
  ; binding : string option
  ; pending_rev : Program.item list
  }

and inputs =
  { columns : string -> Input.column list
  ; digest : string -> string
  ; contract : string -> Contract.t
  ; absent : string -> string list option
  ; levels : env -> Program.table -> string -> string list
  }

let unresolved path =
  Diagnostic.fail
    Unreadable_input
    ("The compiler was given no way to read " ^ path ^ "; resolve inputs before checking")
;;

let undiscovered env _ column =
  Diagnostic.fail
    Pending_schema
    (Printf.sprintf
       "The columns of this pivot are the values of %s, which are not known until the \
        analysis runs. Run it in a session, or run rupam lock to commit them. To fix \
        them in the source, write levels ="
       column
     ^
     match env.binding with
     | Some _ -> ""
     | None -> ". Naming the pivot with := lets the lock record it")
;;

let offline =
  { columns = unresolved
  ; digest = unresolved
  ; contract = unresolved
  ; absent = (fun _ -> None)
  ; levels = undiscovered
  }
;;

let empty ?(inputs = offline) ~library ~defined ~directory ~strict () =
  { names = []
  ; library
  ; defined
  ; inputs
  ; types = []
  ; refined = []
  ; aliases = []
  ; known = Stamps.empty
  ; constants = Stamps.empty
  ; variants = []
  ; missing = None
  ; group_missing = None
  ; directory
  ; strict
  ; supply = ref 0
  ; elaborated = ref 0
  ; binding = None
  ; pending_rev = []
  }
;;

let alias n = "\xc2\xb7" ^ n

let unaliased n =
  if String.starts_with ~prefix:(alias "") n
  then String.sub n 2 (String.length n - 2)
  else n
;;

let fresh_id env name =
  incr env.supply;
  { C.name; stamp = !(env.supply) }
;;

let fail span code message = Diagnostic.fail ~span code message
let bind env name binding = { env with names = (name, binding) :: env.names }

let constant_role (h : helper) (p : parameter) =
  List.find_map
    (fun ((id : C.id), row) -> if id.stamp = p.id.stamp then Some row else None)
    h.constants
;;

let signature (h : helper) =
  T.display
    ~constant:(List.map (fun p -> Option.is_some (constant_role h p)) h.parameters)
    h.scheme.body
;;

let parameter_types (h : helper) =
  match T.repr h.scheme.body.base with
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

let needs (h : helper) =
  let listed = String.concat ", " in
  let of_kind kind =
    List.filter (fun (r : Requirement.t) -> r.kind = kind) h.requirements
  in
  let reads (r : Requirement.t) =
    List.filter
      (fun (p : parameter) ->
         List.exists (fun (id : C.id) -> id.stamp = p.id.stamp) r.depends)
      h.parameters
  in
  let columnar =
    List.filter_map
      (fun ((p : parameter), (t : T.t)) ->
         if T.allows t.shape Column then Some p else None)
      (List.combine h.parameters (parameter_types h))
  in
  let uses kind keep =
    List.concat_map
      (fun (r : Requirement.t) ->
         List.filter_map
           (fun p -> if keep p then Some (p.name, r.reader) else None)
           (reads r))
      (of_kind kind)
  in
  let grouped = clauses h (uses Requirement.Group (fun p -> List.memq p columnar)) in
  let positional =
    List.sort_uniq
      compare
      (List.filter_map
         (fun (r : Requirement.t) -> if reads r = [] then None else Some r.reader)
         (of_kind Requirement.Order))
  in
  let missing = clauses h (uses Requirement.Policy (fun _ -> true)) in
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

let library_helper (env : env) name =
  match List.assoc_opt name env.library with
  | Some (Helper h) -> Some h
  | Some _ | None -> None
;;

let describe = function
  | Value { scheme; _ } -> Some (T.display scheme.body)
  | Table_value { table; _ } ->
    let shape = T.display (T.single (Table (T.closed table.schema))) in
    let facts =
      List.filter_map
        (fun (name, _) ->
           Option.map
             (Interval.describe ~subject:name)
             (List.assoc_opt name table.refinements))
        table.schema
      @ List.map
          (fun (x, combination, y, i) ->
             let operator =
               match combination with
               | Draft.Difference -> " - "
               | Sum -> " + "
             in
             Interval.describe ~subject:(x ^ operator ^ y) i)
          table.relations
    in
    Some (if facts = [] then shape else shape ^ " where " ^ String.concat ", " facts)
  | Helper h -> Some (String.concat "; " (signature h :: needs h))
  | Table_function { params; pack; keys; tables; gives_table; _ } ->
    let kind p = p ^ ": " ^ if List.mem p tables then "Table" else "column" in
    Some
      ("("
       ^ String.concat
           ", "
           (List.map kind params
            @ List.map (fun name -> name ^ ": Keys") keys
            @ Option.to_list
                (Option.map
                   (fun (p : pack) ->
                      "..."
                      ^ p.name
                      ^
                      match p.columns with
                      | Any_columns -> ": columns"
                      | Named_columns -> ": named columns")
                   pack))
       ^ ") -> "
       ^ if tables = [] then "column" else if gives_table then "Table" else "value")
  | Constructor { scheme; _ } -> Some (T.display scheme.body)
  | Wrapper wrapped ->
    Some
      (T.display
         (T.single (Arrow ([ T.single wrapped.holds ], T.single (Newtype wrapped)))))
  | Shared_constructor owners -> Some ("constructor of " ^ String.concat " and " owners)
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

let evaluate env e =
  let callee id =
    Option.map
      (fun (h : helper) : Constant.callee ->
         let either (t : T.t) = T.allows t.shape Scalar && T.allows t.shape Vector in
         let by_item =
           match T.repr h.scheme.body.base with
           | Arrow (parameters, result) ->
             List.map (fun t -> either result && either t) parameters
           | _ -> invalid_arg "Scope.evaluate: a helper has a function type"
         in
         { parameters =
             List.map2
               (fun (p : parameter) by_item : Constant.parameter ->
                  { id = p.id; by_item })
               h.parameters
               by_item
         ; body = h.body
         })
      (helper env id)
  in
  Constant.evaluate ~callee env.constants e
;;

let rec origin : 't 'e. env -> ('t, 'e) C.relation -> string =
  fun env t ->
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
      (String.concat ", " j.on)
  | Called { call = Semi_join { left; right; by } as call; _ } ->
    Printf.sprintf
      "%s of %s and %s on %s"
      (C.call_name call)
      (origin env left.table)
      (origin env right.table)
      (String.concat ", " (List.map fst by))
  | Rows _ -> "a table written in the source"
  | Bind_rows tables -> "rows of " ^ String.concat " and " (List.map (origin env) tables)
;;
