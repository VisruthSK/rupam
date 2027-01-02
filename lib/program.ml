open Sexplib0.Sexp_conv
include Grammar

type expr = Ground.t tree
type node = (Ground.t, Ground.t grammar) Core.form
type arm = (Ground.t, Ground.t grammar) Core.branch
type window = (Ground.t, Ground.t grammar) Core.windowed
type piece = (Ground.t, Ground.t grammar) Core.part
type table = (Ground.t, expr) TransformIR.relation
type source = (Ground.t, expr) TransformIR.origin
type domain = (Ground.t, expr) TransformIR.axis
type grid = (Ground.t, expr) TransformIR.cross
type literal_column = (Ground.t, expr) TransformIR.literal
type join = (Ground.t, expr) TransformIR.pairing
type stage = (Ground.t, expr) TransformIR.staged
type fill = (Ground.t, expr) TransformIR.filling
type step = (Ground.t, expr) TransformIR.operation

let sexp_of_expr = sexp_of_tree Ground.sexp_of_t
let sexp_of_table = TransformIR.sexp_of_relation Ground.sexp_of_t sexp_of_expr

type item =
  | Define of id * expr
  | Variant of string * (string * int) list
  | Show of expr
  | Write of expr * string
[@@deriving sexp_of]

let computed_domain e = computed_domain ~vector:Ground.is_vector e

let shape e =
  match e.typ.Ground.shape with
  | Some (Column _) -> Columnar
  | Some (Scalar | Vector) | None -> Scalar
;;

let any_expression f items =
  List.exists
    (function
      | Define (_, e) | Show e | Write (e, _) -> f e
      | Variant _ -> false)
    items
;;

let tabular = any_expression (exists (fun e -> Option.is_some (table_of e)))
let texts_ordered = any_expression orders_text

let inputs items =
  List.concat_map
    (function
      | Define (_, e) | Show e | Write (e, _) ->
        List.map (fun (Reads path) -> path) (effects e)
      | Variant _ -> [])
    items
  |> List.sort_uniq String.compare
;;

let tables items =
  let found = ref [] in
  List.iter
    (function
      | Define (_, e) | Show e | Write (e, _) ->
        ignore
          (exists
             (fun e ->
                (match e.node with
                 | Embedded (Transform (Table t)) -> found := t :: !found
                 | _ -> ());
                false)
             e)
      | Variant _ -> ())
    items;
  List.rev !found
;;

let full_locations items =
  let read =
    List.concat_map (fun t -> List.map (fun f -> f.location) (files t)) (tables items)
  in
  let written =
    List.filter_map
      (function
        | Write (_, location) -> Some location
        | Define _ | Show _ | Variant _ -> None)
      items
  in
  List.filter Location.rooted (read @ written)
;;

let on_this_computer location =
  Printf.sprintf
    "`%s` is a full location, so this program works on this computer only. Put the file \
     in the project and write its path from there"
    location
;;

exception Violation of string

type binders =
  { values : (int * Ground.t) list
  ; columns : string list option
  ; constructors : (string * (string * int) list) list
  }

let violation items =
  let broken fmt = Printf.ksprintf (fun rule -> raise (Violation rule)) fmt in
  let bind scope named =
    { scope with
      values = List.map (fun ((id : id), typ) -> id.stamp, typ) named @ scope.values
    }
  in
  let bound scope (id : id) =
    match List.assoc_opt id.stamp scope.values with
    | Some typ -> typ
    | None -> broken "%s is read where nothing binds it" id.name
  in
  let rec walk scope (e : expr) =
    let within named = walk (bind scope named) in
    match e.node with
    | Variable id when id.stamp <> 0 ->
      if not (Ground.agree (bound scope id) e.typ)
      then broken "%s does not have the type its binder gives it" id.name
    | Column name ->
      if
        Option.fold scope.columns ~none:false ~some:(fun known ->
          not (List.mem name known))
      then broken "column %s does not exist in its stage" name
    | Let (id, value, body) ->
      walk scope value;
      within [ id, value.typ ] body
    | Lift (named, body) ->
      List.iter (fun (_, value) -> walk scope value) named;
      within (List.map (fun (id, value) -> id, value.typ) named) body
    | Each (named, body) ->
      List.iter (fun (_, value) -> walk scope value) named;
      let item (value : expr) =
        Option.value (Ground.vector_element value.typ) ~default:value.typ
      in
      within (List.map (fun (id, value) -> id, item value) named) body
    | Rowwise { values; body } ->
      List.iter (walk scope) values;
      walk { scope with columns = Some [ row_value ] } body
    | Lambda (ids, body) ->
      let parameters =
        match Ground.payload e.typ with
        | Arrow (parameters, _) -> parameters
        | _ -> List.map (fun _ -> Ground.anything) ids
      in
      within (List.combine ids parameters) body
    | Match (subject, arms) ->
      walk scope subject;
      List.iter
        (fun (arm : arm) ->
           let names =
             List.map (fun id -> id, Ground.anything) (pattern_ids arm.pattern)
           in
           Option.iter (within names) arm.guard;
           within names arm.body)
        arms
    | Construct (tag, arguments) ->
      let declared =
        match Ground.payload e.typ with
        | Variant (name, _) | Enum { name; _ } ->
          Option.bind (List.assoc_opt name scope.constructors) (List.assoc_opt tag)
        | _ -> None
      in
      (match declared with
       | Some arity when arity <> List.length arguments ->
         broken "constructor %s takes %d values" tag arity
       | _ -> List.iter (walk scope) arguments)
    | Embedded (Transform (Table t | Lookup t | Pull t)) -> table scope t
    | _ -> List.iter (walk scope) (children e)
  and table scope t =
    let start =
      match t.source with
      | Read file | Load { file; _ } -> Some (List.map fst file.columns)
      | Bound id ->
        (match Ground.payload (bound scope id) with
         | Table { fields; rest = None } -> Some (List.map fst fields)
         | _ -> None)
      | Join { left; right; _ } ->
        table scope left;
        table scope right;
        None
      | Bind_rows tables ->
        List.iter (table scope) tables;
        None
      | Rows columns ->
        List.iter (fun c -> List.iter (walk scope) c.cells) columns;
        Some (List.map (fun c -> c.column) columns)
    in
    ignore
      (List.fold_left
         (fun columns (stage : stage) ->
            List.iter (walk { scope with columns }) (TransformIR.operands stage.step);
            Option.bind columns (TransformIR.columns_after stage.step))
         start
         (stages t))
  in
  let item scope = function
    | Variant (name, constructors) ->
      { scope with constructors = (name, constructors) :: scope.constructors }
    | Define (id, value) ->
      walk scope value;
      bind scope [ id, value.typ ]
    | Show value | Write (value, _) ->
      walk scope value;
      scope
  in
  match
    List.fold_left item { values = []; columns = Some []; constructors = [] } items
  with
  | (_ : binders) -> None
  | exception Violation rule -> Some rule
;;

let loaded items =
  let found = ref [] in
  let visit e =
    match e.node with
    | Embedded (Transform (Table t | Lookup t | Pull t)) -> found := loaded_by t @ !found
    | _ -> ()
  in
  List.iter
    (function
      | Define (_, e) | Show e | Write (e, _) -> iter visit e
      | Variant _ -> ())
    items;
  List.sort_uniq (fun (a : Contract.t) b -> compare a.path b.path) !found
;;
