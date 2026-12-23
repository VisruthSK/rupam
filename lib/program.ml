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

let loaded items =
  let found = ref [] in
  let visit e =
    match e.node with
    | Embedded (Transform (Table t | Lookup t)) -> found := loaded_by t @ !found
    | _ -> ()
  in
  List.iter
    (function
      | Define (_, e) | Show e | Write (e, _) -> iter visit e
      | Variant _ -> ())
    items;
  List.sort_uniq (fun (a : Contract.t) b -> compare a.path b.path) !found
;;
