open Sexplib0.Sexp_conv
include Core
include TransformIR

type grammar = Transform of grammar Core.expression TransformIR.query

let rec sexp_of_grammar (Transform q) =
  Sexplib0.Sexp.List
    [ Atom "Transform"
    ; TransformIR.sexp_of_query (Core.sexp_of_expression sexp_of_grammar) q
    ]
;;

let map_grammar f (Transform q) = Transform (TransformIR.map f q)

include Core.Traversal (struct
    type t = grammar

    let exists f (Transform q) = TransformIR.exists f q
    let map = map_grammar
  end)

type window = grammar Core.windowed
type call = grammar Core.application
type piece = grammar Core.part
type table = expr TransformIR.relation
type source = expr TransformIR.origin
type domain = expr TransformIR.axis
type grid = expr TransformIR.cross
type literal_column = expr TransformIR.literal
type join = expr TransformIR.pairing
type stage = expr TransformIR.staged
type fill = expr TransformIR.filling
type step = expr TransformIR.operation

let sexp_of_expr = Core.sexp_of_expression sexp_of_grammar
let sexp_of_table = TransformIR.sexp_of_relation sexp_of_expr

type item =
  | Define of id * expr
  | Variant of string * (string * int) list
  | Show of expr
  | Write of expr * string
[@@deriving sexp_of]

let table t = Embedded (Transform (Table t))
let lookup t = Embedded (Transform (Lookup t))

let table_of e =
  match e.node with
  | Embedded (Transform (Table t)) -> Some t
  | _ -> None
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
