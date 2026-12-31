include Core
include TransformIR

type 't grammar = Transform of ('t, ('t, 't grammar) Core.expression) TransformIR.query

include Core.Traversal (struct
    type 't t = 't grammar

    let exists f (Transform q) = TransformIR.exists f q
    let map f (Transform q) = Transform (TransformIR.map f q)

    let violation typ (Transform q) =
      TransformIR.violation ~typed:(fun (e : _ Core.expression) -> e.typ) typ q
    ;;

    let rows (Transform q) = TransformIR.changes q

    let effects (Transform q) =
      List.map (fun path -> Core.Reads path) (TransformIR.reads q)
    ;;
  end)

let sexp_of_tree sexp_of_typ =
  let rec tree e = Core.sexp_of_expression sexp_of_typ grammar e
  and grammar (Transform q) =
    Sexplib0.Sexp.List [ Atom "Transform"; TransformIR.sexp_of_query sexp_of_typ tree q ]
  in
  tree
;;

let table t = Embedded (Transform (Table t))
let lookup t = Embedded (Transform (Lookup t))
let pull t = Embedded (Transform (Pull t))

let table_of e =
  match e.node with
  | Embedded (Transform (Table t)) -> Some t
  | _ -> None
;;
