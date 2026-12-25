include Grammar

type expr = Types.t tree
type node = (Types.t, Types.t grammar) Core.form
type arm = (Types.t, Types.t grammar) Core.branch
type window = (Types.t, Types.t grammar) Core.windowed
type piece = (Types.t, Types.t grammar) Core.part
type table = (Types.t, expr) TransformIR.relation
type source = (Types.t, expr) TransformIR.origin
type domain = (Types.t, expr) TransformIR.axis
type grid = (Types.t, expr) TransformIR.cross
type literal_column = (Types.t, expr) TransformIR.literal
type join = (Types.t, expr) TransformIR.pairing
type stage = (Types.t, expr) TransformIR.staged
type fill = (Types.t, expr) TransformIR.filling
type step = (Types.t, expr) TransformIR.operation

let computed_domain e =
  computed_domain ~vector:(fun t -> Option.is_some (Types.vector_element t)) e
;;

let shape e =
  match Types.shape_now e.typ.Types.shape with
  | Some Column -> Columnar
  | Some (Scalar | Vector) | None -> Scalar
;;

let row table =
  { Types.fields = table.schema
  ; rest = Option.map (fun (t : Types.t) -> t.base) table.rest
  }
;;
