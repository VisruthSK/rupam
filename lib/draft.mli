include module type of struct
  include Grammar
end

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

val shape : expr -> shape
val computed_domain : expr -> (Types.t, Types.t grammar) computed_domain option
val row : table -> Types.row
