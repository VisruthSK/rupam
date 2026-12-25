include module type of struct
  include Core
end

include module type of struct
  include TransformIR
end

type grammar = Transform of grammar Core.expression TransformIR.query

include Core.TRAVERSAL with type grammar := grammar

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

type item =
  | Define of id * expr
  | Variant of string * (string * int) list
  | Show of expr
  | Write of expr * string

val map_grammar : (expr -> expr) -> grammar -> grammar
val table : table -> node
val lookup : table -> node
val table_of : expr -> table option
val tabular : item list -> bool
val texts_ordered : item list -> bool
val loaded : item list -> Contract.t list
val sexp_of_expr : expr -> Sexplib0.Sexp.t
val sexp_of_table : table -> Sexplib0.Sexp.t
val sexp_of_item : item -> Sexplib0.Sexp.t
