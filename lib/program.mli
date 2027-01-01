include module type of struct
  include Grammar
end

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

type item =
  | Define of id * expr
  | Variant of string * (string * int) list
  | Show of expr
  | Write of expr * string

val shape : expr -> shape
val computed_domain : expr -> (Ground.t, Ground.t grammar) computed_domain option
val tabular : item list -> bool
val texts_ordered : item list -> bool
val loaded : item list -> Contract.t list
val inputs : item list -> string list
val tables : item list -> table list
val full_locations : item list -> string list
val on_this_computer : string -> string
val violation : item list -> string option
val sexp_of_item : item -> Sexplib0.Sexp.t
val sexp_of_expr : expr -> Sexplib0.Sexp.t
val sexp_of_table : table -> Sexplib0.Sexp.t
