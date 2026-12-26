include module type of struct
  include Core
end

include module type of struct
  include TransformIR
end

type 't grammar = Transform of ('t, ('t, 't grammar) Core.expression) TransformIR.query

include Core.TRAVERSAL with type 't grammar := 't grammar

val sexp_of_tree : ('t -> Sexplib0.Sexp.t) -> 't tree -> Sexplib0.Sexp.t
val table : ('t, 't tree) relation -> ('t, 't grammar) form
val lookup : ('t, 't tree) relation -> ('t, 't grammar) form
val pull : ('t, 't tree) relation -> ('t, 't grammar) form
val table_of : 't tree -> ('t, 't tree) relation option
