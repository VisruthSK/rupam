open Rupam

type scale = { mapped : scale Core.expression }

module Scales = Core.Traversal (struct
    type t = scale

    let exists f scale = f scale.mapped
    let map f scale = { mapped = f scale.mapped }
  end)

let expression typ node = { Core.node; typ; span = Lexing.dummy_pos, Lexing.dummy_pos }
let column name = expression (Types.column (Types.single Float)) (Core.Column name)
let logged input = expression input.Core.typ (Core.Builtin (Prelude.Log, [ input ]))
let scale input = expression input.Core.typ (Core.Embedded { mapped = input })

let%expect_test "Core reads and rewrites the expressions of a grammar without tables" =
  let nested = scale (logged (scale (column "price"))) in
  let show e = print_endline (String.concat ", " (Scales.columns e)) in
  show nested;
  show
    (Scales.rewrite
       (fun e ->
          match e.node with
          | Column "price" -> { e with node = Column "cost" }
          | _ -> e)
       nested);
  Printf.printf "%b %b" (Scales.reads_rows nested) (Scales.reduces nested);
  [%expect
    {|
    price
    cost
    true false
    |}]
;;
