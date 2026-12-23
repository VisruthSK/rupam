open Rupam

type 't scale = { mapped : ('t, 't scale) Core.expression }

module Scales = Core.Traversal (struct
    type 't t = 't scale

    let exists f scale = f scale.mapped
    let map f scale = { mapped = f scale.mapped }
  end)

let expression typ node = { Core.node; typ; span = Lexing.dummy_pos, Lexing.dummy_pos }
let column name = expression (Ground.column (Ground.single Float)) (Core.Column name)
let logged input = expression input.Core.typ (Core.Builtin (Prelude.Log, [ input ]))
let scale input = expression input.Core.typ (Core.Embedded { mapped = input })

let%expect_test "Core reads and rewrites the expressions of a grammar without tables" =
  let nested = scale (logged (scale (column "price"))) in
  let show e = print_endline (String.concat ", " (Scales.columns e)) in
  show nested;
  show
    (Scales.rewrite
       (fun (e : Ground.t Scales.tree) ->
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

let%expect_test "each operand says which rows demand it" =
  let amount = column "amount"
  and flag name = expression (Ground.column (Ground.single Bool)) (Core.Column name) in
  let decision ((decider : Ground.t Scales.tree), (selection : Core.selection)) =
    String.concat " " (Scales.columns decider)
    ^
    match selection with
    | Holds -> " holds"
    | Fails -> " fails"
    | Is_missing -> " is missing"
    | Is_present -> " is present"
    | Not_false -> " is not false"
    | Not_true -> " is not true"
  in
  let demand : _ Core.demand -> string = function
    | Same_rows -> "same rows"
    | Selected decisions -> "where " ^ String.concat " and " (List.map decision decisions)
    | Matched arm -> Printf.sprintf "arm %d" arm
    | Whole_group -> "whole group"
  in
  let show node =
    Scales.operands (expression amount.typ node)
    |> List.map (fun (rows, e) ->
      String.concat " " (Scales.columns e) ^ ": " ^ demand rows)
    |> String.concat "; "
    |> print_endline
  in
  show (If (flag "a", amount, column "other"));
  show (Coalesce (amount, column "other"));
  show (Binary (And, flag "a", flag "b"));
  show (Binary (Or, flag "a", flag "b"));
  show (Binary (Add, amount, column "other"));
  show (Reduce (Mean, Decided Skip, amount));
  [%expect
    {|
    a: same rows; amount: where a holds; other: where a fails
    amount: same rows; other: where amount is missing
    a: same rows; b: where a is not false
    a: same rows; b: where a is not true
    amount: same rows; other: same rows
    amount: whole group
    |}]
;;
