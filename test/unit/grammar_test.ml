open Rupam

type 't scale = { mapped : ('t, 't scale) Core.expression }

module Scales = Core.Traversal (struct
    type 't t = 't scale

    let exists f scale = f scale.mapped
    let map f scale = { mapped = f scale.mapped }

    let violation (typ : Ground.t) scale =
      if Ground.agree typ scale.mapped.typ then None else Some "a scale keeps its type"
    ;;

    let rows _ = [ Rows.Kept ]
    let effects _ = [ Core.Reads "palette.csv" ]
  end)

let expression typ node = Scales.solved (Lexing.dummy_pos, Lexing.dummy_pos) typ node
let columnar base = Ground.column Rows.none (Ground.single base)
let column ?(base = Ground.Float) name = expression (columnar base) (Core.Column name)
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
          | Column "price" -> Scales.remake e (Column "cost")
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
  and flag name = expression (columnar Bool) (Core.Column name) in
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
  let show ?(typ = amount.typ) node =
    Scales.operands (expression typ node)
    |> List.map (fun (rows, e) ->
      String.concat " " (Scales.columns e) ^ ": " ^ demand rows)
    |> String.concat "; "
    |> print_endline
  in
  show (If (flag "a", amount, column "other"));
  show (Coalesce (amount, column "other"));
  show ~typ:(columnar Bool) (Binary (And, flag "a", flag "b"));
  show ~typ:(columnar Bool) (Binary (Or, flag "a", flag "b"));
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

let%expect_test "a solved node that breaks a rule cannot be built" =
  let attempt build =
    print_endline
      (match build () with
       | (_ : Ground.t Scales.tree) -> "built"
       | exception Invalid_argument message -> message)
  in
  let amount = column "amount"
  and paid = expression (columnar Bool) (Core.Column "paid")
  and elsewhere =
    expression
      (Ground.column (Rows.fresh ()) (Ground.single Float))
      (Core.Column "elsewhere")
  in
  let node typ form () = expression typ form in
  attempt (node amount.typ (Core.If (paid, amount, amount)));
  attempt (node amount.typ (Core.If (amount, amount, amount)));
  attempt (node amount.typ (Core.If (paid, amount, paid)));
  attempt (node amount.typ (Core.Binary (Add, amount, elsewhere)));
  attempt (node amount.typ (Core.Binary (Add, amount, column ~base:Int "count")));
  attempt (node (Ground.single Int) (Core.Constant (Text "1")));
  attempt (node (Ground.single Int) Core.Absent);
  attempt (node (columnar Int) (Core.Embedded { mapped = amount }));
  attempt (fun () -> Scales.retype (Ground.single Bool) (scale amount));
  attempt (fun () ->
    Scales.rewrite
      (fun (e : Ground.t Scales.tree) ->
         match e.node with
         | Column "amount" -> paid
         | _ -> e)
      (expression amount.typ (Core.If (paid, amount, amount))));
  [%expect
    {|
    built
    Ill-typed Core at Column<Float>: a condition is a present Bool and both branches have the result's type
    Ill-typed Core at Column<Float>: a condition is a present Bool and both branches have the result's type
    Ill-typed Core at Column<Float>: every column operand has the same rows
    Ill-typed Core at Column<Float>: arithmetic on numbers takes two values of one number type
    Ill-typed Core at Int: a String literal has type String
    Ill-typed Core at Int: None has an optional type
    Ill-typed Core at Column<Int>: a scale keeps its type
    Ill-typed Core at Bool: a scale keeps its type
    Ill-typed Core at Column<Float>: a condition is a present Bool and both branches have the result's type
    |}]
;;

let%expect_test "a grammar says what its terms read" =
  List.iter
    (fun (Core.Reads path) -> print_endline path)
    (Scales.effects (logged (scale (scale (column "price")))));
  [%expect {| palette.csv |}]
;;
