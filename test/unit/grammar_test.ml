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

let logged input =
  expression input.Core.typ (Core.Invoke (Function.named "log", None, [ input ]))
;;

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
  show (Reduce (Defined Definition.mean, Decided Skip, amount));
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
    Ill-typed Core at Column<Float>: arithmetic takes two values its operator accepts and gives its type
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

let%expect_test "each form of a solved node takes and gives its declared types" =
  let amount = column "amount"
  and count = column ~base:Int "count"
  and name = column ~base:String "name"
  and day = column ~base:Date "day"
  and items = expression (Ground.vector (Ground.single Int)) (Core.List []) in
  let attempt rule typ node =
    Printf.printf
      "%s: %s\n"
      rule
      (match expression typ node with
       | (_ : Ground.t Scales.tree) -> "built"
       | exception Invalid_argument _ -> "refused")
  in
  let reduce r x : _ Core.form = Reduce (r, Decided Skip, x) in
  attempt "log of a Float" amount.typ (Invoke (Function.named "log", None, [ amount ]));
  attempt "log of a String" amount.typ (Invoke (Function.named "log", None, [ name ]));
  attempt
    "log of two values"
    amount.typ
    (Invoke (Function.named "log", None, [ amount; amount ]));
  attempt "floor that changes type" count.typ (Builtin (Floor, [ amount ]));
  attempt
    "mean of a Float"
    (Ground.single Float)
    (reduce (Defined Definition.mean) amount);
  attempt "mean of a String" (Ground.single Float) (reduce (Defined Definition.mean) name);
  attempt "sum that changes type" (Ground.single Float) (reduce (Fold Add) count);
  attempt "day difference" count.typ (Binary (Sub, day, day));
  attempt "sum of days" day.typ (Binary (Add, day, day));
  attempt "division of Int" amount.typ (Binary (Div, count, count));
  attempt "Int to Float" amount.typ (Convert count);
  attempt "String to Float" amount.typ (Convert name);
  attempt
    "lag with another type"
    amount.typ
    (Window
       ( Called
           { f = Window_function.lag
           ; input = count
           ; args = [ count ]
           ; decision = Decided Keep
           }
       , [] ));
  attempt "item of a vector" (Ground.single Int) (Element (items, None));
  attempt "item of another type" (Ground.single String) (Element (items, None));
  attempt "String among Int" (columnar Bool) (Member (name, items));
  attempt "constructor of a Float" amount.typ (Construct ("North", []));
  let one = expression (Ground.single Int) (Core.Constant (Int Integer.one)) in
  let arm pattern = [ { Core.pattern; guard = None; body = one } ] in
  attempt "Int pattern" one.typ (Match (one, arm (Equals (Int Integer.one))));
  attempt "String pattern on Int" one.typ (Match (one, arm (Equals (Text "1"))));
  [%expect
    {|
    log of a Float: built
    log of a String: refused
    log of two values: refused
    floor that changes type: refused
    mean of a Float: built
    mean of a String: refused
    sum that changes type: refused
    day difference: built
    sum of days: refused
    division of Int: refused
    Int to Float: built
    String to Float: refused
    lag with another type: refused
    item of a vector: built
    item of another type: refused
    String among Int: refused
    constructor of a Float: refused
    Int pattern: built
    String pattern on Int: refused
    |}]
;;

let%expect_test "a finished program reads only what is bound" =
  let at typ node = Program.solved (Lexing.dummy_pos, Lexing.dummy_pos) typ node in
  let id name stamp = { Program.name; stamp } in
  let one = at (Ground.single Int) (Constant (Int Integer.one)) in
  let read typ = at typ (Variable (id "x" 1)) in
  let show items =
    print_endline (Option.value (Program.violation items) ~default:"consistent")
  in
  show [ Define (id "x" 1, one); Show (read one.typ) ];
  show [ Show (read one.typ); Define (id "x" 1, one) ];
  show [ Define (id "x" 1, one); Show (read (Ground.single String)) ];
  show [ Show (at (columnar Float) (Column "price")) ];
  let region = Ground.single (Variant ("Region", [])) in
  show [ Variant ("Region", [ "North", 1 ]); Show (at region (Construct ("North", []))) ];
  [%expect
    {|
    consistent
    x is read where nothing binds it
    x does not have the type its binder gives it
    column price does not exist in its stage
    constructor North takes 1 values
    |}]
;;

let%expect_test "a table term has its schema's types and a join its key" =
  let side base : Program.table =
    { source = Rows []
    ; stages_rev = []
    ; schema = [ "k", Ground.single base ]
    ; rest = None
    ; keys = []
    ; order = None
    ; restricted = []
    ; refinements = []
    ; relations = []
    }
  in
  let join ?(on = [ "k" ]) base : Program.table =
    { (side Int) with
      source =
        Join
          { left = side Int
          ; right = side base
          ; on
          ; kind = Inner
          ; relationship = None
          ; covered = false
          }
    }
  in
  let attempt base table =
    let typ = Ground.single (Table (Ground.closed [ "k", Ground.single base ])) in
    print_endline
      (match
         Program.solved (Lexing.dummy_pos, Lexing.dummy_pos) typ (Program.table table)
       with
       | (_ : Program.expr) -> "built"
       | exception Invalid_argument message -> message)
  in
  attempt Int (side Int);
  attempt String (side Int);
  attempt Int (join Int);
  attempt Int (join String);
  attempt Int (join ~on:[ "k"; "missing" ] Int);
  [%expect
    {|
    built
    Ill-typed Core at Table<{k: String}>: a table term has the type of its schema
    built
    Ill-typed Core at Table<{k: Int}>: both sides of a join have its key, with one type
    Ill-typed Core at Table<{k: Int}>: both sides of a join have its key, with one type
    |}]
;;
