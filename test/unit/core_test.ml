open Rupam
open Rupam_native

let run source =
  match
    let env, items =
      Elaborate.program
        (Elaborate.environment ~inputs:Native.inputs ~directory:"." ~strict:true ())
        (Frontend.read source)
    in
    let values, shown = Reference.run ~root:(Sys.getcwd ()) [] items in
    List.iter
      (fun (name, binding, description) ->
         match (binding : Scope.binding) with
         | Value { id; scheme } ->
           Printf.printf
             "%s : %s = %s\n"
             name
             description
             (Reference.display
                (Ground.of_solved scheme.body)
                (List.assoc id.stamp values))
         | Helper _ | Table_function _ -> Printf.printf "%s : %s\n" name description
         | Table_value { id; _ } ->
           (match Reference.rows (List.assoc id.stamp values) with
            | Some (names, rows) ->
              Printf.printf "%s:\n" name;
              List.iter
                (fun row -> print_endline ("  " ^ String.concat "," row))
                (names :: rows)
            | None -> ())
         | _ -> ())
      (Scope.bindings env);
    List.iter
      (fun ((e : Program.expr), v) ->
         Printf.printf "%s : %s\n" (Reference.display e.typ v) (Ground.display e.typ))
      shown
  with
  | () -> ()
  | exception exn -> print_endline (Diagnostic.name (Diagnostic.of_exn exn).code)
;;

let%expect_test "date arithmetic stops at the reference calendar bounds" =
  run {|d"0001-01-01" - days(1)|};
  run {|d"0001-01-01" - months(1)|};
  run {|d"9999-12-31" + months(1)|};
  run {|d"9999-12-31" + days(1)|};
  [%expect
    {|
    dialect-capability
    dialect-capability
    dialect-capability
    dialect-capability
    |}]
;;

let explain source =
  match
    Elaborate.program
      (Elaborate.environment ~inputs:Native.inputs ~directory:"." ~strict:true ())
      (Frontend.read source)
  with
  | _ -> print_endline "accepted"
  | exception exn -> print_endline (Diagnostic.render (Diagnostic.of_exn exn))
;;

let elaborations source =
  let env = Elaborate.environment ~inputs:Native.inputs ~directory:"." ~strict:true () in
  ignore (Elaborate.program env (Frontend.read source));
  !(env.elaborated)
;;

let%expect_test "functions generalise and literals adapt" =
  run "square(x) := x * x\nsquare(3)\nsquare(1.5)";
  run "inc(x) := x + 1\n(inc(2), inc(2.5))";
  run "half(x) := x / 2\nhalf(9)";
  [%expect
    {|
    square : (Number) -> Number
    9 : Int
    2.25 : Float
    inc : (Number) -> Number
    (3, 3.5) : (Int, Float)
    half : (Number) -> Float
    4.5 : Float
    |}]
;;

let%expect_test "closures capture values, not names" =
  run "a := 2\nf(x) := x * a\na := 3\n4 |> f";
  [%expect
    {|
    f : (Number) -> Number
    a : Int = 3
    8 : Int
    |}]
;;

let%expect_test "guarded branches and overflow" =
  run "if (FALSE) 9_007_199_254_740_991 + 1 else 3";
  run "9_007_199_254_740_991 + 1";
  run "-9_007_199_254_740_991 - 1";
  run "3_000_000_000 * 3_000_000_000";
  run "9_007_199_254_740_992";
  run "9_007_199_254_740_991 * 1.0 - 9_007_199_254_740_990.0";
  run "1e308 * 1e308";
  [%expect
    {|
    3 : Int
    arithmetic-overflow
    arithmetic-overflow
    arithmetic-overflow
    int-range
    1.0 : Float
    arithmetic-overflow
    |}]
;;

let%expect_test "annotations" =
  run "shift(d: Float): Float := d + 1.0\nshift(3.0)";
  run "bad(x: Int): String := x";
  [%expect
    {|
    shift : (Float) -> Float
    4.0 : Float
    type-mismatch
    |}]
;;

let%expect_test "records are row polymorphic" =
  run "station(note) := note.station\nstation({station = \"MRS\", n = 3})";
  [%expect
    {|
    station : ({station: a, ...b}) -> a
    "MRS" : String
    |}]
;;

let%expect_test "reductions and table parameters are typed at definition" =
  run "center(x) := x - mean(x)";
  run "active_mean(data) := data |> filter(active) |> summarize(m := mean(weight))";
  run "broken(x) := x + unknown_name";
  [%expect
    {|
    center : (Column<Number>) -> Column<Float>; reduces x per group (mean); needs missing = when x can be missing
    active_mean : (data: Table) -> Table
    unknown-name
    |}]
;;

let%expect_test "optional values lift" =
  run "inc(x) := x + 1\n(inc(Some(2)), inc(None))";
  run "coalesce(None, 4)";
  run "\"n = {1 + 1}\"";
  [%expect
    {|
    inc : (Number) -> Number
    (3, None) : (Int?, Int?)
    4 : Int
    "n = 2" : String
    |}]
;;

let%expect_test "matches are exhaustive" =
  run
    "type Maybe<a> = | Empty | Just(value: a)\n\
     get(m) := match m { Empty => 0, Just(n) => n }\n\
     get(Just(5))";
  run "f(p) := match p { (TRUE, FALSE) => 1, (FALSE, _) => 2 }";
  run "f(n) := match n { 0 => TRUE }";
  run "f(x) := match x { (a, Some(b)) => b, (_, None) => 0 }";
  run
    "grade(bmi) := match bmi { ..<18.5 => 1, 18.5..<25.0 => 2, 25.0.. => 3 }\ngrade(22.0)";
  [%expect
    {|
    get : (Maybe<Number>) -> Number
    5 : Int
    nonexhaustive-match
    nonexhaustive-match
    f : ((a, Number?)) -> Number
    grade : (Float) -> Number
    2 : Int
    |}]
;;

let%expect_test "reserved and R forms" =
  run "f(y, x) := y ~ x + 1";
  run "1:3";
  [%expect
    {|
    unsupported-feature
    r-range
    |}]
;;

let%expect_test "comparisons chain in one direction" =
  run "x := 5\n0 < x * 2 <= 10";
  run "1 < 2 > 0";
  run "1 == 1 == 1";
  [%expect
    {|
    x : Int = 5
    TRUE : Bool
    syntax-error
    syntax-error
    |}]
;;

let grouped = "s := read_csv(\"../conformance/data/grouped.csv\")\n"

let%expect_test "a helper of a helper of a helper checks once, pooled and per group" =
  let helpers =
    grouped
    ^ "center(x) := x - mean(x)\n\
       scaled(x) := center(x) / 2.0\n\
       spread(x) := sum(scaled(x) * scaled(x))\n"
  in
  run
    (helpers
     ^ "pooled := s |> summarize(v := spread(value), missing = skip)\n\
        per_group := s |> summarize(v := spread(value), by = group, missing = skip) |> \
        arrange(group)");
  explain
    (helpers
     ^ "o := read_csv(\"../conformance/data/optional.csv\")\n\
        strict := o |> summarize(v := spread(x))");
  [%expect
    {|
    s:
      group,value
      "A",1.0
      "A",3.0
      "B",5.0
    center : (Column<Number>) -> Column<Float>; reduces x per group (mean); needs missing = when x can be missing
    scaled : (Column<Number>) -> Column<Float>; reduces x per group (mean); needs missing = when x can be missing
    spread : (Column<Number>) -> Float?; reduces x per group (mean, sum); needs missing = when x can be missing
    pooled:
      v
      2.0
    per_group:
      group,v
      "A",0.5
      "B",0.0
    6:31  missing-policy-required
      spread reduces a column that can be missing, through mean. Say what to do with missing values: missing = skip ignores them, missing = keep makes the result missing, missing = error stops the run
      2:18  mean reduces the column here
    |}]
;;

let%expect_test "a reduction of a present column is present where its rows exist" =
  let check label program =
    print_string (label ^ ": ");
    explain (grouped ^ program)
  in
  check
    "centered column"
    "t := s |> mutate(c := value - mean(value)) |> summarize(m := mean(c))";
  check "nested inline" "t := s |> summarize(v := mean(value - mean(value)))";
  check
    "nested through helpers"
    "center(x) := x - mean(x)\nt := s |> summarize(v := mean(center(value)))";
  check
    "per group"
    "t := s |> summarize(m := mean(value), by = group) |> summarize(total := sum(m))";
  check "row condition" "t := s |> mutate(high := if (value > mean(value)) 1 else 0)";
  check "rows condition" "t := s |> mutate(high := if (mean(value) > 2.0) 1 else 0)";
  check "pooled condition" "t := s |> summarize(high := if (mean(value) > 2.0) 1 else 0)";
  let high = "high(x) := if (mean(x) > 2.0) 1 else 0\n" in
  check
    "grouped helper condition"
    (high ^ "t := s |> summarize(h := high(value), by = group)");
  check "pooled helper condition" (high ^ "t := s |> summarize(h := high(value))");
  check
    "pooled summary"
    "t := s |> summarize(m := mean(value)) |> mutate(z := m + 1.0) |> summarize(total := \
     sum(z))";
  check "vector" "xs := [1.0, 2.0]\nm := mean(xs - mean(xs))";
  check
    "two present values"
    "t := s |> summarize(d := sd(value), by = group) |> summarize(total := sum(d))";
  [%expect
    {|
    centered column: accepted
    nested inline: accepted
    nested through helpers: accepted
    per group: accepted
    row condition: accepted
    rows condition: accepted
    pooled condition: 2:33  empty-rows
      This condition has no value when there are no rows, and a summarize without by = may see none. Group with by =, or wrap it in coalesce(condition, FALSE) or coalesce(condition, TRUE)
      2:33  mean reduces here
    grouped helper condition: accepted
    pooled helper condition: 3:26  empty-rows
      This needs a value from a reduction, which has none when there are no rows, and a summarize without by = may see none. Group with by =, or give the reduction a fallback with coalesce
      2:16  mean reduces here
    pooled summary: 2:85  missing-policy-required
      sum reads a column that can be missing. Say what to do with missing values: missing = skip ignores them, missing = keep makes the result missing, missing = error stops the run
    vector: accepted
    two present values: 2:71  missing-policy-required
      sum reads a column that can be missing. Say what to do with missing values: missing = skip ignores them, missing = keep makes the result missing, missing = error stops the run
    |}]
;;

let%expect_test
    "signatures show what a helper reduces per group and whether it needs a row order"
  =
  run
    "opening(v) := first(v, missing = keep)\n\
     range(v) := max(v, missing = skip) - min(v, missing = skip)\n\
     gap(x, y) := mean(x) - mean(y)\n\
     shift(x) := mean(x, missing = skip) + sum(x)";
  explain
    (grouped
     ^ "opening(v) := first(v, missing = keep)\n\
        t := s |> summarize(o := opening(value), by = group)");
  explain
    (grouped
     ^ "opening(v) := first(v, missing = keep)\n\
        t := s |> arrange(value) |> summarize(o := opening(value), by = group)");
  [%expect
    {|
    opening : (Column<a>) -> a?; reduces v per group (first); needs row order (first)
    range : (Column<Number>) -> Number?; reduces v per group (max, min)
    gap : (Column<Number>, Column<Number>) -> Float?; reduces x and y per group (mean); needs missing = when x or y can be missing
    shift : (Column<Number>) -> Float?; reduces x per group (mean, sum); needs missing = when x can be missing (sum)
    2:15  unordered-slice
      first needs an order, and this table's rows have none. arrange the table first
    accepted
    |}]
;;

let%expect_test "a higher-order helper passes its function's requirements through" =
  run
    (grouped
     ^ "center(x) := x - mean(x)\n\
        apply(f, x) := f(x)\n\
        z := s |> mutate(z := apply(center, value), by = group) |> select(z)");
  run "center(x) := x - mean(x)\napply(f, x) := f(x)\napply(center, 2.5)";
  explain "center(x) := x - mean(x)\ncenter(2.5)";
  [%expect
    {|
    s:
      group,value
      "A",1.0
      "A",3.0
      "B",5.0
    center : (Column<Number>) -> Column<Float>; reduces x per group (mean); needs missing = when x can be missing
    apply : ((a) -> b, a) -> b
    z:
      z
      -1.0
      1.0
      0.0
    column-required
    2:8  column-required
      center reduces x, so it needs a column or a vector, not a single value. center : (Column<Number>) -> Column<Float>
    |}]
;;

let%expect_test "a parameter used as a vector and reduced is a vector parameter" =
  run "first_share(x) := x[1] / sum(x)\nfirst_share([2.0, 6.0])";
  run "x := [2.0, 6.0]\nx[1] / sum(x)";
  run "first_share(x: Value<[Float]>) := x[1] / sum(x)\nfirst_share([2.0, 6.0])";
  run "total(x: Column<Float>) := sum(x)\ntotal([1.0, 2.0])";
  [%expect
    {|
    first_share : ([Number]) -> Float?; needs missing = when x can be missing (sum)
    0.25 : Float?
    x : [Float] = [2.0, 6.0]
    0.25 : Float?
    first_share : ([Float]) -> Float?; needs missing = when x can be missing (sum)
    0.25 : Float?
    total : (Column<Float>) -> Float?; reduces x per group (sum); needs missing = when x can be missing
    3.0 : Float?
    |}]
;;

let%expect_test "checking order never changes a scheme" =
  run "f(xs) := sum(xs) + length(xs)\nf([1, 2, 3])";
  run "f(xs) := length(xs) + sum(xs)\nf([1, 2, 3])";
  run "xs := [1, 2, 3]\n(sum(xs) + length(xs), length(xs) + sum(xs))";
  [%expect
    {|
    f : ([Number]) -> Number?; needs missing = when xs can be missing (sum)
    9 : Int?
    f : ([Number]) -> Number?; needs missing = when xs can be missing (sum)
    9 : Int?
    xs : [Int] = [1, 2, 3]
    (9, 9) : (Int?, Int?)
    |}]
;;

let%test "a required reduction rules out a possibly empty vector before defaulting" =
  let open Types in
  let by = fresh_shape ~allowed:collection 1 in
  let result = fresh_presence 1 in
  let column = fresh_presence 1 in
  select_presence result ~by ~column ~other:(known_presence true);
  set_presence result false;
  shape_now by = Some Column && presence_now column = Some false
;;

let%test "excluding a column keeps both other shapes" =
  let open Types in
  let by = fresh_shape 1 in
  let other = fresh_presence 1 in
  select_presence (known_presence true) ~by ~column:(known_presence false) ~other;
  allows by Scalar
  && allows by Vector
  && (not (allows by Column))
  && presence_now other = Some true
;;

let%expect_test "whole-vector membership works in either constraint order" =
  run "f(x) := (1 in x, x in [[1]])\nf([1, 2])";
  run "f(x) := (x in [[1]], 1 in x)\nf([1, 2])";
  [%expect
    {|
    f : ([Number]) -> (Bool, Bool)
    (TRUE, FALSE) : (Bool, Bool)
    f : ([Number]) -> (Bool, Bool)
    (FALSE, TRUE) : (Bool, Bool)
    |}]
;;

let%expect_test "a parameter used as a single value and reduced is rejected at both uses" =
  explain "f(n) := sum(1..n) + sum(n)";
  explain "f(n) := sum(n) + sum(1..n)";
  [%expect
    {|
    1:16  shape-conflict
      This value is used as a single value here and as a column or vector to reduce elsewhere. Split it into two parameters, or annotate it with Value<T> or Column<T> if one shape serves every use
      1:21  and as a column or vector to reduce here
    1:9  shape-conflict
      This value is used as a column or vector to reduce here and as a single value elsewhere. Split it into two parameters, or annotate it with Value<T> or Column<T> if one shape serves every use
      1:25  and as a single value here
    |}]
;;

let optional = "o := read_csv(\"../conformance/data/optional.csv\")\n"

let%expect_test "one scheme lifts a helper over scalars, optionals, vectors and columns" =
  let square = "square(x) := x * x\n" in
  run (square ^ "(square(3), square(Some(2)), square([1, 2, 3]))");
  run "(3 * 3, Some(2) * Some(2), [1, 2, 3] * [1, 2, 3])";
  run (square ^ optional ^ "y := o |> mutate(y := square(x)) |> select(y)");
  run (optional ^ "y := o |> mutate(y := x * x) |> select(y)");
  [%expect
    {|
    square : (Number) -> Number
    (9, 4, [1, 4, 9]) : (Int, Int?, [Int])
    (9, 4, [1, 4, 9]) : (Int, Int?, [Int])
    square : (Number) -> Number
    o:
      x
      None
      -1
      2
    y:
      y
      None
      1
      4
    o:
      x
      None
      -1
      2
    y:
      y
      None
      1
      4
    |}]
;;

let%expect_test "higher-order helpers keep group scope" =
  let helpers =
    grouped
    ^ "center(x) := x - mean(x)\n       square(x) := x * x\n       apply(f, x) := f(x)\n"
  in
  run
    (helpers
     ^ "z := s |> mutate(c := apply(center, value), q := apply(square, value), by \
        =         group) |> select(c, q)");
  run
    (grouped
     ^ "z := s |> mutate(c := value - mean(value), q := value * value, by = group) \
        |>         select(c, q)");
  [%expect
    {|
    s:
      group,value
      "A",1.0
      "A",3.0
      "B",5.0
    center : (Column<Number>) -> Column<Float>; reduces x per group (mean); needs missing = when x can be missing
    square : (Number) -> Number
    apply : ((a) -> b, a) -> b
    z:
      c,q
      -1.0,1.0
      1.0,9.0
      0.0,25.0
    s:
      group,value
      "A",1.0
      "A",3.0
      "B",5.0
    z:
      c,q
      -1.0,1.0
      1.0,9.0
      0.0,25.0
    |}]
;;

let%expect_test "numbers promote through captured bindings and Number annotations" =
  run "m := 3\nf(x) := x * m\n(f(2), f(2.5))";
  run "f(x: Number) := x * 3\n(f(2), f(2.5))";
  [%expect
    {|
    m : Int = 3
    f : (Number) -> Number
    (6, 7.5) : (Int, Float)
    f : (Number) -> Number
    (6, 7.5) : (Int, Float)
    |}]
;;

let%expect_test "functions and operators lift over vectors without recycling" =
  run "square(x) := x * x\n(square([1, 2, 3]), [1, 2] + [3, 4], -[1.5])";
  run "[1, 2, 3] + [1, 2]";
  run "v := [1, 2, 3]\nw := [1, 2]\nv + w";
  [%expect
    {|
    square : (Number) -> Number
    ([1, 4, 9], [4, 6], [-1.5]) : ([Int], [Int], [Float])
    type-mismatch
    type-mismatch
    |}]
;;

let%expect_test "a chain of nested helpers costs linear elaboration" =
  let chain n =
    "h0(x) := x - mean(x)\n"
    ^ String.concat
        ""
        (List.init n (fun i -> Printf.sprintf "h%d(x) := h%d(x) * 2.0\n" (i + 1) i))
  in
  List.iter
    (fun n -> Printf.printf "%d helpers: %d elaborations\n" n (elaborations (chain n)))
    [ 10; 20; 40; 80 ];
  [%expect
    {|
    10 helpers: 44 elaborations
    20 helpers: 84 elaborations
    40 helpers: 164 elaborations
    80 helpers: 324 elaborations
    |}]
;;

let%expect_test "schemes stay the same size along a chain of helpers" =
  let indices name source =
    let env =
      Elaborate.environment ~inputs:Native.inputs ~directory:"." ~strict:true ()
    in
    let env, _ = Elaborate.program env (Frontend.read source) in
    match Scope.lookup env name with
    | Some (Helper h) -> List.length h.scheme.indices
    | _ -> failwith (name ^ " is not a helper")
  in
  let chain (parameters, first, rest) n =
    let define i body = Printf.sprintf "h%d(%s) := %s\n" i parameters body in
    define 0 first
    ^ String.concat
        ""
        (List.init n (fun i ->
           define (i + 1) (Printf.sprintf "h%d(%s) %s" i parameters rest)))
  in
  List.iter
    (fun ((parameters, first, rest) as shape) ->
       Printf.printf "h(%s) := %s, then h(%s) %s:" parameters first parameters rest;
       List.iter
         (fun n -> Printf.printf " %d" (indices (Printf.sprintf "h%d" n) (chain shape n)))
         [ 5; 10; 20; 40 ];
       print_newline ())
    [ "x", "x + 1.0", "+ 1.0"; "x, y", "x + y", "+ 1.0"; "x", "x - mean(x)", "* 2.0" ];
  [%expect
    {|
    h(x) := x + 1.0, then h(x) + 1.0: 6 6 6 6
    h(x, y) := x + y, then h(x, y) + 1.0: 13 13 13 13
    h(x) := x - mean(x), then h(x) * 2.0: 8 8 8 8
    |}]
;;

let%expect_test "calls that list levels show the declaration to write" =
  List.iter
    explain
    [ "island := \"x\"\n\
       as_enum(island, levels = [\"Biscoe\", \"new york\"], ordered = TRUE)"
    ; "as_enum(2, levels = [2, -1])"
    ; "type Size = | Low = \"l\" | High\nLow == \"l\""
    ; "type Size = | Low | High\nLow in [\"Hihg\"]"
    ; "type A = | Yes | No\ntype B = | Yes\nmatch A.Yes { \"Yes\" => 1, _ => 2 }"
    ; "as_enum(\"x\")"
    ];
  [%expect
    {|
    2:1  wrong-arguments
      `as_enum` cannot take a list of levels, because they belong to a declared type. Declare it with `type Island = | Biscoe | NewYork = "new york" deriving (comparable)`, then call `as_enum(..., Island)`
    1:1  wrong-arguments
      `as_enum` cannot take a list of levels, because they belong to a declared type. Declare it with `type Level = | Level2 = 2 | LevelMinus1 = -1`, then call `as_enum(..., Level)`
    2:8  type-mismatch
      Text is not a value of Size. Write Low in place of "l"
    2:9  type-mismatch
      "Hihg" is not a value of Size. Its values are Low, High
    3:1  type-mismatch
      Text is not a value of A. Write A.Yes in place of "Yes"
    1:1  wrong-arguments
      `as_enum` needs the enum to convert to. Declare one, as in `type Size = | Small | Large`, then call `as_enum(x, Size)`
    |}]
;;

let%expect_test "verb options are read against each verb's declaration" =
  let sales = "s := read_csv(\"../conformance/data/sales.csv\")\n" in
  let groups = "g := read_csv(\"../conformance/data/groups.csv\")\n" in
  let orders =
    "o := read_csv(\"../conformance/data/orders.csv\")\n\
     c := read_csv(\"../conformance/data/customers.csv\")\n"
  in
  List.iter
    (fun program ->
       let lines = String.split_on_char '\n' program in
       print_string (List.nth lines (List.length lines - 1) ^ "\n  ");
       explain program)
    [ sales ^ "t := s |> filter(revenue > 0.0, cutoff = 1)"
    ; sales ^ "t := s |> filter(cost > 0.0, missing = skip, missing = keep)"
    ; sales ^ "t := s |> arrange(n = revenue)"
    ; sales ^ "t := s |> slice_head(n = -1)"
    ; groups ^ "t := g |> count(g)"
    ; groups ^ "t := g |> count(g, group_missing = keep)"
    ; orders
      ^ "t := o |> left_join(c, by = customer_id, missing = skip, unmatched = maybe)"
    ; orders
      ^ "t := o |> semi_join(c, by = customer_id, missing = skip, unmatched = error)"
    ; orders ^ "t := o |> left_join(c, by = customer_id, missing = skip, how = left)"
    ];
  [%expect
    {|
    t := s |> filter(revenue > 0.0, cutoff = 1)
      2:6  unknown-option
      filter takes no option named cutoff
    t := s |> filter(cost > 0.0, missing = skip, missing = keep)
      2:6  wrong-arguments
      missing is given twice
    t := s |> arrange(n = revenue)
      2:6  unknown-option
      arrange takes no option named n
    t := s |> slice_head(n = -1)
      2:26  wrong-arguments
      slice_head takes n = count
    t := g |> count(g)
      2:6  missing-policy-required
      The grouping key g can be missing. Say what to do with those rows: group_missing = skip leaves them out, keep makes missing a group, error stops the run
    t := g |> count(g, group_missing = keep)
      accepted
    t := o |> left_join(c, by = customer_id, missing = skip, unmatched = maybe)
      3:70  wrong-arguments
      unmatched is allow or error
    t := o |> semi_join(c, by = customer_id, missing = skip, unmatched = error)
      3:6  wrong-arguments
      unmatched = error is not available on semi_join
    t := o |> left_join(c, by = customer_id, missing = skip, how = left)
      3:6  unknown-option
      left_join takes no option named how
    |}]
;;

let%expect_test "an absolute path is text" =
  explain {|absolute(p"data/../sales.csv") == "sales.csv"|};
  [%expect {| accepted |}]
;;

let%expect_test "statistics of equal values are exact" =
  let values name count =
    List.init count (fun i -> Printf.sprintf "{g = %S, i = %d, x = %s}" name i name)
  in
  run
    (Printf.sprintf
       {|t := Table([%s])
grouped := t |> summarize(m := mean(x) == max(x), v := var(x) == 0.0, s := sd(x) == 0.0, by = g)
window := t |> mutate(m := mean(x) == x, c := center(x) == 0.0, s := sd(x) == 0.0, a := some(scale(x)), z := some(standardize(x)), by = g) |> distinct(g, m, c, s, a, z, missing = keep)
running := t |> mutate(m := cummean(x, order_by = i) == x, by = g) |> distinct(g, m, missing = keep)
whole := t |> filter(g == "0.1") |> summarize(m := mean(x) == 0.1, v := var(x) == 0.0, s := sd(x) == 0.0)
vector := mean([0.1, 0.1, 0.1]) == 0.1
spread := sd([0.7, 0.7, 0.7, 0.7, 0.7, 0.7]) == 0.0
skipped := sd([0.1, None, 0.1, 0.1], missing = skip) == 0.0
none := standardize([0.1, 0.1, 0.1])
small := sd([0.1, 0.10000000000000002]) == 0.0
large := sd([1000000000000001.0, 1000000000000002.0, 1000000000000004.0]) == sd([1.0, 2.0, 4.0])|}
       (String.concat ", " (values "0.1" 3 @ values "0.7" 6)));
  [%expect
    {|
    t:
      g,i,x
      "0.1",0,0.1
      "0.1",1,0.1
      "0.1",2,0.1
      "0.7",0,0.7
      "0.7",1,0.7
      "0.7",2,0.7
      "0.7",3,0.7
      "0.7",4,0.7
      "0.7",5,0.7
    grouped:
      g,m,v,s
      "0.1",TRUE,TRUE,TRUE
      "0.7",TRUE,TRUE,TRUE
    window:
      g,m,c,s,a,z
      "0.1",TRUE,TRUE,TRUE,FALSE,FALSE
      "0.7",TRUE,TRUE,TRUE,FALSE,FALSE
    running:
      g,m
      "0.1",TRUE
      "0.7",TRUE
    whole:
      m,v,s
      TRUE,TRUE,TRUE
    vector : Bool? = TRUE
    spread : Bool? = TRUE
    skipped : Bool? = TRUE
    none : [Float?] = [None, None, None]
    small : Bool? = FALSE
    large : Bool? = TRUE
    |}]
;;
