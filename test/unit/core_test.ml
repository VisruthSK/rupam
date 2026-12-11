open Rupam
open Rupam_native

let run source =
  match
    let env, items =
      Elaborate.program
        (Scope.empty ~inputs:Native.inputs ~directory:"." ~strict:true ())
        (Frontend.parse (Lexing.from_string source))
    in
    let values, shown = Reference.run [] items in
    List.iter
      (fun (name, binding, description) ->
         match (binding : Scope.binding) with
         | Value { id; _ } ->
           Printf.printf
             "%s : %s = %s\n"
             name
             description
             (Reference.display (List.assoc id.stamp values))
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
      (fun ((e : TransformIR.expr), v) ->
         Printf.printf "%s : %s\n" (Reference.display v) (Types.display e.typ))
      shown
  with
  | () -> ()
  | exception exn -> print_endline (Diagnostic.name (Diagnostic.of_exn exn).code)
;;

let explain source =
  match
    Elaborate.program
      (Scope.empty ~inputs:Native.inputs ~directory:"." ~strict:true ())
      (Frontend.parse (Lexing.from_string source))
  with
  | _ -> print_endline "accepted"
  | exception exn -> print_endline (Diagnostic.render (Diagnostic.of_exn exn))
;;

let elaborations source =
  let env = Scope.empty ~inputs:Native.inputs ~directory:"." ~strict:true () in
  ignore (Elaborate.program env (Frontend.parse (Lexing.from_string source)));
  !(env.elaborated)
;;

let%expect_test "functions generalise and literals adapt" =
  run "let square(x) = x * x\nsquare(3)\nsquare(1.5)";
  run "let inc(x) = x + 1\n(inc(2), inc(2.5))";
  run "let half(x) = x / 2\nhalf(9)";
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
  run "let a = 2\nlet f(x) = x * a\nlet a = 3\n4 |> f";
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
  run "9_007_199_254_740_991 * 1.0";
  run "1e308 * 1e308";
  [%expect
    {|
    3 : Int
    arithmetic-overflow
    arithmetic-overflow
    arithmetic-overflow
    int-range
    9007199254740991.0 : Float
    arithmetic-overflow
    |}]
;;

let%expect_test "annotations" =
  run "let shift(d: Float): Float = d + 1.0\nshift(3.0)";
  run "let bad(x: Int): String = x";
  [%expect
    {|
    shift : (Float) -> Float
    4.0 : Float
    type-mismatch
    |}]
;;

let%expect_test "records are row polymorphic" =
  run "let station(note) = note.station\nstation({station = \"MRS\", n = 3})";
  [%expect
    {|
    station : ({station: a, ..b}) -> a
    "MRS" : String
    |}]
;;

let%expect_test "reductions and table parameters are typed at definition" =
  run "let center(x) = x - mean(x)";
  run "let active_mean(data) = data |> filter(active) |> summarize(m = mean(weight))";
  run "let broken(x) = x + unknown_name";
  [%expect
    {|
    center : (Column<Float>) -> Column<Float>; reduces x per group (mean); needs missing = when x can be missing
    active_mean : (data: Table) -> Table
    unknown-name
    |}]
;;

let%expect_test "optional values lift" =
  run "let inc(x) = x + 1\n(inc(Some(2)), inc(None))";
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
     let get(m) = match m { Empty => 0, Just(n) => n }\n\
     get(Just(5))";
  run "let f(p) = match p { (TRUE, FALSE) => 1, (FALSE, _) => 2 }";
  run "let f(n) = match n { 0 => TRUE }";
  run "let f(x) = match x { (a, Some(b)) => b, (_, None) => 0 }";
  run
    "let grade(bmi) = match bmi { ..<18.5 => 1, 18.5=..<25.0 => 2, 25.0=.. => 3 }\n\
     grade(22.0)";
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
  run "let f(y, x) = y ~ x + 1";
  run "1:3";
  [%expect
    {|
    unsupported-feature
    r-range
    |}]
;;

let%expect_test "comparisons chain in one direction" =
  run "let x = 5\n0 < x * 2 <= 10";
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

let grouped = "let s = read_csv(\"../conformance/data/grouped.csv\")\n"

let%expect_test "a helper of a helper of a helper checks once, pooled and per group" =
  let helpers =
    grouped
    ^ "let center(x) = x - mean(x)\n\
       let scaled(x) = center(x) / 2.0\n\
       let spread(x) = sum(scaled(x) * scaled(x))\n"
  in
  run
    (helpers
     ^ "let pooled = s |> summarize(v = spread(value), missing = skip)\n\
        let per_group = s |> summarize(v = spread(value), by = group, missing = skip) |> \
        arrange(group)");
  explain
    (helpers
     ^ "let o = read_csv(\"../conformance/data/optional.csv\")\n\
        let strict = o |> summarize(v = spread(x))");
  [%expect
    {|
    s:
      group,value
      "A",1.0
      "A",3.0
      "B",5.0
    center : (Column<Float>) -> Column<Float>; reduces x per group (mean); needs missing = when x can be missing
    scaled : (Column<Float>) -> Column<Float>; reduces x per group (mean); needs missing = when x can be missing
    spread : (Column<Float>) -> Float?; reduces x per group (mean, sum); needs missing = when x can be missing
    pooled:
      v
      2.0
    per_group:
      group,v
      "A",0.5
      "B",0.0
    6:33  missing-policy-required
      spread reduces a column that can be missing, through mean. Say what to do with missing values: missing = skip ignores them, missing = keep makes the result missing, missing = error stops the run
      2:21  mean reduces the column here
    |}]
;;

let%expect_test "a reduction of a present column is present where its rows exist" =
  let check label program =
    print_string (label ^ ": ");
    explain (grouped ^ program)
  in
  check
    "centered column"
    "let t = s |> mutate(c = value - mean(value)) |> summarize(m = mean(c))";
  check "nested inline" "let t = s |> summarize(v = mean(value - mean(value)))";
  check
    "nested through helpers"
    "let center(x) = x - mean(x)\nlet t = s |> summarize(v = mean(center(value)))";
  check
    "per group"
    "let t = s |> summarize(m = mean(value), by = group) |> summarize(total = sum(m))";
  check "row condition" "let t = s |> mutate(high = if (value > mean(value)) 1 else 0)";
  check "rows condition" "let t = s |> mutate(high = if (mean(value) > 2.0) 1 else 0)";
  check
    "pooled condition"
    "let t = s |> summarize(high = if (mean(value) > 2.0) 1 else 0)";
  let high = "let high(x) = if (mean(x) > 2.0) 1 else 0\n" in
  check
    "grouped helper condition"
    (high ^ "let t = s |> summarize(h = high(value), by = group)");
  check "pooled helper condition" (high ^ "let t = s |> summarize(h = high(value))");
  check
    "pooled summary"
    "let t = s |> summarize(m = mean(value)) |> mutate(z = m + 1.0) |> summarize(total = \
     sum(z))";
  check "vector" "let xs = [1.0, 2.0]\nlet m = mean(xs - mean(xs))";
  check
    "two present values"
    "let t = s |> summarize(d = sd(value), by = group) |> summarize(total = sum(d))";
  [%expect
    {|
    centered column: accepted
    nested inline: accepted
    nested through helpers: accepted
    per group: accepted
    row condition: accepted
    rows condition: accepted
    pooled condition: 2:35  empty-rows
      This condition has no value when there are no rows, and a summarize without by = may see none. Group with by =, or wrap it in coalesce(condition, FALSE) or coalesce(condition, TRUE)
      2:35  mean reduces here
    grouped helper condition: accepted
    pooled helper condition: 3:28  empty-rows
      This needs a value from a reduction, which has none when there are no rows, and a summarize without by = may see none. Group with by =, or give the reduction a fallback with coalesce
      2:19  mean reduces here
    pooled summary: 2:85  missing-policy-required
      sum reads a column that can be missing. Say what to do with missing values: missing = skip ignores them, missing = keep makes the result missing, missing = error stops the run
    vector: 3:9  missing-policy-required
      mean reads a vector that can hold None. Say what to do with them: missing = skip, keep or error
    two present values: 2:72  missing-policy-required
      sum reads a column that can be missing. Say what to do with missing values: missing = skip ignores them, missing = keep makes the result missing, missing = error stops the run
    |}]
;;

let%expect_test
    "signatures show what a helper reduces per group and whether it needs a row order"
  =
  run
    "let opening(v) = first(v, missing = keep)\n\
     let range(v) = max(v, missing = skip) - min(v, missing = skip)\n\
     let gap(x, y) = mean(x) - mean(y)\n\
     let shift(x) = mean(x, missing = skip) + sum(x)";
  explain
    (grouped
     ^ "let opening(v) = first(v, missing = keep)\n\
        let t = s |> summarize(o = opening(value), by = group)");
  explain
    (grouped
     ^ "let opening(v) = first(v, missing = keep)\n\
        let t = s |> arrange(value) |> summarize(o = opening(value), by = group)");
  [%expect
    {|
    opening : (Column<a>) -> a?; reduces v per group (first); needs row order (first)
    range : (Column<Number>) -> Number?; reduces v per group (max, min)
    gap : (Column<Number>, Column<Number2>) -> Float?; reduces x and y per group (mean); needs missing = when x or y can be missing
    shift : (Column<Float>) -> Float?; reduces x per group (mean, sum); needs missing = when x can be missing (sum)
    3:28  unordered-slice
      first and last need a row order. arrange the table, or establish one with assert_key
    accepted
    |}]
;;

let%expect_test "a higher-order helper passes its function's requirements through" =
  run
    (grouped
     ^ "let center(x) = x - mean(x)\n\
        let apply(f, x) = f(x)\n\
        let z = s |> mutate(z = apply(center, value), by = group) |> select(z)");
  run "let center(x) = x - mean(x)\nlet apply(f, x) = f(x)\napply(center, 2.5)";
  explain "let center(x) = x - mean(x)\ncenter(2.5)";
  [%expect
    {|
    s:
      group,value
      "A",1.0
      "A",3.0
      "B",5.0
    center : (Column<Float>) -> Column<Float>; reduces x per group (mean); needs missing = when x can be missing
    apply : ((a) -> b, a) -> b
    z:
      z
      -1.0
      1.0
      0.0
    column-required
    2:8  column-required
      center reduces x, so it needs a column or a vector, not a single value. center : (Column<Float>) -> Column<Float>
    |}]
;;

let%expect_test "a parameter used as a vector and reduced is a vector parameter" =
  run "let first_share(x) = x[1] / sum(x)\nfirst_share([2.0, 6.0])";
  run "let x = [2.0, 6.0]\nx[1] / sum(x)";
  run "let first_share(x: Value<[Float]>) = x[1] / sum(x)\nfirst_share([2.0, 6.0])";
  run "let total(x: Column<Float>) = sum(x)\ntotal([1.0, 2.0])";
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
  run "let f(xs) = sum(xs) + length(xs)\nf([1, 2, 3])";
  run "let f(xs) = length(xs) + sum(xs)\nf([1, 2, 3])";
  run "let xs = [1, 2, 3]\n(sum(xs) + length(xs), length(xs) + sum(xs))";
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

let%expect_test "a parameter used as a single value and reduced is rejected at both uses" =
  explain "let f(n) = sum(1=..=n) + sum(n)";
  explain "let f(n) = sum(n) + sum(1=..=n)";
  [%expect
    {|
    1:21  shape-conflict
      This value is used as a single value here and as a column or vector to reduce elsewhere. Split it into two parameters, or annotate it with Value<T> or Column<T> if one shape serves every use
      1:26  and as a column or vector to reduce here
    1:12  shape-conflict
      This value is used as a column or vector to reduce here and as a single value elsewhere. Split it into two parameters, or annotate it with Value<T> or Column<T> if one shape serves every use
      1:30  and as a single value here
    |}]
;;

let optional = "let o = read_csv(\"../conformance/data/optional.csv\")\n"

let%expect_test "one scheme lifts a helper over scalars, optionals, vectors and columns" =
  let square = "let square(x) = x * x\n" in
  run (square ^ "(square(3), square(Some(2)), square([1, 2, 3]))");
  run "(3 * 3, Some(2) * Some(2), [1, 2, 3] * [1, 2, 3])";
  run (square ^ optional ^ "let y = o |> mutate(y = square(x)) |> select(y)");
  run (optional ^ "let y = o |> mutate(y = x * x) |> select(y)");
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
    ^ "let center(x) = x - mean(x)\n\
      \       let square(x) = x * x\n\
      \       let apply(f, x) = f(x)\n"
  in
  run
    (helpers
     ^ "let z = s |> mutate(c = apply(center, value), q = apply(square, value), by \
        =         group) |> select(c, q)");
  run
    (grouped
     ^ "let z = s |> mutate(c = value - mean(value), q = value * value, by = group) \
        |>         select(c, q)");
  [%expect
    {|
    s:
      group,value
      "A",1.0
      "A",3.0
      "B",5.0
    center : (Column<Float>) -> Column<Float>; reduces x per group (mean); needs missing = when x can be missing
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
  run "let m = 3\nlet f(x) = x * m\n(f(2), f(2.5))";
  run "let f(x: Number) = x * 3\n(f(2), f(2.5))";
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
  run "let square(x) = x * x\n(square([1, 2, 3]), [1, 2] + [3, 4], -[1.5])";
  run "[1, 2, 3] + [1, 2]";
  run "let v = [1, 2, 3]\nlet w = [1, 2]\nv + w";
  [%expect
    {|
    square : (Number) -> Number
    ([1, 4, 9], [4, 6], [-1.5]) : ([Int], [Int], [Float])
    type-mismatch
    length-mismatch
    |}]
;;

let%expect_test "a chain of nested helpers costs linear elaboration" =
  let chain n =
    "let h0(x) = x - mean(x)\n"
    ^ String.concat
        ""
        (List.init n (fun i -> Printf.sprintf "let h%d(x) = h%d(x) * 2.0\n" (i + 1) i))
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

let%expect_test "verb options are read against each verb's declaration" =
  let sales = "let s = read_csv(\"../conformance/data/sales.csv\")\n" in
  let groups = "let g = read_csv(\"../conformance/data/groups.csv\")\n" in
  let orders =
    "let o = read_csv(\"../conformance/data/orders.csv\")\n\
     let c = read_csv(\"../conformance/data/customers.csv\")\n"
  in
  List.iter
    (fun program ->
       let lines = String.split_on_char '\n' program in
       print_string (List.nth lines (List.length lines - 1) ^ "\n  ");
       explain program)
    [ sales ^ "let t = s |> filter(revenue > 0.0, cutoff = 1)"
    ; sales ^ "let t = s |> filter(cost > 0.0, missing = skip, missing = keep)"
    ; sales ^ "let t = s |> arrange(n = revenue)"
    ; sales ^ "let t = s |> slice_head(n = -1)"
    ; groups ^ "let t = g |> count(g)"
    ; groups ^ "let t = g |> count(g, group_missing = keep)"
    ; orders ^ "let t = o |> left_join(c, by = customer_id, unmatched = maybe)"
    ; orders ^ "let t = o |> semi_join(c, by = customer_id, unmatched = error)"
    ; orders ^ "let t = o |> left_join(c, by = customer_id, how = left)"
    ];
  [%expect
    {|
    let t = s |> filter(revenue > 0.0, cutoff = 1)
      2:9  unknown-option
      filter takes no option named cutoff
    let t = s |> filter(cost > 0.0, missing = skip, missing = keep)
      2:9  wrong-arguments
      missing is given twice
    let t = s |> arrange(n = revenue)
      2:9  unknown-option
      arrange takes no option named n
    let t = s |> slice_head(n = -1)
      2:29  wrong-arguments
      slice_head takes n = count
    let t = g |> count(g)
      2:9  missing-policy-required
      The grouping key g can be missing. Say what to do with those rows: group_missing = skip leaves them out, keep makes missing a group, error stops the run
    let t = g |> count(g, group_missing = keep)
      accepted
    let t = o |> left_join(c, by = customer_id, unmatched = maybe)
      3:57  wrong-arguments
      unmatched is allow or error
    let t = o |> semi_join(c, by = customer_id, unmatched = error)
      3:9  wrong-arguments
      unmatched = error is not available on semi_join
    let t = o |> left_join(c, by = customer_id, how = left)
      3:9  unknown-option
      left_join takes no option named how
    |}]
;;
