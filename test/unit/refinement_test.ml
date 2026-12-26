open Rupam
open Rupam_native

let people =
  let path = Filename.temp_file "people" ".csv" in
  Out_channel.with_open_bin path (fun channel ->
    output_string channel "age,income,score\n21,100,1.5\n40,,2.5\n70,300,0.5\n");
  String.map (fun c -> if c = '\\' then '/' else c) path
;;

let show source =
  let program = Printf.sprintf "people := read_csv(\"%s\")\n%s" people source in
  match
    let env, _ =
      Elaborate.program
        (Elaborate.environment ~inputs:Native.inputs ~directory:"." ~strict:true ())
        (Frontend.parse (Lexing.from_string program))
    in
    List.iter
      (fun (name, _, description) ->
         if name <> "people" then Printf.printf "%s : %s\n" name description)
      (Scope.bindings env)
  with
  | () -> ()
  | exception exn -> print_endline (Diagnostic.name (Diagnostic.of_exn exn).code)
;;

let%expect_test "bounds from a filter flow through arithmetic" =
  show
    {|adults := people |> filter(age >= 18 and age <= 65, missing = skip) |> mutate(remaining := 100 - age)|};
  [%expect
    {| adults : Table<{age: Int, income: Int?, score: Float, remaining: Int}> where age in 18..65, remaining in 35..82 |}]
;;

let%expect_test "a helper that calls another keeps its numbers open" =
  show
    {|h0(x) := x + 1.0
h1(x) := h0(x) + x
h2(x) := h1(x) < h0(x)
of_int := h1(2)
of_float := h1(2.5)|};
  [%expect
    {|
    h0 : (Number) -> Float
    h1 : (Number) -> Float
    h2 : (Number) -> Bool
    of_int : Float
    of_float : Float
    |}]
;;

let%expect_test "a helper predicate refines like its body" =
  show
    {|adult(age) := age >= 18
direct := people |> filter(age >= 18)
helped := people |> filter(adult(age))|};
  [%expect
    {|
    adult : (Number) -> Bool
    direct : Table<{age: Int, income: Int?, score: Float}> where age in 18..
    helped : Table<{age: Int, income: Int?, score: Float}> where age in 18..
    |}]
;;

let%expect_test "arithmetic in a helper refines like arithmetic in the filter" =
  show
    {|offset(a) := -3 + a == 18
negated(a) := -a
above(a, b) := a + 1 > b
direct := people |> filter(-3 + age == 18)
helped := people |> filter(offset(age))
turned := people |> filter(negated(age) <= -18)
related := people |> filter(above(age, income), missing = skip)
written := people |> filter(age + 1 > income, missing = skip)
shifted := people |> mutate(z := -3 + age) |> select(z)|};
  [%expect
    {|
    offset : (Number) -> Bool
    negated : (Number) -> Number
    above : (Number, Number) -> Bool
    direct : Table<{age: Int, income: Int?, score: Float}> where age in 21..21
    helped : Table<{age: Int, income: Int?, score: Float}> where age in 21..21
    turned : Table<{age: Int, income: Int?, score: Float}> where age in 18..
    related : Table<{age: Int, income: Int, score: Float}> where age - income in 0..
    written : Table<{age: Int, income: Int, score: Float}> where age - income in 0..
    shifted : Table<{z: Int}>
    |}]
;;

let%expect_test "negation and magnitude in a helper refine like the inlined ones" =
  show
    {|falls(x) := -x <= 0.0
size(x) := abs(x)
direct := people |> filter(-score <= 0.0)
helped := people |> filter(falls(score))
written := people |> mutate(m := abs(income))
measured := people |> mutate(m := size(income))|};
  [%expect
    {|
    falls : (Number) -> Bool
    size : (Number) -> Number
    direct : Table<{age: Int, income: Int?, score: Float}> where score in 0..
    helped : Table<{age: Int, income: Int?, score: Float}> where score in 0..
    written : Table<{age: Int, income: Int?, score: Float, m: Int?}> where m in 0..
    measured : Table<{age: Int, income: Int?, score: Float, m: Int?}> where m in 0..
    |}]
;;

let%expect_test "a negated comparison in a helper refines a count like the inlined one" =
  show
    {|above(x) := not (x <= -5)
counts := people |> summarize(ages := n_distinct(age)) |> summarize(rows := n(), by = ages)
direct := counts |> filter(not (rows <= -5))
helped := counts |> filter(above(rows))|};
  [%expect
    {|
    above : (Number) -> Bool
    counts : Table<{ages: Int, rows: Int}>
    direct : Table<{ages: Int, rows: Int}> where rows in -4..
    helped : Table<{ages: Int, rows: Int}> where rows in -4..
    |}]
;;

let%expect_test "a helper that computes an Int adds no fact about whole numbers" =
  show
    {|less(x) := x - Int(FALSE)
least(x) := if (x < 5) x + 1 else x * 2
zero(x) := if (TRUE and TRUE) abs(0) else x
lower(x) := pmin(x, x)
filled(x) := coalesce(x, 0)
direct := people |> mutate(a := age - Int(FALSE), b := if (age < 5) age + 1 else age * 2, c := if (TRUE and TRUE) abs(0) else income, d := Float(pmin(age, age)), e := Float(coalesce(income, 0)))
helped := people |> mutate(a := less(age), b := least(age), c := zero(income), d := Float(lower(age)), e := Float(filled(income)))|};
  [%expect
    {|
    less : (Number) -> Number
    least : (Number) -> Number
    zero : (Number) -> Number
    lower : (Number) -> Number
    filled : (Number) -> Number
    direct : Table<{age: Int, income: Int?, score: Float, a: Int, b: Int, c: Int?, d: Float, e: Float}> where d whole, e whole
    helped : Table<{age: Int, income: Int?, score: Float, a: Int, b: Int, c: Int?, d: Float, e: Float}> where d whole, e whole
    |}]
;;

let%expect_test "a helper that compares a literal with a sum relates the columns" =
  show
    {|above(x, y) := -1 <= x + y
apart(x, y) := 2 < x - y
direct := people |> filter(-1 <= age + income, missing = skip)
helped := people |> filter(above(age, income), missing = skip)
direct_apart := people |> filter(2 < age - income, missing = skip)
helped_apart := people |> filter(apart(age, income), missing = skip)
direct_real := people |> filter(-1 <= age + score)
helped_real := people |> filter(above(age, score))
near(x, y) := x - 8 <= y
direct_zero := people |> mutate(zero := 0) |> filter(age - 8 <= zero)
helped_zero := people |> mutate(zero := 0) |> filter(near(age, zero))|};
  [%expect
    {|
    above : (Number, Number) -> Bool
    apart : (Number, Number) -> Bool
    direct : Table<{age: Int, income: Int, score: Float}> where age + income in -1..
    helped : Table<{age: Int, income: Int, score: Float}> where age + income in -1..
    direct_apart : Table<{age: Int, income: Int, score: Float}> where age - income in 3..
    helped_apart : Table<{age: Int, income: Int, score: Float}> where age - income in 3..
    direct_real : Table<{age: Int, income: Int?, score: Float}>
    helped_real : Table<{age: Int, income: Int?, score: Float}>
    near : (Number, Number) -> Bool
    direct_zero : Table<{age: Int, income: Int?, score: Float, zero: Int}> where age in ..8, zero in 0..0, age - zero in ..8
    helped_zero : Table<{age: Int, income: Int?, score: Float, zero: Int}> where age in ..8, zero in 0..0, age - zero in ..8
    |}]
;;

let%expect_test "a presence helper refines the column" =
  show
    {|has(x) := some(x)
kept := people |> filter(has(income))|};
  [%expect
    {|
    has : (a) -> Bool
    kept : Table<{age: Int, income: Int, score: Float}>
    |}]
;;

let%expect_test "negation and disjunction" =
  show
    {|negated := people |> filter(not (age < 18))
either := people |> filter(age < 10 or age > 60)
wide := people |> filter(score > 0.0 or score < 0.0)|};
  [%expect
    {|
    negated : Table<{age: Int, income: Int?, score: Float}> where age in 18..
    either : Table<{age: Int, income: Int?, score: Float}>
    wide : Table<{age: Int, income: Int?, score: Float}> where score != 0
    |}]
;;

let%expect_test "an unknown predicate under keep proves nothing" =
  show {|kept := people |> filter(income > 0, missing = keep)|};
  [%expect {| kept : Table<{age: Int, income: Int?, score: Float}> |}]
;;

let%expect_test "an unknown predicate under skip refines the present values" =
  show {|kept := people |> filter(income > 0, missing = skip)|};
  [%expect {| kept : Table<{age: Int, income: Int, score: Float}> where income in 1.. |}]
;;

let%expect_test "replacing a column recomputes its bounds" =
  show
    {|replaced := people |> filter(age > 30) |> mutate(age := age - 100) |> select(age)|};
  [%expect {| replaced : Table<{age: Int}> where age in -69.. |}]
;;

let%expect_test "rename and select carry bounds" =
  show
    {|moved := people |> filter(score > 0.0) |> rename(points := score) |> select(points)|};
  [%expect {| moved : Table<{points: Float}> where points in 0<.. |}]
;;

let%expect_test "summaries keep only the grouping keys' bounds" =
  show
    {|grouped := people |> filter(age > 30) |> summarize(total := sum(score), by = age)|};
  [%expect {| grouped : Table<{age: Int, total: Float}> where age in 31.. |}]
;;

let%expect_test "a refined parameter accepts a value inside its interval" =
  show
    {|p(x: Float in 0..1) := x
inside := p(0.5)
edge := p(1.0)|};
  [%expect
    {|
    p : (Float) -> Float
    inside : Float
    edge : Float
    |}]
;;

let%expect_test "a refined parameter rejects a value outside its interval" =
  show
    {|p(x: Float in 0..1) := x
outside := p(1.5)|};
  [%expect {| refinement-required |}]
;;

let%expect_test "sign refinements" =
  show
    {|q(x: Float > 0) := 1.0 / x
ok := q(2.0)|};
  [%expect
    {|
    q : (Float) -> Float
    ok : Float
    |}];
  show
    {|q(x: Float > 0) := 1.0 / x
zero := q(0.0)|};
  [%expect {| refinement-required |}];
  show
    {|q(x: Int != 0) := 10 / x
ok := q(3)
zero := q(0)|};
  [%expect {| refinement-required |}]
;;

let%expect_test "an alias carries its interval" =
  show
    {|type Probability = Float in 0..1
r(x: Probability) := x
ok := r(0.25)|};
  [%expect
    {|
    r : (Float) -> Float
    ok : Float
    |}];
  show
    {|type Probability = Float in 0..1
r(x: Probability) := x
bad := r(2.0)|};
  [%expect {| refinement-required |}]
;;

let%expect_test "a filter establishes what a refined helper needs" =
  show
    {|positive(v: Int > 0) := v * 2
guarded := people |> filter(age > 0) |> mutate(doubled := positive(age))|};
  [%expect
    {|
    positive : (Int) -> Int
    guarded : Table<{age: Int, income: Int?, score: Float, doubled: Int}> where age in 1.., doubled in 2.., doubled % 2 == 0
    |}];
  show
    {|positive(v: Int > 0) := v * 2
unguarded := people |> mutate(doubled := positive(age))|};
  [%expect {| refinement-required |}]
;;

let%expect_test "a branch establishes what a refined helper needs" =
  show
    {|positive(v: Float > 0) := v * 2.0
safe(w) := if (w > 0.0) positive(w) else 0.0|};
  [%expect
    {|
    positive : (Float) -> Float
    safe : (Float) -> Float
    |}];
  show
    {|positive(v: Float > 0) := v * 2.0
guessed(w) := positive(w)|};
  [%expect {| refinement-required |}]
;;

let%expect_test "refined parameters compose" =
  show
    {|a(x: Float > 0) := x
b(y: Float > 0) := a(y)|};
  [%expect
    {|
    a : (Float) -> Float
    b : (Float) -> Float
    |}];
  show
    {|a(x: Float > 0) := x
c(z) := a(z)|};
  [%expect {| refinement-required |}]
;;

let%expect_test "an ordering between columns bounds their difference" =
  show
    {|ordered := people |> filter(age < income, missing = skip) |> mutate(gap := income - age)|};
  [%expect
    {| ordered : Table<{age: Int, income: Int, score: Float, gap: Int}> where gap in 1.., age - income in ..-1 |}]
;;

let%expect_test "offsets and transitivity" =
  show
    {|shifted := people |> filter(age + 5 < income, missing = skip)
chained := people |> filter(age < income, missing = skip) |> filter(income < 1000) |> mutate(room := 1000 - age)|};
  [%expect
    {|
    shifted : Table<{age: Int, income: Int, score: Float}> where age - income in ..-6
    chained : Table<{age: Int, income: Int, score: Float, room: Int}> where age in ..998, income in ..999, room in 2.., age - income in ..-1
    |}]
;;

let%expect_test "float orderings carry only exact relations" =
  show
    {|before := people |> filter(score < 3.0 and score > 0.0) |> mutate(twice := score + score)|};
  [%expect
    {| before : Table<{age: Int, income: Int?, score: Float, twice: Float}> where score in 0<..<3, twice in 0<..6 |}]
;;

let%expect_test "relations follow renames and die with replaced columns" =
  show
    {|renamed := people |> filter(age < income, missing = skip) |> rename(a := age)
replaced := people |> filter(age < income, missing = skip) |> mutate(age := 0)|};
  [%expect
    {|
    renamed : Table<{a: Int, income: Int, score: Float}> where a - income in ..-1
    replaced : Table<{age: Int, income: Int, score: Float}> where age in 0..0
    |}]
;;

let%expect_test "a relation and an interval bound each other" =
  show {|bounded := people |> filter(age < income and income < 1000, missing = skip)|};
  [%expect
    {| bounded : Table<{age: Int, income: Int, score: Float}> where age in ..998, income in ..999, age - income in ..-1 |}]
;;

let explain source =
  match Frontend.parse (Lexing.from_string source) with
  | items ->
    (match
       Elaborate.program
         (Elaborate.environment ~inputs:Native.inputs ~directory:"." ~strict:true ())
         items
     with
     | _ -> print_endline "accepted"
     | exception exn -> print_endline (Diagnostic.of_exn exn).message)
;;

let%expect_test "a divisor known to be zero is rejected" =
  explain {|bad := 3.0 / 0.0|};
  explain {|root := sqrt(-4.0)|};
  explain {|logged := log(0.0)|};
  explain {|power := (-8.0) ^ 0.5|};
  [%expect
    {|
    This operation needs != 0, but its operand is 0..0 here, so it can never succeed
    This operation needs 0.., but its operand is -4..-4 here, so it can never succeed
    This operation needs 0<.., but its operand is 0..0 here, so it can never succeed
    This operation needs a base above 0, or a base and exponent both at least 0, or a whole exponent with a nonzero base or an exponent at least 0, but its operand is base -8..-8, exponent 0.5..0.5 here, so it can never succeed
    |}]
;;

let%expect_test "known operands inside the domain are accepted" =
  explain
    {|fine := 3.0 / 2.0
root := sqrt(4.0)
power := 2.0 ^ -1.0
whole := (-2.0) ^ 3
branch(x) := if (x > 0.0) log(x) else None|};
  [%expect {| accepted |}]
;;

let%expect_test "unproven operands over data are pending, proven ones are clean" =
  show
    {|rates := people |> mutate(per := score / age, logged := log(score))
positive := people |> filter(score > 0.0) |> mutate(logged := log(score))|};
  [%expect
    {|
    rates : Table<{age: Int, income: Int?, score: Float, per: Float, logged: Float}>
    positive : Table<{age: Int, income: Int?, score: Float, logged: Float}> where score in 0<..
    |}]
;;

let%expect_test "a helper's domain requirement moves to its calls" =
  explain
    {|inverse(x) := 1.0 / x
fine := inverse(2.0)|};
  explain
    {|inverse(x) := 1.0 / x
bad := inverse(0.0)|};
  explain
    {|inverse(x) := 1.0 / x
twice(y) := inverse(y - 1.0)
bad := twice(1.0)|};
  explain
    {|inverse(x: Float != 0) := 1.0 / x
fine := inverse(2.0)|};
  [%expect
    {|
    accepted
    This operation needs != 0, but its operand is 0..0 here, so it can never succeed
    This operation needs != 0, but its operand is 0..0 here, so it can never succeed
    accepted
    |}]
;;

let%expect_test "a residue filter gives a residue class" =
  show
    {|odd := people |> filter(age % 2 == 1) |> mutate(half := 10 / age, next := age + 1, rest := age % 2)|};
  [%expect
    {| odd : Table<{age: Int, income: Int?, score: Float, half: Float, next: Int, rest: Int}> where age % 2 == 1, next % 2 == 0, rest in 1..1 |}]
;;

let%expect_test "sums of columns are relations too" =
  show
    {|bounded := people |> filter(age + income <= 100 and income >= 30, missing = skip)
paired := people |> filter(age - income >= 0 and income + score >= 0.0, missing = skip)
mirrored := people |> filter(age >= -income, missing = skip) |> mutate(total := age + income)|};
  [%expect
    {|
    bounded : Table<{age: Int, income: Int, score: Float}> where age in ..70, income in 30.., age + income in ..100
    paired : Table<{age: Int, income: Int, score: Float}> where score + income in 0.., age - income in 0.., score + age in 0..
    mirrored : Table<{age: Int, income: Int, score: Float, total: Int}> where total in 0.., age + income in 0..
    |}]
;;

let%expect_test "a requirement through a local binding moves to calls" =
  explain
    {|inverse(x) := {
  d := x - 1.0
  1.0 / d
}
bad := inverse(1.0)|};
  explain
    {|local := {
  d := 0.0
  1.0 / d
}|};
  explain
    {|guarded(x) := match x { _ if x > 0.0 => log(x), _ => 0.0 }
v := guarded(-1.0)|};
  explain
    {|unguarded(x) := match x { _ => log(x) }
v := unguarded(-1.0)|};
  [%expect
    {|
    This operation needs != 0, but its operand is 0..0 here, so it can never succeed
    This operation needs != 0, but its operand is 0..0 here, so it can never succeed
    accepted
    This operation needs 0<.., but its operand is -1..-1 here, so it can never succeed
    |}]
;;

let%expect_test "safe helpers return the value or None and carry their bound" =
  show
    {|guarded := people |> mutate(p := positive(age), n := nonnegative(score), z := nonzero(age), r := ratio(score, age))
logged := guarded |> mutate(l := log(p))|};
  explain
    {|fine(x) := ratio(1.0, x)
zero := fine(0.0)|};
  [%expect
    {|
    guarded : Table<{age: Int, income: Int?, score: Float, p: Int?, n: Float?, z: Int?, r: Float?}> where p in 1.., n in 0.., z != 0
    logged : Table<{age: Int, income: Int?, score: Float, p: Int?, n: Float?, z: Int?, r: Float?, l: Float?}> where p in 1.., n in 0.., z != 0
    accepted
    |}]
;;

let%expect_test "range arms, earlier arms and bound variables refine the arm" =
  explain
    {|f(x) := match x { ..<1.0 => 0.0, _ => log(x) }
v := f(-3.0)|};
  explain
    {|f(x) := match x { 1.0.. => log(x), _ => 0.0 }
v := f(-2.0)|};
  explain
    {|f(x) := match x { n => log(n) }
v := f(-1.0)|};
  [%expect
    {|
    accepted
    accepted
    This operation needs 0<.., but its operand is -1..-1 here, so it can never succeed
    |}]
;;

let%expect_test "known bounds make a range match exhaustive" =
  show
    {|banded := people |> filter(age >= 0) |> mutate(band := match age { 0..<18 => 1, 18.. => 2 })|};
  show {|open := people |> mutate(band := match age { 0..<18 => 1, 18.. => 2 })|};
  [%expect
    {|
    banded : Table<{age: Int, income: Int?, score: Float, band: Int}> where age in 0..
    nonexhaustive-match
    |}]
;;

let%expect_test "Int facts end at the Int range" =
  show
    {|banded := people |> mutate(band := match age { -9_007_199_254_740_991..<0 => 1, 0..9_007_199_254_740_991 => 2 })|};
  show
    {|top := people |> filter(age >= 9_007_199_254_740_990) |> mutate(next := age + 1, back := -age)|};
  [%expect
    {|
    banded : Table<{age: Int, income: Int?, score: Float, band: Int}>
    top : Table<{age: Int, income: Int?, score: Float, next: Int, back: Int}> where age in 9007199254740990.., next in 9007199254740991..9007199254740991, back in ..-9007199254740990
    |}]
;;

let%expect_test "n() is positive in a group and nonnegative over a whole table" =
  show {|grouped := people |> summarize(s := sqrt(-n()), by = age)|};
  show {|whole := people |> summarize(s := sqrt(-n()))|};
  [%expect
    {|
    refinement-required
    whole : Table<{s: Float}>
    |}]
;;
