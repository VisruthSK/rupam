open Rupam
open Rupam_native

let data =
  let path = Filename.temp_file "library" ".csv" in
  Out_channel.with_open_bin path (fun channel ->
    output_string channel "g,x,i,m\nA,1.5,1,\nA,3.0,2,2.0\nB,5.0,4,3.0\n");
  String.map (fun c -> if c = '\\' then '/' else c) path
;;

let scope () = Elaborate.environment ~inputs:Native.inputs ~directory:"." ~strict:true ()

let show source =
  match
    let program = Printf.sprintf "d := read_csv(\"%s\")\n%s" data source in
    let env, _ = Elaborate.program (scope ()) (Frontend.read program) in
    List.iter
      (fun (name, _, description) ->
         if name <> "d" then Printf.printf "%s : %s\n" name description)
      (Scope.bindings env)
  with
  | () -> ()
  | exception exn ->
    let d = Diagnostic.of_exn exn in
    Printf.printf "%s: %s\n" (Diagnostic.name d.code) d.message;
    List.iter
      (fun (((at : Lexing.position), _), note) ->
         Printf.printf "  %d: %s\n" at.pos_lnum note)
      d.related
;;

let%expect_test "the types derived from the library's definitions" =
  List.iter
    (fun (name, binding) ->
       Option.iter (Printf.printf "%s : %s\n" name) (Scope.describe binding))
    (scope ()).library;
  [%expect
    {|
    abs : (Number) -> Number
    ceiling : (Float) -> Float
    trunc : (Float) -> Float
    round : (Float) -> Float
    sign : (Number) -> Int
    length : ([a]) -> Int
    rev : ([a]) -> [a]
    keep : ([a], (a) -> Bool) -> [a?]
    unique : ([a]) -> [a]
    str_length : (String) -> Int
    str_starts : (String, String) -> Bool
    str_ends : (String, String) -> Bool
    str_trim : (String) -> String
    wday : (Date) -> Int
    yday : (Date) -> Int
    day : (Date) -> Int
    month : (Date) -> Int
    year : (Date) -> Int
    positive : (Number) -> Number?
    nonnegative : (Number) -> Number?
    nonzero : (Number) -> Number?
    ratio : (Number, Number) -> Float?
    count : (t: Table, ...keys: columns) -> Table
    rename : (t: Table, ...names: named columns) -> Table
    mad : (Column<Number>) -> Float?; reduces x per group (median); needs missing = when x can be missing
    years : (Int) -> Period
    n_col : (t: Table) -> value
    percent_rank : (Column<Comparable>) -> Float?; reduces x per group (rank, sum); needs missing = when x can be missing
    center : (Column<Number>) -> Column<Float>; reduces x per group (mean); needs missing = when x can be missing
    scale : (Column<Number>) -> Float?; reduces x per group (sd); needs missing = when x can be missing
    standardize : (Column<Number>) -> Float?; reduces x per group (mean, sd); needs missing = when x can be missing
    rescale : (Column<Number>) -> Float?; reduces x per group (max, min); needs missing = when x can be missing
    |}]
;;

let%expect_test "library results on required, optional and vector input" =
  show
    {|required := d |> mutate(c := center(x), s := scale(x), z := standardize(x), r := rescale(i), by = g) |> select(c, s, z, r)
optional := d |> mutate(c := center(m), z := standardize(m), missing = skip) |> select(c, z)
signs := d |> mutate(p := positive(i), q := nonnegative(m), o := nonzero(x), r := ratio(i, x)) |> select(p, q, o, r)
vector := standardize([1, 2, 4])
missing := rescale([1.0, None], missing = skip)|};
  [%expect
    {|
    required : Table<{c: Float, s: Float?, z: Float?, r: Float?}>
    optional : Table<{c: Float?, z: Float?}>
    signs : Table<{p: Int?, q: Float?, o: Float?, r: Float?}> where p in 1.., q in 0.., o != 0
    vector : [Float?]
    missing : [Float?]
    |}]
;;

let%expect_test "a mistake in a library call is reported at the call" =
  show {|d |> mutate(z := standardize(m))|};
  show {|standardize(1.0)|};
  show {|positive(1, 2)|};
  show {|positive("a")|};
  show {|ratio(1)|};
  [%expect
    {|
    missing-policy-required: standardize reduces a column that can be missing, through mean. Say what to do with missing values: missing = skip ignores them, missing = keep makes the result missing, missing = error stops the run
      2: mean reduces the column here
    column-required: standardize reduces x, so it needs a column or a vector, not a single value. standardize : (Column<Number>) -> Float?
    wrong-arguments: positive takes 1 argument
    type-mismatch: Expected Number, found String
    wrong-arguments: ratio takes 2 arguments
    |}]
;;

let%expect_test "library names are values, and columns and definitions shadow them" =
  show
    {|signs := map([1, 0, -1], positive)
column := d |> mutate(scale := x) |> mutate(y := scale * 2.0) |> select(y)
center(x) := x
own := center(3)|};
  [%expect
    {|
    signs : [Int?]
    column : Table<{y: Float}>
    center : (a) -> a
    own : Int
    |}]
;;

let%expect_test "what a definition keeps of the built-in rule" =
  show
    {|mean_of(x) := sum(x) / sum(some(x))
abs_of(x) := if (x < 0) -x else x
pmin_of(a, b) := if (a < b) a else b
groups := d |> summarize(a := mean(x), b := mean_of(x), by = g)
all := d |> summarize(a := mean(x), b := mean_of(x))
skipped := d |> summarize(a := mean(m, missing = skip), b := mean_of(m, missing = skip), by = g)
facts := d |> mutate(a := abs(i), b := abs_of(i), c := pmin(i, 2), e := pmin_of(i, 2)) |> select(a, b, c, e)|};
  [%expect
    {|
    mean_of : (Column<Number>) -> Float?; reduces x per group (sum); needs missing = when x can be missing
    abs_of : (Number) -> Number
    pmin_of : (Comparable, Comparable) -> Comparable
    groups : Table<{g: String, a: Float, b: Float}>
    all : Table<{a: Float?, b: Float?}>
    skipped : Table<{g: String, a: Float?, b: Float?}>
    facts : Table<{a: Int, b: Int, c: Int, e: Int}> where a in 0.., b in 0.., e in ..2
    |}]
;;

let%expect_test "what a definition loses of the built-in rule" =
  show {|kept := d |> mutate(a := abs(m)) |> select(a)|};
  show
    {|abs_of(x) := if (x < 0) -x else x
lost := d |> mutate(a := abs_of(m))|};
  show
    {|mad_of(x) := {
  middle := median(x)
  median(abs(x - middle))
}
column := d |> mutate(a := mad_of(x), by = g) |> select(a)|};
  show
    {|mad_of(x) := {
  middle := median(x)
  median(abs(x - middle))
}
lost := mad_of([1.0, 2.0, 4.0])|};
  [%expect
    {|
    kept : Table<{a: Float?}> where a in 0..
    type-mismatch: Expected Column<Float>, found Column<Float?>
    mad_of : (Column<Number>) -> Float?; reduces x per group (median); needs missing = when x can be missing
    column : Table<{a: Float}>
    mad_of : (Column<Number>) -> Float?; reduces x per group (median); needs missing = when x can be missing
    lost : Float?
    |}]
;;

let%expect_test "a reduction reads Bool when its definition does" =
  show
    {|share := d |> summarize(a := mean(x > 1.5), by = g)
vector := mean([TRUE, FALSE])|};
  show {|spread := sd([TRUE, FALSE])|};
  [%expect
    {|
    share : Table<{g: String, a: Float}>
    vector : Float?
    type-mismatch: Expected Float, found Bool
    |}]
;;

let domain_checks source =
  let program = Printf.sprintf "d := read_csv(\"%s\")\n%s" data source in
  let _, items = Elaborate.program (scope ()) (Frontend.read program) in
  List.iter
    (fun target ->
       let module B = (val Backend.of_target target) in
       let code = B.statements (Host.checking (B.names Here)) items in
       Printf.printf
         "%s: %d\n"
         (Target.name target)
         (List.length (Astring.String.cuts ~sep:"outside that" code) - 1))
    Target.all
;;

let%expect_test "a count of present values divides their sum without a check" =
  let own =
    {|own(x) := {
  count := sum(some(x))
  middle := sum(x) / count
  middle + sum(Float(x) - middle) / count
}|}
  in
  let show uses = domain_checks (own ^ "\n" ^ uses) in
  show "a := d |> summarize(a := own(x), b := own(i), by = g)";
  show "b := d |> summarize(a := own(m, missing = skip), by = g)";
  show "xs := [1.0, 2.0]\nc := own(xs)";
  [%expect
    {|
    r-tidypolars: 0
    r-dplyr: 0
    python-polars: 0
    r-tidypolars: 0
    r-dplyr: 0
    python-polars: 0
    r-tidypolars: 0
    r-dplyr: 0
    python-polars: 0
    |}];
  show "d2 := d |> summarize(a := sum(x) / sum(some(m)), by = g)";
  show "e := d |> summarize(a := 1.0 / sum(some(x)), by = g)";
  show "f := d |> summarize(a := sum(coalesce(m, 0.0)) / sum(some(m)), by = g)";
  [%expect
    {|
    r-tidypolars: 1
    r-dplyr: 1
    python-polars: 1
    r-tidypolars: 1
    r-dplyr: 1
    python-polars: 1
    r-tidypolars: 1
    r-dplyr: 1
    python-polars: 1
    |}]
;;

let%expect_test "the reference evaluator gives every external function a meaning" =
  List.iter
    (fun f ->
       if Function.signature f <> None && not (Reference.defines f)
       then print_endline (Function.name f))
    Function.all;
  [%expect {||}]
;;
