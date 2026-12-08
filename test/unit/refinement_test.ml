open Rupam
open Rupam_native

let people =
  let path = Filename.temp_file "people" ".csv" in
  Out_channel.with_open_bin path (fun channel ->
    output_string channel "age,income,score\n21,100,1.5\n40,,2.5\n70,300,0.5\n");
  String.map (fun c -> if c = '\\' then '/' else c) path
;;

let show source =
  let program = Printf.sprintf "let people = read_csv(\"%s\")\n%s" people source in
  match
    let env, _ =
      Elaborate.program
        (Scope.empty ~inputs:Native.inputs ~directory:"." ~strict:true ())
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
    {|let adults = people |> filter(age >= 18 and age <= 65, missing = skip) |> mutate(remaining = 100 - age)|};
  [%expect
    {| adults : Table<{age: Int, income: Int?, score: Float, remaining: Int}> where age in 18=..=65, remaining in 35=..=82 |}]
;;

let%expect_test "a helper predicate refines like its body" =
  show
    {|let adult(age) = age >= 18
let direct = people |> filter(age >= 18)
let helped = people |> filter(adult(age))|};
  [%expect
    {|
    adult : (Number) -> Bool
    direct : Table<{age: Int, income: Int?, score: Float}> where age in 18=..
    helped : Table<{age: Int, income: Int?, score: Float}> where age in 18=..
    |}]
;;

let%expect_test "a presence helper refines the column" =
  show
    {|let has(x) = some(x)
let kept = people |> filter(has(income))|};
  [%expect
    {|
    has : (a) -> Bool
    kept : Table<{age: Int, income: Int, score: Float}>
    |}]
;;

let%expect_test "negation and disjunction" =
  show
    {|let negated = people |> filter(not (age < 18))
let either = people |> filter(age < 10 or age > 60)
let wide = people |> filter(score > 0.0 or score < 0.0)|};
  [%expect
    {|
    negated : Table<{age: Int, income: Int?, score: Float}> where age in 18=..
    either : Table<{age: Int, income: Int?, score: Float}>
    wide : Table<{age: Int, income: Int?, score: Float}> where score != 0
    |}]
;;

let%expect_test "an unknown predicate under keep proves nothing" =
  show {|let kept = people |> filter(income > 0, missing = keep)|};
  [%expect {| kept : Table<{age: Int, income: Int?, score: Float}> |}]
;;

let%expect_test "an unknown predicate under skip refines the present values" =
  show {|let kept = people |> filter(income > 0, missing = skip)|};
  [%expect {| kept : Table<{age: Int, income: Int, score: Float}> where income in 1=.. |}]
;;

let%expect_test "replacing a column recomputes its bounds" =
  show
    {|let replaced = people |> filter(age > 30) |> mutate(age = age - 100) |> select(age)|};
  [%expect {| replaced : Table<{age: Int}> where age in -69=.. |}]
;;

let%expect_test "rename and select carry bounds" =
  show
    {|let moved = people |> filter(score > 0.0) |> rename(points = score) |> select(points)|};
  [%expect {| moved : Table<{points: Float}> where points in 0<.. |}]
;;

let%expect_test "summaries keep only the grouping keys' bounds" =
  show
    {|let grouped = people |> filter(age > 30) |> summarize(total = sum(score), by = age)|};
  [%expect {| grouped : Table<{age: Int, total: Float?}> where age in 31=.. |}]
;;
