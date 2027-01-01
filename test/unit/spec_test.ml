let documented text name =
  List.exists
    (fun close -> Astring.String.is_infix ~affix:("`" ^ name ^ close) text)
    [ "`"; "(" ]
;;

let undocumented file names =
  let text = In_channel.with_open_bin file In_channel.input_all in
  List.filter (fun n -> not (documented text n)) names
;;

let%expect_test "every reduction has a fixture on the columns of a row" =
  List.iter
    (fun fixture ->
       let text =
         In_channel.with_open_bin
           (Printf.sprintf "../conformance/%s.toml" fixture)
           In_channel.input_all
       in
       List.iter
         (function
           | name, Rupam.Prelude.Reduction _
             when not (Astring.String.is_infix ~affix:("fn(x) " ^ name ^ "(") text) ->
             Printf.printf "%s lacks %s\n" fixture name
           | _ -> ())
         Rupam.Prelude.all)
    [ "across-row-every-reduction"
    ; "across-row-reductions-skip"
    ; "across-row-reductions-keep"
    ];
  [%expect {| |}]
;;

let%expect_test "every built verb and builtin is in the specification" =
  let verbs, functions =
    List.partition_map
      (function
        | name, Rupam.Scope.Table_function { gives_table = true; _ } -> Left name
        | name, _ -> Right name)
      (Rupam.Elaborate.environment ~directory:"." ~strict:true ()).library
  in
  List.iter
    print_endline
    (undocumented "../../docs/spec/tables.md" (Rupam.Verb.names @ verbs)
     @ undocumented
         "../../docs/spec/stdlib.md"
         (List.sort_uniq compare (List.map fst Rupam.Prelude.all @ functions)));
  [%expect
    {|
    parse_bool_or_none
    parse_float_or_none
    parse_int_or_none
    |}]
;;
