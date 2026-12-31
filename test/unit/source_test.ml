open Rupam

let place (p : Lexing.position) =
  Printf.sprintf "%d:%d" p.pos_lnum (p.pos_cnum - p.pos_bol + 1)
;;

let report source =
  match Frontend.read source with
  | _ -> print_endline "accepted"
  | exception Diagnostic.Error { code; message; span = Some (first, last); _ } ->
    Printf.printf
      "%s-%s %s: %s\n"
      (place first)
      (place last)
      (Diagnostic.name code)
      message
  | exception Diagnostic.Error { message; span = None; _ } ->
    print_endline ("no position: " ^ message)
;;

let%expect_test "an error in a string slot is reported inside the slot" =
  List.iter
    report
    [ "a := 1\ns := \"{a <=}\""
    ; "a := 1\ns := \"{a"
    ; "a := 1\ns := \"{a\""
    ; "a := 1\ns := \"{a\nb}\""
    ; "s := \"{}\""
    ; "s := \"x {a b} y\""
    ; "s := \"x {f(a} y\""
    ; "s := \"{f(\"{b +}\")}\""
    ; "s := \"{a # b}\""
    ; "s := \"{fn}\""
    ; "s := \"{a::.2\""
    ; "s := \"{a=::.2f}\""
    ; "s := \"} {a}\""
    ; "s := p\"{a <=}.csv\""
    ; "s := 1 +"
    ];
  [%expect
    {|
    2:12-2:13 bad-interpolation: Unexpected }. A string slot holds one expression
    2:7-2:8 bad-interpolation: Unclosed { in a string
    2:7-2:8 bad-interpolation: Unclosed { in a string
    2:7-2:8 bad-interpolation: Unclosed { in a string
    1:8-1:9 bad-interpolation: Unexpected }. A string slot holds one expression
    1:12-1:13 bad-interpolation: Unexpected b. A string slot holds one expression
    1:13-1:14 bad-interpolation: Unexpected }. A string slot holds one expression
    1:15-1:16 bad-interpolation: Unexpected }. A string slot holds one expression
    1:10-1:15 bad-interpolation: A string slot cannot hold a comment
    1:8-1:10 bad-interpolation: Unexpected fn in a string slot
    1:7-1:8 bad-interpolation: Unclosed format in a string slot
    1:9-1:10 bad-interpolation: Unexpected =. A string slot holds one expression
    1:7-1:8 bad-interpolation: Unmatched } in a string; write \} for a literal brace
    1:13-1:14 bad-interpolation: Unexpected }. A string slot holds one expression
    1:9-1:9 incomplete-input: Unfinished expression
    |}]
;;

let%expect_test "nested strings and echoes are read from tokens" =
  List.iter
    report
    [ "s := \"{f(\"x\")}\""
    ; "s := \"{f(\"{g(\"{a}\")}\")}\""
    ; "s := \"{a == b=}\""
    ; "s := \"{a <= b}\""
    ; "s := \"{f(a = 1)=}\""
    ; "s := \"{f(`a::b`)::.2f}\""
    ; "s := \"{f({x = 1})::.2f}\""
    ];
  [%expect
    {|
    accepted
    accepted
    accepted
    accepted
    accepted
    accepted
    accepted
    |}]
;;

let%expect_test "source is UTF-8, with or without a byte order mark" =
  List.iter
    report
    [ "a := 1\ns := \"x\xffy\""
    ; "# \xc3"
    ; "\xef\xbb\xbfa := 1"
    ; "\xef\xbb\xbfa := )"
    ; "a := 1\n\xef\xbb\xbfb := 2"
    ];
  [%expect
    {|
    2:8-2:9 syntax-error: The byte 0xFF is not valid UTF-8. Save the source as UTF-8
    1:3-1:4 syntax-error: The byte 0xC3 is not valid UTF-8. Save the source as UTF-8
    accepted
    1:6-1:7 syntax-error: Unexpected )
    2:1-2:5 syntax-error: Invalid Unicode identifier
    |}]
;;

let%expect_test "formatting keeps a slot as written" =
  print_string
    (Format.program
       (Frontend.read "s := \"{ a+b= } {f( \"{a}\" )::.2f} {a =}\"\nt := p\"d/{n}.csv\""));
  [%expect
    {|
    s := "{ a+b= } {f( "{a}" )::.2f} {a =}"
    t := p"d/{n}.csv"
    |}]
;;
