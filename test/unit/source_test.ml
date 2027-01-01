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
    2:1-2:4 syntax-error: U+FEFF ZERO WIDTH NO-BREAK SPACE does not show. Delete it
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

let%expect_test "a character that does not show is an error where it stands" =
  List.iter
    report
    [ "a := 1\ns := \"x\u{202e}y\""
    ; "s := p\"d/\u{200b}x.csv\""
    ; "s := r\"a\u{2060}\""
    ; "# note \u{2066}"
    ; "`a\u{ad}b` := 1"
    ; "a\u{200b}b := 1"
    ; "s := \"{f(\"\u{202e}\")}\""
    ; "s := \"\u{1f469}\u{200d}\u{1f52c}\" # \u{200c}"
    ; "s := \"\tx\""
    ];
  [%expect
    {|
    2:8-2:11 syntax-error: U+202E RIGHT-TO-LEFT OVERRIDE does not show. Write \u{202e}
    1:10-1:13 syntax-error: U+200B ZERO WIDTH SPACE does not show. Delete it
    1:9-1:12 syntax-error: U+2060 WORD JOINER does not show. Delete it
    1:8-1:11 syntax-error: U+2066 LEFT-TO-RIGHT ISOLATE does not show. Delete it
    1:3-1:5 syntax-error: U+00AD SOFT HYPHEN does not show. Delete it
    1:2-1:5 syntax-error: U+200B ZERO WIDTH SPACE does not show. Delete it
    1:11-1:14 syntax-error: U+202E RIGHT-TO-LEFT OVERRIDE does not show. Write \u{202e}
    accepted
    accepted
    |}]
;;

let%expect_test "a pasted lookalike names the plain character" =
  List.iter
    report
    [ "x := \u{201c}a\u{201d}"
    ; "x := a\u{2212}b"
    ; "x := a \u{2013} b"
    ; "x :=\u{a0}1"
    ; "f\u{ff08}x)"
    ; "x := 1 \u{2603}"
    ; "s := \"a \u{2212} \u{201c}b\u{201d}\""
    ];
  [%expect
    {|
    1:6-1:9 syntax-error: U+201C LEFT DOUBLE QUOTATION MARK is not part of the language. Write "
    1:7-1:10 syntax-error: U+2212 MINUS SIGN is not part of the language. Write -
    1:8-1:11 syntax-error: U+2013 EN DASH is not part of the language. Write -
    1:5-1:7 syntax-error: U+00A0 NO-BREAK SPACE is not an ordinary space. Write a space
    1:2-1:5 syntax-error: U+FF08 FULLWIDTH LEFT PARENTHESIS is not part of the language. Write (
    1:8-1:11 syntax-error: Invalid Unicode identifier
    accepted
    |}]
;;

let%expect_test "formatting writes a hidden character as an escape" =
  let once = Format.program (Frontend.read "s := \"a\\u{202e}{b}\"") in
  print_string once;
  print_string (Format.program (Frontend.read once));
  [%expect {| s := "a\u{202e}{b}"s := "a\u{202e}{b}" |}]
;;

let%expect_test "errors and table cells show hidden characters" =
  (match Diagnostic.fail Type_mismatch "a\u{202e}b\nc" with
   | exception Diagnostic.Error d -> print_endline d.message
   | () -> ());
  print_endline (Display.cell "a\u{200f}b\nc");
  print_endline (Display.host_literal "a\u{202e}\u{e0041}");
  [%expect
    {|
    a\u{202e}b
    c
    a\u{200f}b\nc
    "a\u202e\U000e0041"
    |}]
;;

let%expect_test "every hidden character is rejected everywhere in source" =
  let written u =
    let b = Buffer.create 4 in
    Buffer.add_utf_8_uchar b u;
    Buffer.contents b
  in
  let places =
    [ "x := \"a%b\""
    ; "x := \"{f(\"%\")}\""
    ; "x := \"{s::%<6}\""
    ; "x := p\"a%b\""
    ; "x := r\"a%b\""
    ; "# a%b"
    ; "`a%b` := 1"
    ; "a%b := 1"
    ; "x := %1"
    ]
  in
  let characters =
    List.filter
      (fun u -> Unicode.hidden u && not (List.mem (Uchar.to_int u) [ 0x0A; 0x0D ]))
      (List.filter_map
         (fun code -> if Uchar.is_valid code then Some (Uchar.of_int code) else None)
         (List.init 0xE1000 Fun.id))
  in
  let accepted =
    List.concat_map
      (fun place ->
         List.filter
           (fun u ->
              let source = String.concat (written u) (String.split_on_char '%' place) in
              match Frontend.read source with
              | _ -> true
              | exception Diagnostic.Error _ -> false)
           characters)
      places
  in
  Printf.printf
    "%d characters, %d accepted"
    (List.length characters)
    (List.length accepted);
  [%expect {| 177 characters, 0 accepted |}]
;;

let%expect_test "A keyword right after a dot needs no backticks" =
  print_string
    (Format.program
       (Frontend.read "x := a.`type`.match + b.`gross revenue` + {`if` = 1}.if"));
  [%expect {| x := a.type.match + b.`gross revenue` + {`if` = 1}.if |}]
;;
