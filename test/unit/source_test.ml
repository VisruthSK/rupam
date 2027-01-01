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
    1:8-1:11 syntax-error: U+2603 SNOWMAN is not allowed in a name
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

let%expect_test "a name that is not allowed gives the character and a plain name" =
  List.iter
    report
    [ "x\u{b2} := 1"
    ; "\u{b2} := 1"
    ; "\u{2081}x := 1"
    ; "\u{fb01}n := 1"
    ; "\u{ff41} := 1"
    ; "\u{1d400} := 1"
    ; "a\u{f7}b"
    ; "a\u{221a}b"
    ; "a\u{fe0f} := 1"
    ];
  [%expect
    {|
    1:2-1:4 syntax-error: U+00B2 SUPERSCRIPT TWO is not allowed in a name. For a power, write x^2
    1:1-1:3 syntax-error: U+00B2 SUPERSCRIPT TWO is not allowed in a name
    1:1-1:4 syntax-error: U+2081 SUBSCRIPT ONE is not allowed in a name
    1:1-1:4 syntax-error: U+FB01 LATIN SMALL LIGATURE FI is not allowed in a name. Write fin
    1:1-1:4 syntax-error: U+FF41 FULLWIDTH LATIN SMALL LETTER A is not allowed in a name. Write a
    1:1-1:5 syntax-error: U+1D400 MATHEMATICAL BOLD CAPITAL A is not allowed in a name. Write A
    1:2-1:4 syntax-error: U+00F7 DIVISION SIGN is not part of the language. Write /
    1:2-1:5 syntax-error: U+221A SQUARE ROOT is not allowed in a name
    1:2-1:5 syntax-error: U+FE0F VARIATION SELECTOR-16 does not show. Delete it
    |}]
;;

let%expect_test "names that look the same are an error" =
  List.iter
    report
    [ "a := 1\n\u{430} := 2"
    ; "o := 1\n\u{3bf} := 2"
    ; "A := 1\n\u{391} := 2"
    ; "caf\u{e9} := 1\n`cafe\u{301}` := 2"
    ; "`a` := 1\n`\u{430}` := 2"
    ; "l1 := 1\nll := 2\n\u{3b1} := 3"
    ; "a := 1\n\u{3b1} := 2"
    ];
  [%expect
    {|
    2:1-2:3 ambiguous-name: `а` and `a` look the same but are different names: U+0430 CYRILLIC SMALL LETTER A and U+0061 LATIN SMALL LETTER A. Use one spelling
    2:1-2:3 ambiguous-name: `ο` and `o` look the same but are different names: U+03BF GREEK SMALL LETTER OMICRON and U+006F LATIN SMALL LETTER O. Use one spelling
    2:1-2:3 ambiguous-name: `Α` and `A` look the same but are different names: U+0391 GREEK CAPITAL LETTER ALPHA and U+0041 LATIN CAPITAL LETTER A. Use one spelling
    2:1-2:9 ambiguous-name: `café` and `café` look the same but are different names: U+0065 LATIN SMALL LETTER E and U+00E9 LATIN SMALL LETTER E WITH ACUTE. Use one spelling
    accepted
    accepted
    accepted
    |}]
;;

let%expect_test "formatting keeps the operators that were written" =
  let formatted source =
    let items, comments = Frontend.read_surface source in
    Format.file ~source ~comments items
  in
  List.iter
    (fun source ->
       let once = formatted source in
       print_string once;
       if formatted once <> once then print_endline "changed again")
    [ "f(g:Int\u{2192}Int,x:Int \u{2265} 0):=g(x)\u{d7}2"
    ; "a\u{2264}b and not c\u{2209}d or \u{ac} (e<=f)"
    ; "a not  in b \u{2228} \u{ac}c"
    ; "s := \"{a\u{2260}b} and {c!=d}\" # a \u{2264} b"
    ; "cafe\u{301} := 1.0 ~= 1.0 \u{2227} 1.0\u{2248}1.0"
    ];
  [%expect
    {|
    f(g: (Int → Int), x: Int ≥ 0) := g(x) × 2
    a ≤ b and not c ∉ d or ¬e <= f
    a not in b ∨ ¬c
    s := "{a≠b} and {c!=d}" # a ≤ b
    café := 1.0 ~= 1.0 ∧ 1.0 ≈ 1.0
    |}]
;;

let%expect_test "a backslash name completes to its character" =
  List.iter
    (fun line ->
       match Symbols.complete line with
       | None -> print_endline "none"
       | Some (start, found) ->
         Printf.printf
           "%d %s\n"
           start
           (String.concat
              ", "
              (List.map (fun (name, symbol) -> name ^ " " ^ symbol) found)))
    [ "x \\in"; "x \\no"; "\\ep"; "x\\_1"; "\\D"; "a + b"; "\\in y" ];
  [%expect
    {|
    2 \in ∈
    2 \notin ∉
    0 \epsilon ε
    1 \_1 ₁
    0 \Delta Δ
    none
    none
    |}]
;;

let%expect_test "scripts keep names that the target allows" =
  let _, items =
    Elaborate.program
      (Elaborate.environment ~directory:"." ~strict:true ())
      (Frontend.read
         "\u{3b1} := 1\n\
          x\u{2081} := 2\n\
          x\u{1d62} := 3\n\
          xi := 4\n\
          \u{5024} := 5\n\
          \u{3b1} + x\u{2081} + x\u{1d62} + xi + \u{5024}")
  in
  List.iter
    (fun target ->
       let module B = (val Backend.of_target target) in
       let script, _ = B.script Project items in
       print_endline (Target.name target);
       String.split_on_char '\n' script
       |> List.filter (fun line ->
         (not (Unicode.ascii line)) || String.starts_with ~prefix:"x" line)
       |> List.iter print_endline)
    Target.all;
  [%expect
    {|
    r-tidypolars
    `α` <- 1
    x_1 <- 2
    `xᵢ` <- 3
    xi <- 4
    `値` <- 5
    print(`α` + x_1 + `xᵢ` + xi + `値`)
    r-dplyr
    `α` <- 1
    x_1 <- 2
    `xᵢ` <- 3
    xi <- 4
    `値` <- 5
    print(`α` + x_1 + `xᵢ` + xi + `値`)
    python-polars
    α = 1
    x_1 = 2
    xᵢ = 3
    xi_2 = 4
    値 = 5
    print(α + x_1 + xᵢ + xi_2 + 値)
    |}]
;;

let%expect_test
    "a column matches exactly, then in normal form, then without hidden characters"
  =
  List.iter
    (fun (columns, name) ->
       print_endline
         (match Column_names.resolve columns name with
          | Ok column -> Display.revealed column
          | Error several -> "several: " ^ Display.revealed (String.concat ", " several)))
    [ [ "caf\u{e9}"; "cafe\u{301}" ], "cafe\u{301}"
    ; [ "cafe\u{301}" ], "caf\u{e9}"
    ; [ "a\u{200b}"; "b" ], "a"
    ; [ "a\u{200b}"; "a" ], "a"
    ; [ "a\u{200b}"; "a\u{2060}" ], "a"
    ; [ "b" ], "a"
    ];
  [%expect
    {|
    café
    café
    a\u{200b}
    a
    several: a\u{200b}, a\u{2060}
    a
    |}]
;;

let%expect_test "each operator means the same in both spellings" =
  let spellings =
    [ "\u{2264}", "<="
    ; "\u{2265}", ">="
    ; "\u{2260}", "!="
    ; "\u{2248}", "~="
    ; "\u{2208}", "in"
    ; "\u{2209}", "not in"
    ; "\u{d7}", "*"
    ; "\u{2227}", "and"
    ; "\u{2228}", "or"
    ]
  in
  let formatted source =
    let items, comments = Frontend.read_surface source in
    Format.file ~source ~comments items
  in
  let in_ascii text =
    List.fold_left
      (fun text (symbol, ascii) ->
         String.concat ascii (Astring.String.cuts ~sep:symbol text))
      text
      (("\u{ac}", "not ") :: spellings)
  in
  List.iter
    (fun (first, _) ->
       List.iter
         (fun (second, _) ->
            List.iter
              (fun source ->
                 let written = formatted source in
                 if
                   in_ascii written <> formatted (in_ascii source)
                   || formatted written <> written
                 then print_endline source)
              [ Printf.sprintf "(a %s b) %s c" first second
              ; Printf.sprintf "a %s (b %s c)" first second
              ; Printf.sprintf "\u{ac}(a %s b) and \u{ac}(b %s c)" first second
              ])
         spellings)
    spellings;
  [%expect {| |}]
;;

let%expect_test "every letter allowed in a name keeps a valid name in normal form" =
  for code = 0 to 0x10FFFF do
    if Uchar.is_valid code
    then (
      let name = Unicode.text (Uchar.of_int code) in
      if Unicode.valid_name name
      then (
        let normal = Unicode.normal name in
        if
          (not (Unicode.valid_name normal))
          || Unicode.normal normal <> normal
          || Unicode.readable normal = ""
        then Printf.printf "%04X\n" code))
  done;
  [%expect {| |}]
;;
