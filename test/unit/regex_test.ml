let search pattern text =
  match Rupam.Regex.parse pattern with
  | Ok regex -> string_of_bool (Rupam.Regex.search regex text)
  | Error message -> "invalid: " ^ message
;;

let show cases =
  List.iter
    (fun (pattern, text) ->
       Printf.printf
         "%-22s %-10s %s\n"
         pattern
         (String.concat "\\n" (String.split_on_char '\n' text))
         (search pattern text))
    cases
;;

let%expect_test "matching follows the spec's dialect" =
  show
    [ "^c[a-z]+$", "cost"
    ; "^c[a-z]+$", "Cost"
    ; "st", "cost"
    ; "^.$", "é"
    ; "^..$", "é"
    ; "^\\w+$", "café"
    ; "^\\d{2,3}$", "123"
    ; "^\\d{2,3}$", "1234"
    ; "^a.c$", "a\nc"
    ; "^(ab|cd)+$", "abcdab"
    ; "^(?:x|y)*?z$", "xyz"
    ; "^(?<year>\\d{4})-\\d\\d$", "2026-01"
    ; "^[^\\s,]+$", "a,b"
    ; "^[a\\-z]+$", "a-z"
    ; "^[é-ü]$", "ö"
    ; "^(a*)*b$", "aaaa"
    ];
  [%expect
    {|
    ^c[a-z]+$              cost       true
    ^c[a-z]+$              Cost       false
    st                     cost       true
    ^.$                    é         true
    ^..$                   é         false
    ^\w+$                  café      false
    ^\d{2,3}$              123        true
    ^\d{2,3}$              1234       false
    ^a.c$                  a\nc       false
    ^(ab|cd)+$             abcdab     true
    ^(?:x|y)*?z$           xyz        true
    ^(?<year>\d{4})-\d\d$  2026-01    true
    ^[^\s,]+$              a,b        false
    ^[a\-z]+$              a-z        true
    ^[é-ü]$              ö         true
    ^(a*)*b$               aaaa       false
    |}]
;;

let%expect_test "invalid patterns name the problem" =
  show
    [ "(a", ""
    ; "a)", ""
    ; "[a", ""
    ; "[z-a]", ""
    ; "*a", ""
    ; "a**", ""
    ; "a{3,2}", ""
    ; "a{,2}", ""
    ; "(a)\\1", ""
    ; "(?=a)", ""
    ; "(?<=a)b", ""
    ; "\\b", ""
    ; "a\\", ""
    ];
  [%expect
    {|
    (a                                invalid: a group is not closed
    a)                                invalid: a closing parenthesis has no opening one
    [a                                invalid: a character class is not closed
    [z-a]                             invalid: a class range runs backwards
    *a                                invalid: a repetition repeats nothing
    a**                               invalid: a repetition repeats nothing
    a{3,2}                            invalid: a repetition's bounds run backwards
    a{,2}                             invalid: a repetition needs a count, as in {2} or {2,5}
    (a)\1                             invalid: backreferences are not supported
    (?=a)                             invalid: a group starts with (, (?: or (?<name>; lookaround is not supported
    (?<=a)b                           invalid: a group starts with (, (?: or (?<name>; lookaround is not supported
    \b                                invalid: \b is not an escape
    a\                                invalid: the pattern ends too early
    |}]
;;
