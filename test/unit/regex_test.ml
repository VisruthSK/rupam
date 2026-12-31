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
    ; "\\bcat\\b", "a cat"
    ; "\\bcat\\b", "cat_"
    ; "\\bcat\\b", "écat"
    ; "\\Bcat", "concat"
    ; "\\Bcat", "a cat"
    ; "\\B", "aéa"
    ; "\\B", ""
    ; "^\\b*$", ""
    ; "\\\"a", "\"a"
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
    \bcat\b                a cat      true
    \bcat\b                cat_       false
    \bcat\b                écat      true
    \Bcat                  concat     true
    \Bcat                  a cat      false
    \B                     aéa       false
    \B                                true
    ^\b*$                             true
    \"a                    "a         true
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
    ; "[a\\b]", ""
    ; "(?i)a", ""
    ; "(?i:a)", ""
    ; "(?s)a", ""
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
    [a\b]                             invalid: \b stands between characters, so a character class cannot hold it. Write it outside the [...]
    (?i)a                             invalid: (?i) asks to ignore case, and a pattern always compares case. Lower the text first, as in str_detect(str_to_lower(x), r"...")
    (?i:a)                            invalid: (?i) asks to ignore case, and a pattern always compares case. Lower the text first, as in str_detect(str_to_lower(x), r"...")
    (?s)a                             invalid: a group starts with (, (?: or (?<name>; lookaround is not supported
    a\                                invalid: the pattern ends too early
    |}]
;;

let%expect_test "repetition bounds are checked before lowering" =
  List.iter
    (fun pattern -> print_endline (search pattern ""))
    [ "a{1000}"
    ; "a{1001}"
    ; "a{2,1001}"
    ; "a{2147483648}"
    ; "a{100000000000000000000000000000000000000000}"
    ; "(a{1000}){2}"
    ];
  [%expect
    {|
    false
    invalid: a repetition count exceeds 1000
    invalid: a repetition count exceeds 1000
    invalid: a repetition count exceeds 1000
    invalid: a repetition count exceeds 1000
    invalid: a repetition expands to more than 1000 pattern atoms
    |}]
;;

let%expect_test "ambiguous repeats, nullable cycles and unanchored starts" =
  let long = String.make 100_000 'a' in
  List.iter
    (fun (pattern, text) -> print_endline (search pattern text))
    [ "^(a|aa)*b$", long
    ; "(a|aa)*b$", long
    ; "^(a|aa)*b$", long ^ "b"
    ; "^((|){1000}){1000}$", ""
    ; "^((a|)*?){2,}é$", "aaé"
    ; "a{2,3}$", "aaa\n"
    ];
  [%expect
    {|
    false
    false
    true
    true
    true
    false |}]
;;

let lowered pattern =
  match Rupam.Regex.parse pattern with
  | Ok regex ->
    Printf.printf
      "%-24s %-28s %s\n"
      pattern
      (Rupam.Regex.lower Icu regex)
      (Rupam.Regex.lower Python regex)
  | Error message -> print_endline message
;;

let%expect_test "lowering spells the dialect out for ICU, Rust and Python" =
  List.iter
    lowered
    [ "^c[a-z]+$"
    ; "a.b"
    ; "\\d\\w\\s"
    ; "\\D[^\\d]"
    ; "[a\\D]"
    ; "[^\\s\\S]"
    ; "(ab|cd)+?"
    ; "(a*)*"
    ; "x(?:)|"
    ; "a{2}b{2,}c{2,5}"
    ; "[-.]\\(\\$"
    ; "é|\\t"
    ; "(^|$)*"
    ; "\\ba\\B"
    ];
  [%expect
    {|
    ^c[a-z]+$                ^c[a-z]+\z                   ^c[a-z]+\Z
    a.b                      a[^\n]b                      a[^\n]b
    \d\w\s                   [0-9][0-9A-Z_a-z][\t-\r ]    [0-9][0-9A-Z_a-z][\t-\r ]
    \D[^\d]                  [^0-9][^0-9]                 [^0-9][^0-9]
    [a\D]                    [^0-9]                       [^0-9]
    [^\s\S]                  [^\x00-퟿-􏿿]          [^\x00-퟿-􏿿]
    (ab|cd)+?                (?:ab|cd)+?                  (?:ab|cd)+?
    (a*)*                    (?:a*)*                      (?:a*)*
    x(?:)|                   x|                           x|
    a{2}b{2,}c{2,5}          a{2}b{2,}c{2,5}              a{2}b{2,}c{2,5}
    [-.]\(\$                 [\--\.]\(\$                  [\--\.]\(\$
    é|\t                    é|\t                        é|\t
    (^|$)*                   (?:^|\z)*                    (?:^|\Z)*
    \ba\B                    (?:(?<=[0-9A-Z_a-z])(?![0-9A-Z_a-z])|(?<![0-9A-Z_a-z])(?=[0-9A-Z_a-z]))a(?:(?<=[0-9A-Z_a-z])(?=[0-9A-Z_a-z])|(?<![0-9A-Z_a-z])(?![0-9A-Z_a-z])) (?a:\b)a(?a:\B)
    |}]
;;
