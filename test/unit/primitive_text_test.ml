open Rupam

let%expect_test "number text is a sign, digits, a point and an exponent" =
  let show read print text =
    Printf.printf
      "%s -> %s\n"
      (Display.quote text)
      (Option.fold ~none:"none" ~some:print (read text))
  in
  List.iter
    (show Primitive_text.integer Integer.to_string)
    [ "12"
    ; "+007"
    ; "-0"
    ; "9007199254740991"
    ; "9007199254740992"
    ; "1_000"
    ; "0x10"
    ; "1."
    ; ""
    ; "1\n"
    ];
  List.iter
    (show Primitive_text.decimal string_of_float)
    [ "1.5e3"
    ; ".5"
    ; "5."
    ; "+1E-2"
    ; "."
    ; "e3"
    ; "1e400"
    ; "nan"
    ; "inf"
    ; "1_0"
    ; "0x1p3"
    ; " 1"
    ];
  [%expect
    {|
    "12" -> 12
    "+007" -> 7
    "-0" -> 0
    "9007199254740991" -> 9007199254740991
    "9007199254740992" -> none
    "1_000" -> none
    "0x10" -> none
    "1." -> none
    "" -> none
    "1\n" -> none
    "1.5e3" -> 1500.
    ".5" -> 0.5
    "5." -> 5.
    "+1E-2" -> 0.01
    "." -> none
    "e3" -> none
    "1e400" -> none
    "nan" -> none
    "inf" -> none
    "1_0" -> none
    "0x1p3" -> none
    " 1" -> none
    |}]
;;
