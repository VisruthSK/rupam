let%expect_test "ties round to the even digit on every platform" =
  List.iter
    (fun x ->
       print_endline (Rupam.Display.digits 4 x ^ " " ^ Rupam.Display.rounded ~digits:2 x))
    [ 1.0625; -1.0625; 10.625; 1.0635; 9.9995; 99995.0; 106250.0; 0.125; 0.375; -0.001 ];
  [%expect
    {|
    1.062 1.06
    -1.062 -1.06
    10.62 10.62
    1.063 1.06
    9.999 10.00
    100000.0 99995.00
    106200.0 106250.00
    0.125 0.12
    0.375 0.38
    -0.001 -0.00
    |}]
;;
