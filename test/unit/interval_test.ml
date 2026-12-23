open Rupam

let int_above closed v = Interval.above ~integral:true ~closed v
let int_below closed v = Interval.below ~integral:true ~closed v
let float_above closed v = Interval.above ~integral:false ~closed v
let float_below closed v = Interval.below ~integral:false ~closed v
let show t = print_endline (Interval.display t)

let%expect_test "integer bounds tighten to closed" =
  show (int_above false 17.0);
  show (int_above false 2.5);
  show (int_below false 4.0);
  show (Interval.meet (int_above true 18.0) (int_below true 65.0));
  [%expect
    {|
    [18, inf)
    [3, inf)
    (-inf, 3]
    [18, 65]
    |}]
;;

let%expect_test "subtraction from a constant" =
  let age = Interval.meet (int_above true 18.0) (int_below true 65.0) in
  show (Interval.sub (Interval.point ~integral:true 100.0) age);
  [%expect {| [35, 82] |}]
;;

let%expect_test "float sums of positives stay positive" =
  let positive = float_above false 0.0 in
  show (Interval.add positive positive);
  show (Interval.add positive (float_above true 0.0));
  show (Interval.add (float_above true 0.0) (float_above true 0.0));
  [%expect
    {|
    (0, inf)
    (0, inf)
    [0, inf)
    |}]
;;

let%expect_test "float products can underflow" =
  let positive = float_above false 0.0 in
  show (Interval.mul positive positive);
  show (Interval.mul (int_above false 0.0) (int_above false 0.0));
  [%expect
    {|
    [0, inf)
    [1, inf)
    |}]
;;

let%expect_test "multiplication by a negative flips the interval" =
  let unit = Interval.meet (float_above true 0.0) (float_below true 1.0) in
  show (Interval.mul unit (Interval.point ~integral:false (-2.0)));
  [%expect {| [-2, 0] |}]
;;

let%expect_test "absolute value" =
  let around_zero = Interval.meet (float_above true (-3.0)) (float_below true 2.0) in
  show (Interval.abs around_zero);
  show (Interval.abs (Interval.nonzero ~integral:false));
  show (Interval.abs (float_below false (-1.0)));
  [%expect
    {|
    [0, 3]
    (0, inf)
    (1, inf)
    |}]
;;

let%expect_test "nonzero removes a closed zero bound" =
  show (Interval.meet (float_above true 0.0) (Interval.nonzero ~integral:false));
  show (Interval.meet (int_above true 0.0) (Interval.nonzero ~integral:true));
  [%expect
    {|
    (0, inf)
    [1, inf)
    |}]
;;

let%expect_test "join keeps what both sides know" =
  let a = Interval.meet (int_above true 1.0) (int_below true 3.0) in
  let b = Interval.meet (int_above true 10.0) (int_below true 12.0) in
  show (Interval.join a b);
  show (Interval.join a (int_above true 5.0));
  [%expect
    {|
    [1, 12]
    [1, inf)
    |}]
;;

let%expect_test "subset and emptiness" =
  let unit = Interval.meet (float_above true 0.0) (float_below true 1.0) in
  Printf.printf
    "%b %b %b\n"
    (Interval.subset unit ~of_:(float_above true 0.0))
    (Interval.subset (float_above false 0.0) ~of_:unit)
    (Interval.is_empty (Interval.meet (float_above false 1.0) (float_below true 1.0)));
  [%expect {| true false true |}]
;;

let notation t = print_endline (Interval.notation t)

let%expect_test "residue classes combine through arithmetic" =
  let even = Interval.congruent ~modulus:2 ~residue:0
  and odd = Interval.congruent ~modulus:2 ~residue:1 in
  let three = Interval.point ~integral:true 3.0 in
  notation (Interval.add even odd);
  notation (Interval.add odd odd);
  notation (Interval.mul even (Interval.top ~integral:true));
  notation (Interval.mul three odd);
  notation
    (Interval.join
       (Interval.point ~integral:true 1.0)
       (Interval.point ~integral:true 7.0));
  notation (Interval.negate (Interval.congruent ~modulus:5 ~residue:2));
  [%expect
    {|
    % 2 == 1
    % 2 == 0
    % 2 == 0
    % 6 == 3
    1..7 and % 6 == 1
    % 5 == 3
    |}]
;;

let%expect_test "residue classes meet by the Chinese remainder theorem" =
  notation
    (Interval.meet
       (Interval.congruent ~modulus:2 ~residue:1)
       (Interval.congruent ~modulus:3 ~residue:2));
  print_endline
    (string_of_bool
       (Interval.is_empty
          (Interval.meet
             (Interval.congruent ~modulus:2 ~residue:0)
             (Interval.congruent ~modulus:4 ~residue:1))));
  notation (Interval.meet (Interval.congruent ~modulus:2 ~residue:1) (int_above true 4.0));
  notation
    (Interval.meet
       (Interval.congruent ~modulus:10 ~residue:3)
       (Interval.meet (int_above true 0.0) (int_below true 25.0)));
  [%expect
    {|
    % 6 == 5
    true
    5.. and % 2 == 1
    3..23 and % 10 == 3
    |}]
;;

let%expect_test "an odd value is nonzero and modulo follows its class" =
  let odd = Interval.congruent ~modulus:2 ~residue:1 in
  print_endline (string_of_bool (Interval.excludes_zero odd));
  notation
    (Interval.modulo
       (Interval.congruent ~modulus:6 ~residue:4)
       (Interval.point ~integral:true 3.0));
  notation
    (Interval.modulo (Interval.top ~integral:true) (Interval.point ~integral:true 4.0));
  notation
    (Interval.modulo (Interval.top ~integral:true) (Interval.point ~integral:true (-4.0)));
  [%expect
    {|
    true
    1..1
    0..3
    -3..0
    |}]
;;

let%expect_test "zero times an unbounded integer is zero" =
  let zero = Interval.point ~integral:true 0.0 in
  let any = Interval.top ~integral:true in
  show (Interval.mul zero any);
  show (Interval.mul any zero);
  show (Interval.mul (int_above true 0.0) (int_above true 3.0));
  [%expect
    {|
    [0, 0]
    [0, 0]
    [0, inf)
    |}]
;;

let%expect_test "wholeness survives rounding and arithmetic of whole values" =
  let whole = Interval.rounded ~low:Float.floor ~high:Float.ceil in
  let show t = print_endline (Interval.notation t) in
  let reading = Interval.meet (float_above false 0.5) (float_below true 9.5) in
  show (whole reading);
  show (Interval.add (whole reading) (Interval.point ~integral:false 2.0));
  show (Interval.add (whole reading) (Interval.point ~integral:false 0.5));
  show (Interval.join (whole reading) reading);
  show (Interval.negate Interval.whole_values);
  show (Interval.for_values ~integral:true (whole reading));
  print_endline (string_of_bool (Interval.subset reading ~of_:Interval.whole_values));
  [%expect
    {|
    0..10 and whole
    2..12 and whole
    0.5..10.5
    0..10
    whole
    0..10
    false
    |}]
;;
