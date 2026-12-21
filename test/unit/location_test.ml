let%expect_test "relative paths compare whole components and volumes" =
  List.iter
    (fun (root, path) -> print_endline (Rupam.Location.relative ~root path))
    [ "/a/project/sub", "/a/projects/input"
    ; "/a/project", "/a/project/data/input"
    ; "C:/a/project", "c:/a/shared/input"
    ; "C:/project", "D:/data/../input"
    ; "//host/share/project", "//host/share/input"
    ; "//host/share/project", "//host/other/input"
    ];
  [%expect
    {|
    ../../projects/input
    data/input
    ../shared/input
    D:/input
    ../input
    //host/other/input
    |}]
;;
