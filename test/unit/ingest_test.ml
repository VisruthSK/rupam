open Rupam
open Rupam_native

let with_file write f =
  let path = Filename.temp_file "rupam-ingest" ".csv" in
  Fun.protect
    ~finally:(fun () -> Sys.remove path)
    (fun () ->
       Out_channel.with_open_bin path write;
       f path)
;;

let read path = Data_file.read ~missing:Input.default_missing path

let failure path =
  match read path with
  | (_ : Input.snapshot) -> "accepted"
  | exception Diagnostic.Error { message; _ } ->
    List.nth (String.split_on_char ':' message |> List.rev) 2
    |> Printf.sprintf "rejected on line %s"
;;

let rows oc n =
  for _ = 1 to n do
    Out_channel.output_string oc "12345,abcdefgh 12345678\n"
  done
;;

let%expect_test "a stray quote is reported on its line, wherever its window ends" =
  List.iter
    (fun (before, after) ->
       with_file
         (fun oc ->
            Out_channel.output_string oc "id,size\n";
            rows oc before;
            Out_channel.output_string oc "1,5\" pipe\n";
            rows oc after)
         (fun path -> print_endline (failure path)))
    [ 0, 10; 0, 6_000_000; 2_900_000, 3_000_000 ];
  [%expect
    {|
    rejected on line 2
    rejected on line 2
    rejected on line 2900002
    |}]
;;

let%expect_test "a quoted field longer than a window is one record" =
  with_file
    (fun oc ->
       Out_channel.output_string oc "id,text\n1,\"";
       rows oc 6_000_000;
       Out_channel.output_string oc "\"\n2,plain\n")
    (fun path ->
       List.iter
         (fun (c : Input.column) ->
            match c.typ with
            | Supported t -> print_endline (c.name ^ " " ^ Types.display t)
            | Unsupported t -> print_endline (c.name ^ " unsupported " ^ t))
         (read path).columns);
  [%expect
    {|
    id Int
    text String
    |}]
;;

let%expect_test "a snapshot is read once, and again only when the file changes" =
  with_file
    (fun oc -> Out_channel.output_string oc "a\n1\n")
    (fun path ->
       let snapshots = Snapshots.create () in
       let missing = Input.default_missing in
       let known () =
         match (Snapshots.established snapshots).read ~missing path with
         | (_ : Input.snapshot) -> true
         | exception Diagnostic.Error _ -> false
       in
       let first_known = known () in
       let first = (Snapshots.inputs snapshots).read ~missing path in
       let second = (Snapshots.inputs snapshots).read ~missing path in
       Printf.printf "%b %b %b\n" first_known (known ()) (first == second);
       Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc "a\n1\nx\n");
       let stale = known () in
       let third = (Snapshots.inputs snapshots).read ~missing path in
       Printf.printf "%b %b\n" stale (String.equal first.digest third.digest));
  [%expect
    {|
    false true true
    false false
    |}]
;;
