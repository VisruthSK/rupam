open Rupam

let zone = ref (Option.get (Zone.of_name "UTC"))

let answer line =
  match String.split_on_char ' ' line with
  | [ "zone"; name ] -> zone := Option.get (Zone.of_name name)
  | [ "offset"; instant ] ->
    Printf.printf "%d\n" (Zone.offset !zone (int_of_string instant))
  | [ "local"; reading ] ->
    (match Zone.instants !zone (int_of_string reading) with
     | Once at -> Printf.printf "once %d\n" at
     | Repeated { earlier; later } -> Printf.printf "repeated %d %d\n" earlier later
     | Skipped { forward } -> Printf.printf "skipped %d\n" forward)
  | _ -> invalid_arg line
;;

let () = In_channel.fold_lines (fun () line -> answer line) () stdin
