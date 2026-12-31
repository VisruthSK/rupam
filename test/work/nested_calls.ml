open Rupam

let ranges_derived source =
  Work.reset ();
  let env =
    Elaborate.environment
      ~inputs:Rupam_native.Native.inputs
      ~directory:"."
      ~strict:true
      ()
  in
  ignore (Elaborate.program env (Frontend.read source));
  List.assoc Work_event.Ranges_derived (Work.counts ())
;;

let nested name depth =
  let calls = String.concat "" (List.init depth (fun _ -> name ^ "(")) in
  Printf.sprintf
    "size(v) := if (v < 0) -v else v\nt := Table([{x = -1.5}]) |> mutate(y := %sx%s)"
    calls
    (String.make depth ')')
;;

let () =
  List.iter
    (fun name ->
       let half = ranges_derived (nested name 50)
       and whole = ranges_derived (nested name 100) in
       if half = 0 || whole > 5 * half
       then
         failwith
           (Printf.sprintf
              "%s: 50 nested calls derive %d ranges and 100 derive %d"
              name
              half
              whole))
    [ "abs"; "size" ]
;;
