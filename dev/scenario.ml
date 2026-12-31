open Rupam
open Rupam_native

type t =
  | First_result
  | Viewer_sort
  | Script

let all = [ "first-result", First_result; "viewer-sort", Viewer_sort; "script", Script ]
let sorted = "trips |> arrange(desc(total_amount))"

let session ?target path =
  let s = Session.create ~project:Project.standalone ~directory:(Filename.dirname path) in
  Option.iter (fun target -> Session.set_target s target ~origin:"benchmark") target;
  s
;;

let loaded ?target path f =
  let s = session ?target path in
  Fun.protect
    ~finally:(fun () -> Session.close s)
    (fun () ->
       Session.load s path;
       f s)
;;

let trips s = Session.result s (Session.table s "trips")
let first_page r = ignore (Session.page r ~offset:0 ~limit:40)

let sort s =
  let draft = Session.open_draft s in
  Fun.protect
    ~finally:(fun () -> Session.close_draft draft)
    (fun () ->
       let r = Session.preview_draft draft sorted in
       first_page r;
       Session.release_draft r)
;;

let run scenario ~target path =
  match scenario with
  | First_result -> loaded ~target path (fun s -> first_page (trips s))
  | Viewer_sort -> loaded ~target path sort
  | Script ->
    Runtime.run
      (Runtime.resolve Project.standalone target.language)
      target.language
      (In_channel.with_open_text path In_channel.input_all)
;;

let summarized typ =
  match Ground.scalar typ with
  | Int | Float | Bool | String | Path | Variant _ -> true
  | Date
  | Time
  | Regex
  | Duration
  | Period
  | Tuple _
  | Record _
  | Table _
  | Enum _
  | Newtype _
  | Arrow _
  | Nested _
  | Parameter _ -> false
;;

let counted (label, f) =
  Work.reset ();
  f ();
  `Assoc
    [ "step", `String label
    ; ( "counts"
      , `Assoc (List.map (fun (e, n) -> Work_event.name e, `Int n) (Work.counts ())) )
    ]
;;

let work ~target ~data ~scaled =
  let checked = counted ("check the scaled program", fun () -> loaded scaled ignore) in
  let s = session ~target data in
  Fun.protect
    ~finally:(fun () -> Session.close s)
    (fun () ->
       let submit source () = ignore (Session.submit s (Frontend.read source)) in
       let summaries () =
         let r = trips s in
         List.iter
           (fun (name, typ) ->
              if summarized typ then ignore (Session.column_summary r name))
           (Session.table_of_result r).schema
       in
       let last () =
         let r = trips s in
         ignore (Session.page r ~offset:(max 0 (Session.total r - 40)) ~limit:40)
       in
       `Assoc
         [ ( "work"
           , `List
               (checked
                :: List.map
                     counted
                     [ ("load trips", fun () -> Session.load s data)
                     ; "show trips", submit "trips"
                     ; "show trips again", submit "trips"
                     ; ( "bind a filter"
                       , submit "long_trips := trips |> filter(trip_distance > 10.0)" )
                     ; ("first page", fun () -> first_page (trips s))
                     ; "last page", last
                     ; "summarize every column", summaries
                     ; ("sort in the viewer", fun () -> sort s)
                     ]) )
         ])
;;
