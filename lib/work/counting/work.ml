let tally = List.map (fun event -> event, Atomic.make 0) Work_event.all
let add event n = ignore (Atomic.fetch_and_add (List.assq event tally) n)
let record event = add event 1
let counts () = List.map (fun (event, cell) -> event, Atomic.get cell) tally
let reset () = List.iter (fun (_, cell) -> Atomic.set cell 0) tally
