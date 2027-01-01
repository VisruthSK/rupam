let record ~from ~to_ ~open_from ~open_to =
  [ "from", from; "to", to_; "open_from", open_from; "open_to", open_to ]
;;

let fields ~edge ~is_open =
  record ~from:edge ~to_:edge ~open_from:is_open ~open_to:is_open
;;

let named names = names = List.map fst (fields ~edge:() ~is_open:())

let written (r : Syntax.interval) (x : Syntax.expr) =
  let is_open (edge : Syntax.edge) = { x with form = Literal (Bool (not edge.closed)) } in
  { x with
    form =
      Record
        (record
           ~from:r.first
           ~to_:r.last
           ~open_from:(is_open r.first_edge)
           ~open_to:(is_open r.last_edge))
  }
;;
