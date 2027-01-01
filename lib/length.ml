module Stamps = Map.Make (Int)

type t =
  { whole : int
  ; lengths : int Stamps.t
  }

type known = t Stamps.t

let nothing = Stamps.empty
let find known (stamp : int) = Stamps.find_opt stamp known
let add stamp found known = Stamps.add stamp found known
let forget stamp known = Stamps.remove stamp known
let exactly whole = { whole; lengths = Stamps.empty }
let of_vector stamp = { whole = 0; lengths = Stamps.singleton stamp 1 }

let sum a b =
  let together _ m n = if m + n = 0 then None else Some (m + n) in
  { whole = a.whole + b.whole; lengths = Stamps.union together a.lengths b.lengths }
;;

let times n t =
  if n = 0
  then exactly 0
  else { whole = n * t.whole; lengths = Stamps.map (fun m -> n * m) t.lengths }
;;

let difference a b = sum a (times (-1) b)
let mentions t stamp = Stamps.mem stamp t.lengths
let number t = if Stamps.is_empty t.lengths then Some t.whole else None
let equal a b = a.whole = b.whole && Stamps.equal Int.equal a.lengths b.lengths

let between first last =
  let items = sum (difference last first) (exactly 1) in
  match number items with
  | Some n -> Some (exactly (max 0 n))
  | None ->
    if items.whole >= 0 && Stamps.for_all (fun _ n -> n > 0) items.lengths
    then Some items
    else None
;;
