type t = int option

let none = None
let fresh () = Some (Solve.stamp ())
let same = Option.equal Int.equal

type change =
  | Kept
  | Chosen
  | Reordered
  | Collapsed
  | Combined
  | Generated

let after change rows =
  match change with
  | Kept -> rows
  | Chosen | Reordered | Collapsed | Combined | Generated -> fresh ()
;;
