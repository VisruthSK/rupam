type t = int option

let none = None
let fresh () = Some (Solve.stamp ())
let same = Option.equal Int.equal
