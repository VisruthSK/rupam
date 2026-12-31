module R = R_syntax

let literal e =
  match R.unlocated e with
  | R.Number s -> Float.of_string_opt s
  | R.Negate x ->
    (match R.unlocated x with
     | R.Number s -> Option.map Float.neg (Float.of_string_opt s)
     | _ -> None)
  | _ -> None
;;

let number x =
  if x < 0. then R.Negate (R.Number (R.number (-.x))) else R.Number (R.number x)
;;

let plus a b =
  match literal a, literal b with
  | Some x, Some y -> number (x +. y)
  | _, Some 0. -> a
  | Some 0., _ -> b
  | _, Some y when y < 0. -> R.Binary (Subtract, a, number (-.y))
  | _ -> R.Binary (Add, a, b)
;;

let minus a b =
  match literal b with
  | Some y -> plus a (number (-.y))
  | None -> R.Binary (Subtract, a, b)
;;

let count n =
  match literal n with
  | Some c when c >= 0. -> R.call "seq_len" [ n ]
  | Some _ -> R.call "integer" []
  | None -> R.call "seq_len" [ R.call "max" [ n; R.Number "0" ] ]
;;

let positions first n =
  match literal first with
  | Some 1. -> count n
  | _ -> plus (count n) (minus first (R.Number "1"))
;;

let width first last = plus (minus last first) (R.Number "1")

let range first last =
  match literal first, literal last with
  | Some a, Some b when a <= b -> R.call "as.numeric" [ R.Binary (Range, first, last) ]
  | Some _, Some _ -> R.call "double" []
  | Some 1., None -> R.call "as.numeric" [ count last ]
  | _ -> positions first (width first last)
;;
