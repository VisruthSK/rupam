open Sexplib0.Sexp_conv

type t = int [@@deriving sexp_of]

exception Overflow

let max = (1 lsl 53) - 1

let range =
  let grouped n =
    let digits = string_of_int n in
    let length = String.length digits in
    String.concat
      ""
      (List.init length (fun i ->
         let separator = if i > 0 && (length - i) mod 3 = 0 then "_" else "" in
         separator ^ String.make 1 digits.[i]))
  in
  Printf.sprintf "-%s to %s" (grouped max) (grouped max)
;;

let zero = 0
let one = 1
let within n = n >= -max && n <= max
let checked n = if within n then n else raise Overflow
let of_int = checked

let of_int64 n =
  if Int64.compare n (Int64.of_int (-max)) >= 0 && Int64.compare n (Int64.of_int max) <= 0
  then Some (Int64.to_int n)
  else None
;;

let of_string s =
  match Int64.of_string_opt s with
  | Some n -> of_int64 n
  | None -> None
;;

let of_float f =
  if Float.is_integer f && Float.abs f <= Float.of_int max
  then Some (Float.to_int f)
  else None
;;

let to_int n = n
let to_float = Float.of_int
let to_string = Int.to_string
let add x y = checked (x + y)
let sub x y = checked (x - y)

let mul x y =
  if x = 0 || y = 0
  then 0
  else if Int.abs x > max / Int.abs y
  then raise Overflow
  else x * y
;;

let neg x = -x
let abs = Int.abs

let modulo x y =
  let r = x mod y in
  if r <> 0 && r < 0 <> (y < 0) then r + y else r
;;

let sum xs =
  ignore (List.fold_left (fun magnitude x -> add magnitude (Int.abs x)) 0 xs : t);
  List.fold_left ( + ) 0 xs
;;

let compare = Int.compare
let equal = Int.equal
