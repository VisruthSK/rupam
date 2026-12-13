let two text at =
  let digit i = text.[at + i] >= '0' && text.[at + i] <= '9' in
  if digit 0 && digit 1 then Some (int_of_string (String.sub text at 2)) else None
;;

let of_iso text =
  let clock h m s =
    if h < 24 && m < 60 && s < 60 then Some ((h * 3600) + (m * 60) + s) else None
  in
  match String.length text with
  | 5 when text.[2] = ':' ->
    (match two text 0, two text 3 with
     | Some h, Some m -> clock h m 0
     | _ -> None)
  | 8 when text.[2] = ':' && text.[5] = ':' ->
    (match two text 0, two text 3, two text 6 with
     | Some h, Some m, Some s -> clock h m s
     | _ -> None)
  | _ -> None
;;

let hour seconds = seconds / 3600
let minute seconds = seconds / 60 mod 60
let second seconds = seconds mod 60

let to_iso seconds =
  Printf.sprintf "%02d:%02d:%02d" (hour seconds) (minute seconds) (second seconds)
;;
