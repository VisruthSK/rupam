let of_ymd date =
  Option.map (fun t -> fst (Ptime.Span.to_d_ps (Ptime.to_span t))) (Ptime.of_date date)
;;

let ymd days =
  Ptime.to_date (Option.get (Ptime.of_span (Ptime.Span.of_d_ps (days, 0L) |> Option.get)))
;;

let to_iso days =
  let y, m, d = ymd days in
  Printf.sprintf "%04d-%02d-%02d" y m d
;;

let add_months days n =
  let y, m, d = ymd days in
  let total = (y * 12) + (m - 1) + n in
  let y = Int.div total 12 - if total mod 12 < 0 then 1 else 0 in
  let m = (((total mod 12) + 12) mod 12) + 1 in
  let rec clamp d =
    match of_ymd (y, m, d) with
    | Some v -> v
    | None -> clamp (d - 1)
  in
  clamp d
;;

let weekday days = ((((days + 3) mod 7) + 7) mod 7) + 1

let year_day days =
  let y, _, _ = ymd days in
  days - Option.get (of_ymd (y, 1, 1)) + 1
;;
