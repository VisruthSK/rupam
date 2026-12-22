let of_ymd date =
  Option.map (fun t -> fst (Ptime.Span.to_d_ps (Ptime.to_span t))) (Ptime.of_date date)
;;

let first_year = 1
let last_year = 9999
let first = Option.get (of_ymd (first_year, 1, 1))
let last = Option.get (of_ymd (last_year, 12, 31))
let in_range days = first <= days && days <= last
let range = "0001-01-01 to 9999-12-31"
let out_of_range () = Diagnostic.fail Dialect_capability ("Dates are limited to " ^ range)
let checked days = if in_range days then days else out_of_range ()

let ymd days =
  Ptime.Span.of_d_ps (checked days, 0L)
  |> Fun.flip Option.bind Ptime.of_span
  |> Option.get
  |> Ptime.to_date
;;

let to_iso days =
  let y, m, d = ymd days in
  Printf.sprintf "%04d-%02d-%02d" y m d
;;

let add_months days n =
  let y, m, d = ymd days in
  let total = (y * 12) + (m - 1) + n in
  if total < first_year * 12 || total >= (last_year + 1) * 12 then out_of_range ();
  let y = total / 12 in
  let m = (total mod 12) + 1 in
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
