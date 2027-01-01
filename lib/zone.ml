type change =
  { at : int
  ; before : int
  ; after : int
  }

type moment =
  { month : int
  ; week : int
  ; weekday : int
  ; seconds : int
  }

type rule =
  | Fixed of int
  | Yearly of
      { standard : int
      ; summer : int
      ; start : moment
      ; finish : moment
      }

type t =
  { name : string
  ; first : int
  ; changes : change array
  ; rule : rule
  }

type reading =
  | Once of int
  | Repeated of
      { earlier : int
      ; later : int
      }
  | Skipped of { forward : int }

let name zone = zone.name
let hour = 3_600
let day = 24 * hour

let rule_of_text text =
  let fail () = invalid_arg ("time zone rule " ^ text) in
  let position = ref 0 in
  let peek () = if !position < String.length text then Some text.[!position] else None in
  let accept c =
    let found = peek () = Some c in
    if found then incr position;
    found
  in
  let expect c = if not (accept c) then fail () in
  let take allowed =
    let start = !position in
    while Option.fold ~none:false ~some:allowed (peek ()) do
      incr position
    done;
    if !position = start then fail ();
    String.sub text start (!position - start)
  in
  let number () =
    int_of_string
      (take (function
         | '0' .. '9' -> true
         | _ -> false))
  in
  let skip_name () =
    if accept '<'
    then (
      ignore (take (( <> ) '>'));
      expect '>')
    else
      ignore
        (take (function
           | 'A' .. 'Z' | 'a' .. 'z' -> true
           | _ -> false))
  in
  let time () =
    let sign = if accept '-' then -1 else 1 in
    ignore (accept '+');
    let hours = number () in
    let minutes = if accept ':' then number () else 0 in
    let seconds = if accept ':' then number () else 0 in
    sign * ((hours * hour) + (minutes * 60) + seconds)
  in
  let moment () =
    expect ',';
    expect 'M';
    let month = number () in
    expect '.';
    let week = number () in
    expect '.';
    let weekday = number () in
    let seconds = if accept '/' then time () else 2 * hour in
    { month; week; weekday; seconds }
  in
  skip_name ();
  let standard = -time () in
  let rule =
    match peek () with
    | None -> Fixed standard
    | Some _ ->
      skip_name ();
      let summer = if peek () = Some ',' then standard + hour else -time () in
      let start = moment () in
      let finish = moment () in
      Yearly { standard; summer; start; finish }
  in
  if peek () <> None then fail ();
  rule
;;

let of_file name file =
  let version_1_header = 44 in
  let count header field =
    Int32.to_int (String.get_int32_be file (header + 20 + (4 * field)))
  in
  let size header time =
    let field = count header in
    (field 3 * (time + 1))
    + (field 4 * 6)
    + field 5
    + (field 2 * (time + 4))
    + field 1
    + field 0
  in
  if String.sub file 0 4 <> "TZif" || file.[4] < '2'
  then invalid_arg ("time zone file " ^ name);
  let header = version_1_header + size 0 4 in
  let times = header + version_1_header in
  let length = count header 3 in
  let kinds = times + (8 * length) in
  let types = kinds + length in
  let offset kind = Int32.to_int (String.get_int32_be file (types + (6 * kind))) in
  let after i = offset (Char.code file.[kinds + i]) in
  let first = offset 0 in
  let changes =
    Array.init length (fun i ->
      { at = Int64.to_int (String.get_int64_be file (times + (8 * i)))
      ; before = (if i = 0 then first else after (i - 1))
      ; after = after i
      })
  in
  let footer = times + size header 8 + 1 in
  let rule = rule_of_text (String.sub file footer (String.length file - footer - 1)) in
  { name; first; changes; rule }
;;

let of_name name = Option.map (of_file name) (Tzdata.read name)
let epoch_day date = Option.get (Calendar.of_ymd date)
let last_day = epoch_day (9999, 12, 31)

let day_of year { month; week; weekday; _ } =
  let first = epoch_day (year, month, 1) in
  let ahead = (weekday - Calendar.weekday first + 14) mod 7 in
  let found = first + ahead + (7 * (week - 1)) in
  let _, same, _ = if found > last_day then year, 13, 1 else Calendar.ymd found in
  if same = month then found else found - 7
;;

let yearly rule ~from ~until =
  match rule with
  | Fixed _ -> []
  | Yearly { standard; summer; start; finish } ->
    let year seconds =
      let days = if seconds >= 0 then seconds / day else (seconds - day + 1) / day in
      let year, _, _ = Calendar.ymd (min days last_day) in
      year
    in
    let first = year from - 1 in
    let last = min 9999 (year until + 1) in
    let change year moment ~before ~after =
      { at = (day_of year moment * day) + moment.seconds - before; before; after }
    in
    List.init
      (last - first + 1)
      (fun i ->
         [ change (first + i) start ~before:standard ~after:summer
         ; change (first + i) finish ~before:summer ~after:standard
         ])
    |> List.concat
    |> List.sort (fun a b -> Int.compare a.at b.at)
;;

let last_listed zone =
  let length = Array.length zone.changes in
  if length = 0 then min_int else zone.changes.(length - 1).at
;;

let by_rule rule instant =
  match rule with
  | Fixed offset -> offset
  | Yearly { standard; _ } ->
    List.fold_left
      (fun found change -> if change.at <= instant then change.after else found)
      standard
      (yearly rule ~from:instant ~until:instant)
;;

let offset zone instant =
  if instant >= last_listed zone
  then by_rule zone.rule instant
  else
    Array.fold_left
      (fun found change -> if change.at <= instant then change.after else found)
      zone.first
      zone.changes
;;

let changes_between zone ~from ~until =
  let inside change = from <= change.at && change.at <= until in
  let last = last_listed zone in
  let listed = List.filter inside (Array.to_list zone.changes) in
  if until <= last
  then listed
  else
    listed
    @ List.filter
        (fun change -> inside change && change.at > last)
        (yearly zone.rule ~from ~until)
;;

let instants zone reading =
  let widest = 26 * hour in
  let from = reading - widest in
  let changes = changes_between zone ~from ~until:(reading + widest) in
  let shown =
    offset zone from :: List.map (fun change -> change.after) changes
    |> List.sort_uniq Int.compare
    |> List.filter_map (fun ahead ->
      let instant = reading - ahead in
      if offset zone instant = ahead then Some instant else None)
    |> List.sort Int.compare
  in
  match shown with
  | [ instant ] -> Once instant
  | earlier :: rest -> Repeated { earlier; later = List.fold_left max earlier rest }
  | [] ->
    let gap =
      List.find
        (fun { at; before; after } -> at + before <= reading && reading < at + after)
        changes
    in
    Skipped { forward = reading - gap.before }
;;
