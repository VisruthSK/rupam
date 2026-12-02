type candidates =
  { mutable int : bool
  ; mutable float : bool
  ; mutable bool : bool
  ; mutable date : bool
  ; mutable present : bool
  ; mutable missing : bool
  ; mutable nan : bool
  ; mutable infinite : int option
  }

let fresh () =
  { int = true
  ; float = true
  ; bool = true
  ; date = true
  ; present = false
  ; missing = false
  ; nan = false
  ; infinite = None
  }
;;

external get64 : Bytes.t -> int -> int64 = "%caml_bytes_get64u"

let int_bit = 1
let float_bit = 2
let bool_bit = 4
let date_bit = 8
let nan_bit = 16
let inf_bit = 32
let byte b i = Bytes.unsafe_get b i
let is_digit c = c >= '0' && c <= '9'

let word b p n s =
  String.length s = n
  &&
  let i = ref 0 in
  while !i < n && byte b (p + !i) = String.unsafe_get s !i do
    incr i
  done;
  !i = n
;;

let rec member b p n = function
  | [] -> false
  | token :: rest -> word b p n token || member b p n rest
;;

let largest = "9223372036854775807"

let fits b first =
  let i = ref 0 in
  while !i < 19 && byte b (first + !i) = String.unsafe_get largest !i do
    incr i
  done;
  !i = 19 || byte b (first + !i) < String.unsafe_get largest !i
;;

let nibbles = 0xF0F0F0F0F0F0F0F0L
let zeros = 0x3030303030303030L
let sixes = 0x0606060606060606L

let[@inline] eight_digits w =
  Int64.equal (Int64.logand w nibbles) zeros
  && Int64.equal (Int64.logand (Int64.add w sixes) nibbles) zeros
;;

let digits_end b i stop =
  let i = ref i in
  while !i + 8 <= stop && eight_digits (get64 b !i) do
    i := !i + 8
  done;
  while !i < stop && is_digit (byte b !i) do
    incr i
  done;
  !i
;;

let fraction_end b i stop =
  if i < stop && byte b i = '.'
  then (
    let j = digits_end b (i + 1) stop in
    if j > i + 1 then j else -1)
  else i
;;

let exponent_end b i stop =
  if i >= 0 && i < stop && (byte b i = 'e' || byte b i = 'E')
  then (
    let s =
      if i + 1 < stop && (byte b (i + 1) = '+' || byte b (i + 1) = '-')
      then i + 2
      else i + 1
    in
    let j = digits_end b s stop in
    if j > s then j else -1)
  else i
;;

let number b p n =
  let stop = p + n in
  let first = if byte b p = '-' then p + 1 else p in
  let whole = digits_end b first stop in
  let digits = whole - first in
  if digits = 0 || (digits > 1 && byte b first = '0')
  then 0
  else if whole = stop
  then if digits < 19 || (digits = 19 && fits b first) then int_bit lor float_bit else 0
  else if exponent_end b (fraction_end b whole stop) stop = stop
  then float_bit
  else 0
;;

let two b p = ((Char.code (byte b p) - 48) * 10) + Char.code (byte b (p + 1)) - 48

let date b p n =
  n = 10
  && byte b (p + 4) = '-'
  && byte b (p + 7) = '-'
  && is_digit (byte b p)
  && is_digit (byte b (p + 1))
  && is_digit (byte b (p + 2))
  && is_digit (byte b (p + 3))
  && is_digit (byte b (p + 5))
  && is_digit (byte b (p + 6))
  && is_digit (byte b (p + 8))
  && is_digit (byte b (p + 9))
  &&
  let year = (two b p * 100) + two b (p + 2)
  and month = two b (p + 5)
  and day = two b (p + 8) in
  let leap = (year mod 4 = 0 && year mod 100 <> 0) || year mod 400 = 0 in
  let days =
    match month with
    | 2 -> if leap then 29 else 28
    | 4 | 6 | 9 | 11 -> 30
    | _ -> 31
  in
  month >= 1 && month <= 12 && day >= 1 && day <= days
;;

let classify b p n =
  if n = 0
  then 0
  else (
    match byte b p with
    | '0' .. '9' -> number b p n lor if date b p n then date_bit else 0
    | '-' ->
      if word b p n "-inf" || word b p n "-Inf" || word b p n "-Infinity"
      then inf_bit
      else number b p n
    | 'T' | 't' ->
      if word b p n "TRUE" || word b p n "true" || word b p n "True" then bool_bit else 0
    | 'F' | 'f' ->
      if word b p n "FALSE" || word b p n "false" || word b p n "False"
      then bool_bit
      else 0
    | 'N' -> if word b p n "NaN" then nan_bit else 0
    | 'i' | 'I' ->
      if word b p n "inf" || word b p n "Inf" || word b p n "Infinity" then inf_bit else 0
    | _ -> 0)
;;

let valid_utf_8 b p n =
  let stop = p + n in
  let i = ref p in
  while !i + 8 <= stop && Int64.logand (get64 b !i) 0x8080808080808080L = 0L do
    i := !i + 8
  done;
  let ok = ref true in
  while !ok && !i < stop do
    if Char.code (byte b !i) < 0x80
    then incr i
    else (
      let d = Bytes.get_utf_8_uchar b !i in
      let length = Uchar.utf_decode_length d in
      if Uchar.utf_decode_is_valid d && !i + length <= stop
      then i := !i + length
      else ok := false)
  done;
  !ok
;;

let observe c b p n ~missing ~longest ~scan ~row =
  if n <= longest && member b p n missing
  then c.missing <- true
  else (
    c.present <- true;
    if c.int || c.float || c.bool || c.date
    then (
      let m = classify b p n in
      if m land nan_bit <> 0
      then (
        c.nan <- true;
        c.int <- false;
        c.bool <- false;
        c.date <- false)
      else if m land inf_bit <> 0
      then (
        if c.infinite = None then c.infinite <- Some (Talon.Scan.line scan row);
        c.int <- false;
        c.bool <- false;
        c.date <- false)
      else (
        if m land int_bit = 0 then c.int <- false;
        if m land float_bit = 0 then c.float <- false;
        if m land bool_bit = 0 then c.bool <- false;
        if m land date_bit = 0 then c.date <- false)))
;;

let merge c d =
  c.int <- c.int && d.int;
  c.float <- c.float && d.float;
  c.bool <- c.bool && d.bool;
  c.date <- c.date && d.date;
  c.present <- c.present || d.present;
  c.missing <- c.missing || d.missing;
  c.nan <- c.nan || d.nan;
  if c.infinite = None then c.infinite <- d.infinite
;;

let observe_rows batch ~missing ~longest ~width ~fail first =
  let state = Array.init width (fun _ -> fresh ()) in
  let rows = Talon.Scan.rows batch in
  if first < rows
  then (
    let b = Talon.Scan.bytes batch in
    let from = Talon.Scan.start batch first 0 in
    let upto =
      Talon.Scan.stop batch (rows - 1) (Talon.Scan.fields batch (rows - 1) - 1)
    in
    let utf_8 = valid_utf_8 b from (upto - from) in
    for r = first to rows - 1 do
      let fields = Talon.Scan.fields batch r in
      if fields <> width
      then
        fail
          (Talon.Scan.line batch r)
          (Printf.sprintf "expected %d fields, found %d" width fields);
      if not utf_8
      then
        for j = 0 to fields - 1 do
          if not (valid_utf_8 b (Talon.Scan.pos batch r j) (Talon.Scan.len batch r j))
          then
            fail
              (Talon.Scan.line batch r)
              (Printf.sprintf "field %d is not valid UTF-8" (j + 1))
        done;
      for j = 0 to fields - 1 do
        let c = state.(j) in
        if c.int || c.float || c.bool || c.date || not (c.present && c.missing)
        then (
          let first = Talon.Scan.start batch r j
          and last = Talon.Scan.stop batch r j in
          if Talon.Scan.quoted batch r j
          then
            observe
              c
              ~missing
              ~longest
              b
              (first + 1)
              (last - first - 2)
              ~scan:batch
              ~row:r
          else observe c ~missing ~longest b first (last - first) ~scan:batch ~row:r)
      done
    done);
  state
;;

let header batch ~fail =
  let given = Array.init (Talon.Scan.fields batch 0) (Talon.Scan.text batch 0) in
  Array.iteri
    (fun j name ->
       if name = "" then fail 1 (Printf.sprintf "column %d has an empty name" (j + 1));
       for k = 0 to j - 1 do
         if String.equal given.(k) name
         then fail 1 (Printf.sprintf "the column name %s appears twice" name)
       done)
    given;
  given
;;

external blit
  :  Blake3.buffer
  -> int
  -> Bytes.t
  -> int
  -> int
  -> unit
  = "rupam_ingest_blit"
[@@noalloc]

external word : Blake3.buffer -> int -> int64 = "%caml_bigstring_get64u"

let window_size = 64 lsl 20
let slice_size = 1 lsl 20
let longest_record = 1 lsl 30
let lows = 0x7F7F7F7F7F7F7F7FL
let quote_bytes = Int64.mul 0x0101010101010101L 34L
let newline_bytes = Int64.mul 0x0101010101010101L 10L

let[@inline] count word pattern =
  let x = Int64.logxor word pattern in
  let high =
    Int64.lognot (Int64.logor (Int64.logor (Int64.add (Int64.logand x lows) lows) x) lows)
  in
  Int64.to_int
    (Int64.shift_right_logical
       (Int64.mul (Int64.shift_right_logical high 7) 0x0101010101010101L)
       56)
;;

let census (w : Blake3.buffer) first last =
  let quotes = ref 0
  and newlines = ref 0
  and i = ref first in
  while !i + 8 <= last do
    let v = word w !i in
    quotes := !quotes + count v quote_bytes;
    newlines := !newlines + count v newline_bytes;
    i := !i + 8
  done;
  while !i < last do
    (match Bigarray.Array1.unsafe_get w !i with
     | 34 -> incr quotes
     | 10 -> incr newlines
     | _ -> ());
    incr i
  done;
  !quotes, !newlines
;;

let boundary (w : Blake3.buffer) first last ~quoted =
  let inside = ref quoted
  and i = ref first
  and found = ref (-1)
  and newlines = ref 0 in
  while !found < 0 && !i < last do
    (match Bigarray.Array1.unsafe_get w !i with
     | 34 -> inside := not !inside
     | 10 ->
       incr newlines;
       if not !inside then found := !i + 1
     | _ -> ());
    incr i
  done;
  (if !found < 0 then last else !found), !newlines
;;

let last_boundary (w : Blake3.buffer) first last ~quoted =
  let inside = ref quoted
  and i = ref (last - 1)
  and found = ref (-1) in
  while !found < 0 && !i >= first do
    (match Bigarray.Array1.unsafe_get w !i with
     | 34 -> inside := not !inside
     | 10 -> if not !inside then found := !i + 1
     | _ -> ());
    decr i
  done;
  !found
;;

let range (w : Blake3.buffer) first last =
  let position = ref first in
  fun bytes offset length ->
    let n = min length (last - !position) in
    blit w !position bytes offset n;
    position := !position + n;
    n
;;

let scan_error ~fail = function
  | Talon.Scan.Error { line; column; msg } ->
    fail line (Printf.sprintf "column %d: %s" column msg)
  | e -> raise e
;;

let scanners = Domain.DLS.new_key (fun () -> Hashtbl.create 2)

let scanner ~sep ~line read =
  let cached = Domain.DLS.get scanners in
  match Hashtbl.find_opt cached sep with
  | Some s ->
    Talon.Scan.reuse s ~line read;
    s
  | None ->
    let s = Talon.Scan.make ~line ~sep ~quote:'"' read in
    Hashtbl.replace cached sep s;
    s
;;

exception Unfinished

let examine w ~first ~last ~line ~sep ~fail =
  let available = range w first last in
  let s =
    Talon.Scan.make ~line ~sep ~quote:'"' (fun bytes offset length ->
      match available bytes offset length with
      | 0 -> raise Unfinished
      | n -> n)
  in
  let rec go () = if Talon.Scan.next s <> None then go () in
  match go () with
  | () | (exception Unfinished) -> ()
  | exception e -> scan_error ~fail e
;;

let fold_records w ~first ~last ~line ~sep ~width ~missing ~longest ~fail =
  let state = Array.init width (fun _ -> fresh ()) in
  let s = scanner ~sep ~line (range w first last) in
  let rec go () =
    match Talon.Scan.next s with
    | None -> ()
    | Some batch ->
      Array.iter2 merge state (observe_rows batch ~missing ~longest ~width ~fail 0);
      go ()
  in
  match go () with
  | () -> Ok state
  | exception e -> Error e
;;

let read ~missing ~path format : Input.snapshot =
  let longest = List.fold_left (fun m t -> max m (String.length t)) 0 missing in
  let sep =
    match (format : Input.format) with
    | Tsv -> '\t'
    | Csv | Parquet -> ','
  in
  let fail line message =
    Diagnostic.fail Unreadable_input (Printf.sprintf "%s:%d: %s" path line message)
  in
  let size = In_channel.with_open_bin path In_channel.length in
  let total_size = Int64.to_int size in
  let hasher = Blake3.hasher () in
  let create n =
    Bigarray.Array1.create Bigarray.int8_unsigned Bigarray.c_layout (max 1 n)
  in
  let available offset = min window_size (total_size - offset) in
  let sub w first length = Bigarray.Array1.sub w first length in
  Parallel.run ~size (fun parallel ->
    let each = Parallel.each parallel in
    let capacity = if total_size <= window_size then total_size else 2 * window_size in
    let current = ref (create capacity)
    and spare = ref (create capacity)
    and carry = ref 0
    and arrived = ref (available 0)
    and offset = ref 0
    and line = ref 1
    and names = ref None
    and state = ref [||]
    and examined = ref 0
    and finished = ref false in
    if !arrived > 0 then Blake3.read path 0 (sub !current 0 !arrived);
    while not !finished do
      let w = !current in
      let incoming = sub w !carry !arrived in
      let next_offset = !offset + !arrived in
      let eof = next_offset >= total_size
      and total = !carry + !arrived in
      let start =
        match !names with
        | Some _ -> 0
        | None ->
          let first, newlines = boundary w 0 total ~quoted:false in
          if first = total && not eof
          then -1
          else (
            let s = Talon.Scan.make ~sep ~quote:'"' (range w 0 first) in
            match Talon.Scan.next s with
            | None -> if eof then fail 1 "the file has no header" else -1
            | Some batch ->
              let given = header batch ~fail in
              names := Some given;
              state := Array.map (fun _ -> fresh ()) given;
              line := 1 + newlines;
              first
            | exception e -> scan_error ~fail e)
      in
      let slices =
        if start < 0 then 0 else (total - start + slice_size - 1) / slice_size
      in
      let censuses = Array.make slices (0, 0) in
      each (slices + 1) (fun k ->
        if k = slices
        then
          if eof
          then Blake3.feed_buffer hasher incoming !arrived
          else Blake3.feed_spans ~parallel:each hasher incoming !arrived
        else
          censuses.(k)
          <- census
               w
               (start + (k * slice_size))
               (min total (start + ((k + 1) * slice_size))));
      let quoted = Array.make (slices + 1) false
      and lines = Array.make (slices + 1) !line in
      Array.iteri
        (fun k (q, n) ->
           quoted.(k + 1) <- quoted.(k) <> (q land 1 = 1);
           lines.(k + 1) <- lines.(k) + n)
        censuses;
      let finish =
        if start < 0
        then -1
        else if eof
        then total
        else last_boundary w start total ~quoted:quoted.(slices)
      in
      let keep = if finish < 0 || finish <= start then max start 0 else finish in
      let rest = total - keep in
      let more = available next_offset in
      if Bigarray.Array1.dim !spare < rest + more then spare := create (rest + window_size);
      let target = !spare in
      Bigarray.Array1.blit (sub w keep rest) (sub target 0 rest);
      if finish < 0 || finish <= start
      then
        if eof
        then finished := true
        else (
          let pending = max start 0 in
          if total - pending >= 2 * !examined
          then (
            examined := total - pending;
            examine w ~first:pending ~last:total ~line:!line ~sep ~fail);
          if total >= longest_record then fail !line "a record is longer than 1 GiB";
          if more > 0 then Blake3.read path next_offset (sub target rest more))
      else (
        examined := 0;
        let width = Array.length !state in
        let results = Array.make slices (Ok [||]) in
        each (slices + 1) (fun k ->
          if k = slices
          then (if more > 0 then Blake3.read path next_offset (sub target rest more))
          else (
            let first, newlines =
              if k = 0
              then start, 0
              else boundary w (start + (k * slice_size)) finish ~quoted:quoted.(k)
            in
            let last =
              if k = slices - 1
              then finish
              else
                fst
                  (boundary
                     w
                     (start + ((k + 1) * slice_size))
                     finish
                     ~quoted:quoted.(k + 1))
            in
            if first < last
            then
              results.(k)
              <- fold_records
                   w
                   ~first
                   ~last
                   ~line:(lines.(k) + newlines)
                   ~sep
                   ~width
                   ~missing
                   ~longest
                   ~fail));
        Array.iter
          (function
            | Ok part -> if Array.length part = width then Array.iter2 merge !state part
            | Error e -> scan_error ~fail e)
          results;
        line := lines.(slices) - snd (census w finish total);
        if eof then finished := true);
      spare := w;
      current := target;
      carry := rest;
      offset := next_offset;
      arrived := more
    done;
    let names =
      match !names with
      | Some names -> names
      | None -> fail 1 "the file has no header"
    in
    let columns =
      Array.to_list
        (Array.mapi
           (fun j name ->
              let c = !state.(j) in
              let typ : Types.t =
                if not c.present
                then String
                else if c.int
                then Int
                else if c.float
                then (
                  Option.iter
                    (fun line ->
                       fail line (Printf.sprintf "column %s holds an infinite value" name))
                    c.infinite;
                  Float)
                else if c.bool
                then Bool
                else if c.date
                then Date
                else String
              in
              let nullable = c.missing || (typ = Float && c.nan) in
              ({ name; typ = Supported typ; nullable } : Input.column))
           names)
    in
    ({ digest = Blake3.digest hasher; columns } : Input.snapshot))
;;
