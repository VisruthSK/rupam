external blit
  :  Blake3.buffer
  -> int
  -> Bytes.t
  -> int
  -> int
  -> unit
  = "rupam_ingest_blit"
[@@noalloc]

let window_size = 64 lsl 20
let part_size = 16 lsl 20
let slice_size = 1 lsl 20
let headroom_size = 1 lsl 20
let page_size = 4096
let longest_record = 1 lsl 30
let uncached_size = 1 lsl 32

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

type failure = { report : 'a. int -> string -> 'a }

let scan_error ~failure = function
  | Talon.Scan.Error { line; column; msg } ->
    failure.report line (Printf.sprintf "column %d: %s" column msg)
  | e -> raise e
;;

let tokenizer ~sep ~line read = Talon.Scan.make ~line ~sep ~quote:'"' read

let header batch ~failure =
  let given = Array.init (Talon.Scan.fields batch 0) (Talon.Scan.text batch 0) in
  Array.iteri
    (fun j name ->
       if name = ""
       then failure.report 1 (Printf.sprintf "column %d has an empty name" (j + 1));
       for k = 0 to j - 1 do
         if String.equal given.(k) name
         then failure.report 1 (Printf.sprintf "the column name %s appears twice" name)
       done)
    given;
  given
;;

exception Unfinished

let examine w ~first ~last ~line ~sep ~failure =
  let available = range w first last in
  let s =
    tokenizer ~sep ~line (fun bytes offset length ->
      match available bytes offset length with
      | 0 -> raise Unfinished
      | n -> n)
  in
  let rec go () = if Talon.Scan.next s <> None then go () in
  match go () with
  | () | (exception Unfinished) -> ()
  | exception e -> scan_error ~failure e
;;

let check_rows batch ~width ~failure =
  for r = 0 to Talon.Scan.rows batch - 1 do
    let fields = Talon.Scan.fields batch r in
    if fields <> width
    then
      failure.report
        (Talon.Scan.line batch r)
        (Printf.sprintf "expected %d fields, found %d" width fields);
    for j = 0 to fields - 1 do
      if
        not
          (String.is_valid_utf_8
             (Bytes.sub_string
                (Talon.Scan.bytes batch)
                (Talon.Scan.start batch r j)
                (Talon.Scan.stop batch r j - Talon.Scan.start batch r j)))
      then
        failure.report
          (Talon.Scan.line batch r)
          (Printf.sprintf "field %d is not valid UTF-8" (j + 1))
    done
  done
;;

let locate w ~first ~last ~line ~sep ~width ~failure =
  let s = tokenizer ~sep ~line (range w first last) in
  let rec go () =
    match Talon.Scan.next s with
    | None -> failwith "The CSV reader rejected records its tokenizer accepts"
    | Some batch ->
      check_rows batch ~width ~failure;
      go ()
  in
  go ()
;;

let fold_records w ~first ~last ~line ~sep ~width ~tokens ~failure =
  match Tabular.fold w ~first ~last ~line ~sep ~width ~tokens with
  | Some columns -> Ok columns
  | None ->
    (match locate w ~first ~last ~line ~sep ~width ~failure with
     | impossible -> impossible
     | exception e -> Error e)
;;

type frame =
  { data : Blake3.buffer
  ; headroom : int
  }

let frame ~headroom ~window = { data = Blake3.aligned (headroom + window); headroom }
let pages n = (n + page_size - 1) / page_size * page_size

type input =
  { path : string
  ; size : int
  ; direct : bool
  ; parallel : Parallel.t
  }

let available input offset = min window_size (input.size - offset)
let parts length = (length + part_size - 1) / part_size

let read_part input frame ~offset ~length part =
  let first = part * part_size in
  let n = min part_size (length - first) in
  Blake3.read
    ~direct:input.direct
    input.path
    (offset + first)
    (Bigarray.Array1.sub frame.data (frame.headroom + first) n)
;;

let hash input hasher incoming length ~eof =
  let whole = (if eof then max 0 (length - 1) else length) / Blake3.span * Blake3.span in
  Blake3.feed_spans ~parallel:(Parallel.each input.parallel) hasher incoming whole;
  if whole < length
  then
    Blake3.feed_buffer
      hasher
      (Bigarray.Array1.sub incoming whole (length - whole))
      (length - whole)
;;

type progress =
  { names : string array
  ; columns : Tabular.columns
  ; line : int
  }

type start =
  | Waiting
  | Records of progress * int

let begin_records w ~total ~eof ~sep ~failure =
  let first, newlines = boundary w 0 total ~quoted:false in
  if first = total && not eof
  then Waiting
  else (
    match Talon.Scan.next (tokenizer ~sep ~line:0 (range w 0 first)) with
    | None -> if eof then failure.report 1 "the file has no header" else Waiting
    | Some batch ->
      let names = header batch ~failure in
      Records
        ( { names; columns = Tabular.columns (Array.length names); line = 1 + newlines }
        , first )
    | exception e -> scan_error ~failure e)
;;

type census =
  { quoted : bool array
  ; lines : int array
  }

let slice_first start k = start + (k * slice_size)

let count_slices input w ~start ~total ~line ~also =
  let slices = (total - start + slice_size - 1) / slice_size in
  let counts = Array.make slices { Tabular.newlines = 0; odd_quotes = false } in
  Parallel.each input.parallel (slices + 1) (fun k ->
    if k = 0
    then also ()
    else
      counts.(k - 1)
      <- Tabular.census w (slice_first start (k - 1)) (min total (slice_first start k)));
  let quoted = Array.make (slices + 1) false
  and lines = Array.make (slices + 1) line in
  Array.iteri
    (fun k ({ newlines; odd_quotes } : Tabular.census) ->
       quoted.(k + 1) <- quoted.(k) <> odd_quotes;
       lines.(k + 1) <- lines.(k) + newlines)
    counts;
  { quoted; lines }
;;

let classify_slices input w progress census ~start ~finish ~sep ~tokens ~failure ~reads =
  let slices = Array.length census.quoted - 1 in
  let width = Array.length progress.names in
  let results = Array.make slices (Ok (Tabular.columns width)) in
  let reading = Array.length reads in
  let record_start k =
    if k = 0
    then start, 0
    else if k = slices
    then finish, 0
    else boundary w (min finish (slice_first start k)) finish ~quoted:census.quoted.(k)
  in
  Parallel.each input.parallel (reading + slices) (fun task ->
    if task < reading
    then reads.(task) ()
    else (
      let k = task - reading in
      let first, newlines = record_start k in
      let last, _ = record_start (k + 1) in
      if first < last
      then
        results.(k)
        <- fold_records
             w
             ~first
             ~last
             ~line:(census.lines.(k) + newlines)
             ~sep
             ~width
             ~tokens
             ~failure));
  Array.iter
    (function
      | Ok part -> Tabular.merge ~into:progress.columns part
      | Error e -> scan_error ~failure e)
    results
;;

let read ~missing ~path format : Input.snapshot =
  let tokens = Tabular.tokens missing in
  let sep =
    match (format : Input.format) with
    | Tsv -> '\t'
    | Csv | Parquet -> ','
  in
  let failure =
    { report =
        (fun line message ->
          Diagnostic.fail Unreadable_input (Printf.sprintf "%s:%d: %s" path line message))
    }
  in
  let length = In_channel.with_open_bin path In_channel.length in
  let size = Int64.to_int length in
  let hasher = Blake3.hasher () in
  Parallel.run ~size:length (fun parallel ->
    let input = { path; size; direct = size >= uncached_size; parallel } in
    let read_window frame offset =
      let length = available input offset in
      Array.init (parts length) (fun part () ->
        read_part input frame ~offset ~length part)
    in
    let rec go current spare ~carry ~offset ~examined progress =
      let arrived = available input offset in
      let total = carry + arrived in
      let next = offset + arrived in
      let eof = next >= size in
      let w = Bigarray.Array1.sub current.data (current.headroom - carry) total in
      let incoming = Bigarray.Array1.sub w carry arrived in
      let start, line, progress =
        match progress with
        | Some p -> 0, p.line, Some p
        | None ->
          (match begin_records w ~total ~eof ~sep ~failure with
           | Records (p, first) -> first, p.line, Some p
           | Waiting -> total, 1, None)
      in
      let census =
        count_slices input w ~start ~total ~line ~also:(fun () ->
          hash input hasher incoming arrived ~eof)
      in
      let finish =
        match progress with
        | Some _ when eof -> total
        | Some _ ->
          max
            start
            (last_boundary
               w
               start
               total
               ~quoted:census.quoted.(Array.length census.quoted - 1))
        | None -> 0
      in
      let rest = total - finish in
      let spare =
        if rest <= spare.headroom
        then spare
        else frame ~headroom:(pages (2 * rest)) ~window:(min window_size size)
      in
      Bigarray.Array1.blit
        (Bigarray.Array1.sub w finish rest)
        (Bigarray.Array1.sub spare.data (spare.headroom - rest) rest);
      let reads = if eof then [||] else read_window spare next in
      let progress, examined =
        match progress with
        | Some p when finish > start ->
          classify_slices input w p census ~start ~finish ~sep ~tokens ~failure ~reads;
          let after = (Tabular.census w finish total).newlines in
          let lines = census.lines.(Array.length census.lines - 1) in
          Some { p with line = lines - after }, 0
        | unfinished ->
          let long = rest >= 2 * max examined slice_size in
          if long && not eof then examine w ~first:finish ~last:total ~line ~sep ~failure;
          if rest >= longest_record
          then failure.report line "a record is longer than 1 GiB";
          Parallel.each parallel (Array.length reads) (fun k -> reads.(k) ());
          unfinished, if long then rest else examined
      in
      if eof
      then progress
      else go spare current ~carry:rest ~offset:next ~examined progress
    in
    let window = min window_size size in
    let fresh () = frame ~headroom:headroom_size ~window in
    let first = fresh () in
    let reads = read_window first 0 in
    Parallel.each parallel (Array.length reads) (fun k -> reads.(k) ());
    let spare = if size > window then fresh () else first in
    match go first spare ~carry:0 ~offset:0 ~examined:0 None with
    | None -> failure.report 1 "the file has no header"
    | Some { names; columns; _ } ->
      let column j name : Input.column =
        let typ, nullable =
          Tabular.inferred columns j ~infinite:(fun line ->
            failure.report line (Printf.sprintf "column %s holds an infinite value" name))
        in
        { name; typ = Supported typ; nullable }
      in
      ({ digest = Blake3.digest hasher
       ; columns = Array.to_list (Array.mapi column names)
       }
       : Input.snapshot))
;;
