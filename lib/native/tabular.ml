type tokens = string
type columns = Bytes.t

type census =
  { newlines : int
  ; odd_quotes : bool
  }

external fold_native
  :  Blake3.buffer
  -> int
  -> int
  -> char
  -> string
  -> Bytes.t
  -> bool
  = "rupam_tabular_fold_bytecode" "rupam_tabular_fold"
[@@noalloc]

external census_native : Blake3.buffer -> int -> int -> int = "rupam_tabular_census"
[@@noalloc]

let size = 16
let candidates_at = 0
let present_at = 1
let missing_at = 2
let nan_at = 3
let infinite_at = 8
let int_bit = 1
let float_bit = 2
let bool_bit = 4
let date_bit = 8
let all_candidates = int_bit lor float_bit lor bool_bit lor date_bit

let tokens missing =
  let b = Buffer.create 32 in
  List.iter
    (fun token ->
       Buffer.add_int32_ne b (Int32.of_int (String.length token));
       Buffer.add_string b token)
    missing;
  Buffer.contents b
;;

let columns width =
  let t = Bytes.make (size * width) '\000' in
  for j = 0 to width - 1 do
    Bytes.set_uint8 t ((size * j) + candidates_at) all_candidates;
    Bytes.set_int64_ne t ((size * j) + infinite_at) (-1L)
  done;
  t
;;

let width t = Bytes.length t / size
let get t j field = Bytes.get_uint8 t ((size * j) + field)
let infinite t j = Bytes.get_int64_ne t ((size * j) + infinite_at)
let set_infinite t j line = Bytes.set_int64_ne t ((size * j) + infinite_at) line
let found line = Int64.compare line 0L >= 0

let check (w : Blake3.buffer) first last =
  if first < 0 || last < first || last > Bigarray.Array1.dim w then invalid_arg "Tabular"
;;

let census w first last =
  check w first last;
  let packed = census_native w first last in
  { newlines = packed lsr 1; odd_quotes = packed land 1 = 1 }
;;

let fold w ~first ~last ~line ~sep ~width ~tokens =
  check w first last;
  let t = columns width in
  if fold_native w first last sep tokens t
  then (
    for j = 0 to width - 1 do
      let offset = infinite t j in
      if found offset
      then (
        let before = census w first (first + Int64.to_int offset) in
        set_infinite t j (Int64.of_int (line + before.newlines)))
    done;
    Some t)
  else None
;;

let merge ~into part =
  let set j field value = Bytes.set_uint8 into ((size * j) + field) value in
  for j = 0 to width into - 1 do
    set j candidates_at (get into j candidates_at land get part j candidates_at);
    List.iter
      (fun field -> set j field (get into j field lor get part j field))
      [ present_at; missing_at; nan_at ];
    if not (found (infinite into j)) then set_infinite into j (infinite part j)
  done
;;

let inferred t j ~infinite:report =
  let candidate bit = get t j candidates_at land bit <> 0 in
  let typ : Types.t =
    if get t j present_at = 0
    then String
    else if candidate int_bit
    then Int
    else if candidate float_bit
    then (
      let line = infinite t j in
      if found line then report (Int64.to_int line);
      Float)
    else if candidate bool_bit
    then Bool
    else if candidate date_bit
    then Date
    else String
  in
  typ, get t j missing_at <> 0 || (typ = Float && get t j nan_at <> 0)
;;
