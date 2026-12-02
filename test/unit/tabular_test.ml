open Rupam
open Rupam_native

let buffer text =
  let b =
    Bigarray.Array1.create Bigarray.int8_unsigned Bigarray.c_layout (String.length text)
  in
  String.iteri (fun i c -> b.{i} <- Char.code c) text;
  b
;;

let fold text ~width =
  Tabular.fold
    (buffer text)
    ~first:0
    ~last:(String.length text)
    ~line:1
    ~sep:','
    ~width
    ~tokens:(Tabular.tokens Input.default_missing)
;;

let unquoted field =
  let n = String.length field in
  if n > 0 && field.[0] = '"' then String.sub field 1 (n - 2) else field
;;

let records text =
  let position = ref 0 in
  let read bytes offset length =
    let n = min length (String.length text - !position) in
    Bytes.blit_string text !position bytes offset n;
    position := !position + n;
    n
  in
  let s = Talon.Scan.make ~line:1 ~sep:',' ~quote:'"' read in
  let rec batches acc =
    match Talon.Scan.next s with
    | None -> acc
    | Some b ->
      let field r j =
        let start = Talon.Scan.start b r j in
        Bytes.sub_string (Talon.Scan.bytes b) start (Talon.Scan.stop b r j - start)
      in
      batches
        (acc
         @ List.init (Talon.Scan.rows b) (fun r ->
           List.init (Talon.Scan.fields b r) (field r)))
  in
  match batches [] with
  | records -> Some records
  | exception Talon.Scan.Error _ -> None
;;

let matches pattern =
  let compiled = Re.compile (Re.Perl.re ("^(?:" ^ pattern ^ ")\\z")) in
  Re.execp compiled
;;

let integer = matches "-?(?:0|[1-9][0-9]*)"
let decimal = matches "-?(?:0|[1-9][0-9]*)(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?"
let boolean = matches "TRUE|true|True|FALSE|false|False"
let infinite = matches "-?(?:inf|Inf|Infinity)"
let iso = matches "[0-9]{4}-[0-9]{2}-[0-9]{2}"

let calendar field =
  iso field
  &&
  let part first length = int_of_string (String.sub field first length) in
  let year = part 0 4
  and month = part 5 2
  and day = part 8 2 in
  let leap = (year mod 4 = 0 && year mod 100 <> 0) || year mod 400 = 0 in
  let days =
    match month with
    | 2 -> if leap then 29 else 28
    | 4 | 6 | 9 | 11 -> 30
    | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
    | _ -> 0
  in
  day >= 1 && day <= days
;;

let fits field = Int64.of_string_opt field <> None && field <> "-9223372036854775808"
let int field = integer field && fits field

let float field =
  (decimal field && ((not (integer field)) || fits field)) || infinite field
;;

let nan field = field = "NaN"

let expected fields =
  let missing, present =
    List.partition (fun f -> List.mem f Input.default_missing) fields
  in
  let all f = List.for_all f present in
  let typ : Types.t =
    if present = []
    then String
    else if all int
    then Int
    else if all (fun f -> float f || nan f)
    then Float
    else if all boolean
    then Bool
    else if all calendar
    then Date
    else String
  in
  typ, missing <> [] || (typ = Float && List.exists nan present)
;;

let observed text ~width =
  Option.map
    (fun columns ->
       List.init width (fun j -> Tabular.inferred columns j ~infinite:(fun _ -> ())))
    (fold text ~width)
;;

let agrees text ~width =
  let expected =
    match records text with
    | Some records
      when String.is_valid_utf_8 text
           && List.for_all (fun r -> List.length r = width) records ->
      Some
        (List.init width (fun j ->
           expected (List.map (fun r -> unquoted (List.nth r j)) records)))
    | Some _ | None -> None
  in
  let shown = function
    | None -> "rejected"
    | Some columns ->
      String.concat
        ", "
        (List.map
           (fun (t, missing) -> Types.display t ^ if missing then "?" else "")
           columns)
  in
  let observed = observed text ~width in
  let same = shown expected = shown observed in
  if not same
  then Printf.printf "%S: expected %s, found %s" text (shown expected) (shown observed);
  same
;;

let random = Random.State.make [| 20261201 |]
let pick pieces = pieces.(Random.State.int random (Array.length pieces))
let many n piece = String.concat "" (List.init n (fun _ -> piece ()))

let%test "the native pass accepts what the tokenizer accepts" =
  let pieces =
    [| "a"
     ; "b1"
     ; ","
     ; ","
     ; "\""
     ; "\""
     ; "\"\""
     ; "\n"
     ; "\r\n"
     ; "\r"
     ; "é"
     ; "\xC3"
     ; "xxxxxxxxxxxxx"
    |]
  in
  List.for_all
    (fun text -> List.for_all (fun width -> agrees text ~width) [ 1; 2 ])
    [ ""
    ; "\n"
    ; ","
    ; "\r\n"
    ; "\"\""
    ; "\""
    ; "a\r"
    ; "a,"
    ; "a,b\n,"
    ; "\"a\"b"
    ; "\"a\",\"b\""
    ]
  && List.for_all
       (fun _ ->
          agrees
            (many (Random.State.int random 150) (fun () -> pick pieces))
            ~width:(1 + Random.State.int random 3))
       (List.init 60_000 Fun.id)
;;

let values =
  [| [| "0"
      ; "-0"
      ; "12"
      ; "-7"
      ; "9223372036854775807"
      ; "123456789012345678"
      ; "1234567890123456"
     |]
   ; [| "0.5"; "-1.25"; "1e9"; "1.5E-3"; "NaN"; "12345678.12345678"; "3" |]
   ; [| "TRUE"; "false"; "True" |]
   ; [| "2024-02-29"; "1999-12-31" |]
   ; [| ""
      ; "NA"
      ; "1"
      ; "0.5"
      ; "inf"
      ; "-Infinity"
      ; "01"
      ; "1."
      ; ".5"
      ; "+1"
      ; "1e"
      ; "-"
      ; "--1"
     |]
   ; [| "2023-02-29"
      ; "2024-13-01"
      ; "2024-1-01"
      ; "12345-6789"
      ; "1234-5678-"
      ; "9223372036854775808"
     |]
   ; [| "\"quoted\""
      ; "\"\""
      ; "\"NA\""
      ; "\"4\""
      ; "word"
      ; "é"
      ; "\"a\"\"b\""
      ; "\"x,\r\ny\""
     |]
  |]
;;

let%test "types and missingness follow the grammar" =
  List.for_all
    (fun _ ->
       let width = 1 + Random.State.int random 4 in
       let kinds = Array.init width (fun _ -> Random.State.int random 5) in
       let field j =
         let kind =
           if Random.State.int random 8 = 0
           then Random.State.int random (Array.length values)
           else kinds.(j)
         in
         pick values.(kind)
       in
       let record () = String.concat "," (List.init width field) in
       let rows = 1 + Random.State.int random 12 in
       let newline = pick [| "\n"; "\r\n" |] in
       let text = String.concat newline (List.init rows (fun _ -> record ())) in
       agrees (if Random.State.bool random then text ^ newline else text) ~width)
    (List.init 60_000 Fun.id)
;;

let%test "the census counts newlines and quote parity at every length" =
  List.for_all
    (fun n ->
       let text =
         String.init n (fun i ->
           if i mod 7 = 0 then '"' else if i mod 5 = 0 then '\n' else 'a')
       in
       let count c = String.fold_left (fun k d -> if c = d then k + 1 else k) 0 text in
       Tabular.census (buffer text) 0 n
       = { newlines = count '\n'; odd_quotes = count '"' mod 2 = 1 })
    (List.init 300 Fun.id)
;;

let%test "an infinite value is found on the line its record starts" =
  let text = "1\n\"2\n\n2\"\n3\ninf\n4\n" in
  match fold text ~width:1 with
  | None -> false
  | Some columns ->
    let line = ref 0 in
    ignore (Tabular.inferred columns 0 ~infinite:(fun l -> line := l));
    !line = 0
    &&
    let plain = "1\n2\n3\ninf\n4\n" in
    Option.fold (fold plain ~width:1) ~none:false ~some:(fun columns ->
      ignore (Tabular.inferred columns 0 ~infinite:(fun l -> line := l));
      !line = 4)
;;

let%test "a NaN is found at every position and under every payload" =
  let doubles = 70 in
  let b = Bigarray.Array1.create Bigarray.int8_unsigned Bigarray.c_layout (8 * doubles) in
  let set i x =
    let bits = Int64.bits_of_float x in
    for k = 0 to 7 do
      b.{(8 * i) + k}
      <- Int64.to_int (Int64.logand (Int64.shift_right_logical bits (8 * k)) 0xFFL)
    done
  in
  let ordinary = [| 0.; -0.; 1.5; infinity; neg_infinity; max_float; 4.9e-324 |] in
  let nans =
    [ Float.nan
    ; Int64.float_of_bits 0x7FF0000000000001L
    ; Int64.float_of_bits 0xFFF8000000000ABCL
    ]
  in
  let fill () =
    for i = 0 to doubles - 1 do
      set i ordinary.(i mod Array.length ordinary)
    done
  in
  fill ();
  (not (Parquet_source.any_plain_nan b ~pos:0 ~count:doubles))
  && List.for_all
       (fun x ->
          List.for_all
            (fun at ->
               fill ();
               set at x;
               Parquet_source.any_plain_nan b ~pos:0 ~count:doubles
               && Parquet_source.any_plain_nan b ~pos:(8 * at) ~count:1
               && (at = 0 || not (Parquet_source.any_plain_nan b ~pos:0 ~count:at)))
            (List.init doubles Fun.id))
       nans
;;
