open Sexplib0.Sexp_conv

type alignment =
  | Left
  | Right
  | Center
  | After_sign
[@@deriving sexp_of]

type sign =
  | Negative_only
  | Always
  | Space
[@@deriving sexp_of]

type kind =
  | Default_number
  | Decimal
  | Fixed of int
  | Scientific of int
  | General of int
  | Percent of int
  | Text
[@@deriving sexp_of]

type t =
  { fill : string
  ; alignment : alignment
  ; sign : sign
  ; width : int
  ; grouping : bool
  ; kind : kind
  }
[@@deriving sexp_of]

type presentation =
  | Default
  | D
  | F
  | E
  | G
  | P

type spec =
  { fill : string option
  ; alignment : alignment option
  ; sign : sign option
  ; zero : bool
  ; width : int
  ; grouping : bool
  ; precision : int option
  ; presentation : presentation
  }

type number =
  | Int
  | Float
  | Numeric

let alignment = function
  | '<' -> Some Left
  | '>' -> Some Right
  | '^' -> Some Center
  | '=' -> Some After_sign
  | _ -> None
;;

let alignment_char = function
  | Left -> '<'
  | Right -> '>'
  | Center -> '^'
  | After_sign -> '='
;;

let fields =
  Re.compile (Re.Perl.re {|^([-+ ])?(0)?([0-9]+)?(,)?(?:\.([0-9]+))?([dfeg%])?$|})
;;

let count field =
  match field with
  | None -> Ok None
  | Some digits ->
    (match int_of_string_opt digits with
     | Some n when n <= 2_147_483_647 -> Ok (Some n)
     | _ -> Error "Format width or precision is outside the supported integer range")
;;

let parse source =
  let length = String.length source in
  let at i = if i < length then alignment source.[i] else None in
  let fill, alignment, start =
    if length = 0
    then None, None, 0
    else (
      let first = String.get_utf_8_uchar source 0 in
      let next = Uchar.utf_decode_length first in
      match at next, at 0 with
      | Some a, _ when Uchar.utf_decode_is_valid first ->
        Some (String.sub source 0 next), Some a, next + 1
      | _, Some a -> None, Some a, 1
      | _ -> None, None, 0)
  in
  let ( let* ) = Result.bind in
  match Re.exec_opt fields (String.sub source start (length - start)) with
  | None -> Error "Expected a format such as .2f, +08d, or >12"
  | Some g ->
    let part i = Re.Group.get_opt g i in
    let* width = count (part 3) in
    let* precision = count (part 5) in
    let sign =
      match part 1 with
      | None -> None
      | Some "+" -> Some Always
      | Some " " -> Some Space
      | Some _ -> Some Negative_only
    in
    let presentation =
      match part 6 with
      | None -> Default
      | Some "d" -> D
      | Some "f" -> F
      | Some "e" -> E
      | Some "g" -> G
      | Some _ -> P
    in
    Ok
      { fill
      ; alignment
      ; sign
      ; zero = Option.is_some (part 2)
      ; width = Option.value width ~default:0
      ; grouping = Option.is_some (part 4)
      ; precision
      ; presentation
      }
;;

let requires_integer spec = spec.presentation = D

let number base (spec : spec) =
  let precision = Option.value spec.precision ~default:6 in
  let kind =
    match spec.presentation, spec.precision with
    | Default, None -> Ok Default_number
    | Default, Some _ -> Error "Precision requires an explicit f, e, g, or % format"
    | D, _ when base = Float -> Error "The d format requires Int"
    | D, Some _ -> Error "The d format takes no precision"
    | D, None -> Ok Decimal
    | F, _ -> Ok (Fixed precision)
    | E, _ -> Ok (Scientific precision)
    | G, _ -> Ok (General (max 1 precision))
    | P, _ -> Ok (Percent precision)
  in
  Result.map
    (fun kind ->
       { fill = Option.value spec.fill ~default:(if spec.zero then "0" else " ")
       ; alignment =
           Option.value spec.alignment ~default:(if spec.zero then After_sign else Right)
       ; sign = Option.value spec.sign ~default:Negative_only
       ; width = spec.width
       ; grouping = spec.grouping
       ; kind
       })
    kind
;;

let text (spec : spec) =
  if
    spec.sign <> None
    || spec.grouping
    || spec.precision <> None
    || spec.presentation <> Default
    || spec.alignment = Some After_sign
  then Error "String formatting takes only fill, alignment, and width"
  else
    Ok
      { fill = Option.value spec.fill ~default:" "
      ; alignment = Option.value spec.alignment ~default:Left
      ; sign = Negative_only
      ; width = spec.width
      ; grouping = false
      ; kind = Text
      }
;;

let python t =
  let kind =
    match t.kind with
    | Default_number | Text -> ""
    | Decimal -> "d"
    | Fixed n -> Printf.sprintf ".%df" n
    | Scientific n -> Printf.sprintf ".%de" n
    | General n -> Printf.sprintf ".%dg" n
    | Percent n -> Printf.sprintf ".%d%%" n
  in
  let sign =
    match t.sign with
    | Negative_only -> ""
    | Always -> "+"
    | Space -> " "
  in
  t.fill
  ^ String.make 1 (alignment_char t.alignment)
  ^ sign
  ^ (if t.width = 0 then "" else string_of_int t.width)
  ^ (if t.grouping then "," else "")
  ^ kind
;;

let pad fill n =
  let size = String.length fill in
  if size = 1
  then String.make n fill.[0]
  else String.init (n * size) (fun i -> fill.[i mod size])
;;

let padded (t : t) prefix body =
  let n = max 0 (t.width - Display.width prefix - Display.width body) in
  let fill = pad t.fill in
  match t.alignment with
  | Left -> prefix ^ body ^ fill n
  | Right -> fill n ^ prefix ^ body
  | Center -> fill (n / 2) ^ prefix ^ body ^ fill (n - (n / 2))
  | After_sign -> prefix ^ fill n ^ body
;;

let render_text t text = padded t "" text

let group (t : t) prefix body =
  let stop = ref 0 in
  while !stop < String.length body && body.[!stop] >= '0' && body.[!stop] <= '9' do
    incr stop
  done;
  if !stop = 0
  then body
  else (
    let whole = String.sub body 0 !stop in
    let rest = String.sub body !stop (String.length body - !stop) in
    let length = String.length whole in
    let grouped n = n + ((n - 1) / 3) in
    let zeros =
      if t.fill = "0" && t.alignment = After_sign
      then (
        let needed = max 0 (t.width - String.length prefix - String.length rest) in
        let rec digits n = if grouped n >= needed then n else digits (n + 1) in
        digits (max length (needed - (needed / 4))) - length)
      else 0
    in
    let n = length + zeros in
    let b = Buffer.create (grouped n + String.length rest) in
    for i = 0 to n - 1 do
      if i > 0 && (n - i) mod 3 = 0 then Buffer.add_char b ',';
      Buffer.add_char b (if i < zeros then '0' else whole.[i - zeros])
    done;
    Buffer.add_string b rest;
    Buffer.contents b)
;;

let render_number (t : t) negative body =
  let prefix =
    if negative
    then "-"
    else (
      match t.sign with
      | Negative_only -> ""
      | Always -> "+"
      | Space -> " ")
  in
  let body = if t.grouping then group t prefix body else body in
  padded t prefix body
;;

(* Keep the exact binary64 value until the decimal rounding step. Host printf
   implementations disagree on midpoint ties and exponent widths. *)
let exact_decimal value =
  if value = 0.
  then "0", 1
  else (
    let fraction, exponent = Float.frexp value in
    let rec reduce mantissa power =
      if power < 0 && mantissa mod 2 = 0
      then reduce (mantissa / 2) (power + 1)
      else mantissa, power
    in
    let mantissa, power =
      reduce (int_of_float (Float.ldexp fraction 53)) (exponent - 53)
    in
    let initial = string_of_int mantissa in
    let digits = Array.make 1075 0 in
    let length = ref (String.length initial) in
    String.iteri (fun i c -> digits.(!length - i - 1) <- Char.code c - 48) initial;
    let factor = if power < 0 then 5 else 2 in
    for _ = 1 to abs power do
      let carry = ref 0 in
      for i = 0 to !length - 1 do
        let n = (digits.(i) * factor) + !carry in
        digits.(i) <- n mod 10;
        carry := n / 10
      done;
      if !carry <> 0
      then (
        digits.(!length) <- !carry;
        incr length)
    done;
    ( String.init !length (fun i -> Char.chr (48 + digits.(!length - i - 1)))
    , !length + min 0 power ))
;;

let zeros n = String.make n '0'

let rounded_digits digits keep =
  let length = String.length digits in
  if keep < 0
  then "0"
  else if keep >= length
  then digits ^ zeros (keep - length)
  else (
    let discarded = digits.[keep] in
    let odd = keep > 0 && (Char.code digits.[keep - 1] - 48) mod 2 = 1 in
    let round_up =
      discarded > '5'
      || (discarded = '5'
          && (odd
              || String.exists
                   (( <> ) '0')
                   (String.sub digits (keep + 1) (length - keep - 1))))
    in
    let prefix = Bytes.of_string (String.sub digits 0 keep) in
    if not round_up
    then if keep = 0 then "0" else Bytes.to_string prefix
    else (
      let rec increment i =
        if i < 0
        then "1" ^ Bytes.to_string prefix
        else if Bytes.get prefix i = '9'
        then (
          Bytes.set prefix i '0';
          increment (i - 1))
        else (
          Bytes.set prefix i (Char.chr (Char.code (Bytes.get prefix i) + 1));
          Bytes.to_string prefix)
      in
      increment (keep - 1)))
;;

let at_point digits point =
  let length = String.length digits in
  if point >= length
  then digits ^ zeros (point - length)
  else if point <= 0
  then "0." ^ zeros (-point) ^ digits
  else String.sub digits 0 point ^ "." ^ String.sub digits point (length - point)
;;

let fixed (digits, point) precision =
  let rounded = rounded_digits digits (point + precision) in
  at_point rounded (String.length rounded - precision)
;;

let significant (digits, point) precision =
  let rounded = rounded_digits digits precision in
  if String.length rounded > precision
  then String.sub rounded 0 precision, point + 1
  else rounded, point
;;

let scientific digits point =
  let exponent = point - 1 in
  at_point digits 1
  ^ Printf.sprintf "e%c%02d" (if exponent < 0 then '-' else '+') (abs exponent)
;;

let general exact precision =
  let digits, point = significant exact precision in
  let rec trim i = if i > 1 && digits.[i - 1] = '0' then trim (i - 1) else i in
  let digits = String.sub digits 0 (trim (String.length digits)) in
  if point <= -4 || point > precision
  then scientific digits point
  else at_point digits point
;;

let magnitude t value =
  match t.kind with
  | Default_number -> Display.float value
  | Decimal -> fixed (exact_decimal value) 0
  | Fixed n -> fixed (exact_decimal value) n
  | Scientific n ->
    let digits, point = significant (exact_decimal value) (n + 1) in
    scientific digits point
  | General n -> general (exact_decimal value) n
  | Percent n ->
    let scaled = value *. 100. in
    if Float.is_infinite scaled then "inf%" else fixed (exact_decimal scaled) n ^ "%"
  | Text -> invalid_arg "Numeric value has a text format"
;;

let render_float t value =
  render_number t (Float.sign_bit value) (magnitude t (abs_float value))
;;

let render_int t value =
  match t.kind with
  | Default_number | Decimal ->
    let text = Integer.to_string value in
    let negative = String.starts_with ~prefix:"-" text in
    let body = if negative then String.sub text 1 (String.length text - 1) else text in
    render_number t negative body
  | Fixed _ | Scientific _ | General _ | Percent _ ->
    render_float t (Integer.to_float value)
  | Text -> invalid_arg "Numeric value has a text format"
;;
