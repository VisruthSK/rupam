type bound =
  { value : float
  ; closed : bool
  }

type t =
  { low : bound option
  ; high : bound option
  ; nonzero : bool
  ; integral : bool
  ; whole : bool
  ; modulus : int
  ; residue : int
  }

let exact_limit = 4503599627370496.0
let int_limit = Integer.to_float Integer.max
let modulus_limit = 1 lsl 40
let rec gcd a b = if b = 0 then Int.abs a else gcd b (a mod b)
let floor_mod a m = ((a mod m) + m) mod m

let product a b =
  if Float.abs (Float.of_int a *. Float.of_int b) <= exact_limit
  then Some (a * b)
  else None
;;

let congruence ~modulus ~residue =
  let m = Int.abs modulus in
  if modulus = 0
  then 0, residue
  else if m = 1 || m > modulus_limit
  then 1, 0
  else m, floor_mod residue m
;;

let rec bezout a b =
  if b = 0
  then 1, 0
  else (
    let x, y = bezout b (a mod b) in
    y, x - (a / b * y))
;;

let inverse a m = floor_mod (fst (bezout a m)) m

let combine (m1, r1) (m2, r2) =
  match m1, m2 with
  | 1, _ -> Some (m2, r2)
  | _, 1 -> Some (m1, r1)
  | 0, 0 -> if r1 = r2 then Some (0, r1) else None
  | 0, m -> if floor_mod r1 m = r2 then Some (0, r1) else None
  | m, 0 -> if floor_mod r2 m = r1 then Some (0, r2) else None
  | _ ->
    let g = gcd m1 m2 in
    if (r1 - r2) mod g <> 0
    then None
    else (
      let lcm = m1 / g * m2 in
      if lcm > modulus_limit
      then Some (if m1 >= m2 then m1, r1 else m2, r2)
      else (
        let step = m2 / g in
        let k = floor_mod ((r2 - r1) / g * inverse (floor_mod (m1 / g) step) step) step in
        Some (lcm, floor_mod (r1 + (m1 * k)) lcm)))
;;

let tighten_low ~integral = function
  | None -> None
  | Some { value; closed } ->
    if integral
    then (
      let value =
        if closed || not (Float.is_integer value) then Float.ceil value else value +. 1.0
      in
      Some { value; closed = true })
    else Some { value; closed }
;;

let tighten_high ~integral = function
  | None -> None
  | Some { value; closed } ->
    if integral
    then (
      let value =
        if closed || not (Float.is_integer value) then Float.floor value else value -. 1.0
      in
      Some { value; closed = true })
    else Some { value; closed }
;;

let align_low m r = function
  | Some { value; _ } when m > 1 ->
    let l = Float.to_int value in
    Some { value = Float.of_int (l + floor_mod (r - l) m); closed = true }
  | b -> b
;;

let align_high m r = function
  | Some { value; _ } when m > 1 ->
    let h = Float.to_int value in
    Some { value = Float.of_int (h - floor_mod (h - r) m); closed = true }
  | b -> b
;;

let empty_bounds =
  Some { value = 1.0; closed = true }, Some { value = 0.0; closed = true }
;;

let within_int_range = function
  | Some l, _ when l.value > int_limit -> empty_bounds
  | _, Some h when h.value < -.int_limit -> empty_bounds
  | (Some l as end_), _ when l.value = int_limit -> end_, end_
  | _, (Some h as end_) when h.value = -.int_limit -> end_, end_
  | low, high ->
    ( (match low with
       | Some l when l.value <= -.int_limit -> None
       | low -> low)
    , (match high with
       | Some h when h.value >= int_limit -> None
       | high -> high) )
;;

let contains low high v =
  (match low with
   | None -> true
   | Some l -> l.value < v || (l.value = v && l.closed))
  &&
  match high with
  | None -> true
  | Some h -> v < h.value || (v = h.value && h.closed)
;;

let make ~integral ~nonzero ?(whole = false) ?(modulus = 1) ?(residue = 0) low high =
  let modulus, residue = if integral then congruence ~modulus ~residue else 1, 0 in
  let nonzero = nonzero || (modulus <> 1 && residue <> 0) in
  let open_at_zero = function
    | Some { value = 0.0; closed = true } when nonzero ->
      Some { value = 0.0; closed = false }
    | b -> b
  in
  let finite = function
    | Some { value; _ } when Float.is_nan value || Float.abs value = infinity -> None
    | Some b -> Some { b with value = b.value +. 0.0 }
    | None -> None
  in
  let low = tighten_low ~integral (open_at_zero (finite low))
  and high = tighten_high ~integral (open_at_zero (finite high)) in
  let in_range bounds = if integral then within_int_range bounds else bounds in
  let low, high = in_range (low, high) in
  let low, high =
    if modulus = 0
    then (
      let v = Float.of_int residue in
      if contains low high v
      then Some { value = v; closed = true }, Some { value = v; closed = true }
      else empty_bounds)
    else in_range (align_low modulus residue low, align_high modulus residue high)
  in
  let modulus, residue =
    match low, high with
    | Some { value = l; closed = true }, Some { value = h; closed = true }
      when integral && l = h -> 0, Float.to_int l
    | _ -> modulus, residue
  in
  let whole =
    integral
    || whole
    ||
    match low, high with
    | Some { value = l; closed = true }, Some { value = h; closed = true } ->
      l = h && Float.is_integer l
    | _ -> false
  in
  { low; high; nonzero; integral; whole; modulus; residue }
;;

let top ~integral = make ~integral ~nonzero:false None None

let point ~integral value =
  make
    ~integral
    ~nonzero:(value <> 0.0)
    (Some { value; closed = true })
    (Some { value; closed = true })
;;

let above ~integral ~closed value =
  make ~integral ~nonzero:false (Some { value; closed }) None
;;

let below ~integral ~closed value =
  make ~integral ~nonzero:false None (Some { value; closed })
;;

let nonzero ~integral = make ~integral ~nonzero:true None None

let congruent ~modulus ~residue =
  make ~integral:true ~nonzero:false ~modulus ~residue None None
;;

let integral t = t.integral
let whole t = t.whole
let whole_values = make ~integral:false ~nonzero:false ~whole:true None None

let for_values ~integral t =
  make
    ~integral
    ~nonzero:t.nonzero
    ~whole:t.whole
    ~modulus:t.modulus
    ~residue:t.residue
    t.low
    t.high
;;

let rounded ~low ~high t =
  let bound rounding =
    Option.map (fun b -> { value = rounding b.value; closed = true })
  in
  make ~integral:false ~nonzero:false ~whole:true (bound low t.low) (bound high t.high)
;;

let low t = t.low
let high t = t.high

let is_empty t =
  match t.low, t.high with
  | Some l, Some h ->
    l.value > h.value
    || (l.value = h.value
        && ((not l.closed) || (not h.closed) || (t.nonzero && l.value = 0.0)))
  | _ -> false
;;

let is_top t =
  t.low = None
  && t.high = None
  && (not t.nonzero)
  && t.modulus = 1
  && t.whole = t.integral
;;

let excludes_zero t =
  t.nonzero
  ||
  match t.low, t.high with
  | Some l, _ when l.value > 0.0 || (l.value = 0.0 && not l.closed) -> true
  | _, Some h when h.value < 0.0 || (h.value = 0.0 && not h.closed) -> true
  | _ -> false
;;

let as_point t =
  match t.low, t.high with
  | Some { value = l; closed = true }, Some { value = h; closed = true } when l = h ->
    Some l
  | _ -> None
;;

let tighter_low a b =
  match a, b with
  | None, x | x, None -> x
  | Some a, Some b ->
    if a.value > b.value
    then Some a
    else if b.value > a.value
    then Some b
    else Some { a with closed = a.closed && b.closed }
;;

let tighter_high a b =
  match a, b with
  | None, x | x, None -> x
  | Some a, Some b ->
    if a.value < b.value
    then Some a
    else if b.value < a.value
    then Some b
    else Some { a with closed = a.closed && b.closed }
;;

let looser_low a b =
  match a, b with
  | None, _ | _, None -> None
  | Some a, Some b ->
    if a.value < b.value
    then Some a
    else if b.value < a.value
    then Some b
    else Some { a with closed = a.closed || b.closed }
;;

let looser_high a b =
  match a, b with
  | None, _ | _, None -> None
  | Some a, Some b ->
    if a.value > b.value
    then Some a
    else if b.value > a.value
    then Some b
    else Some { a with closed = a.closed || b.closed }
;;

let meet a b =
  let integral = a.integral && b.integral in
  let low = tighter_low a.low b.low
  and high = tighter_high a.high b.high in
  let nonzero = a.nonzero || b.nonzero in
  if not integral
  then make ~integral ~nonzero ~whole:(a.whole || b.whole) low high
  else (
    match combine (a.modulus, a.residue) (b.modulus, b.residue) with
    | Some (modulus, residue) -> make ~integral ~nonzero ~modulus ~residue low high
    | None ->
      let low, high = empty_bounds in
      make ~integral ~nonzero low high)
;;

let join a b =
  let integral = a.integral && b.integral in
  let modulus =
    if a.modulus = 1 || b.modulus = 1
    then 1
    else gcd (gcd a.modulus b.modulus) (a.residue - b.residue)
  in
  make
    ~integral
    ~nonzero:(excludes_zero a && excludes_zero b)
    ~whole:(a.whole && b.whole)
    ~modulus
    ~residue:a.residue
    (looser_low a.low b.low)
    (looser_high a.high b.high)
;;

let low_within a b =
  match a, b with
  | _, None -> true
  | None, Some _ -> false
  | Some a, Some b -> a.value > b.value || (a.value = b.value && a.closed <= b.closed)
;;

let high_within a b =
  match a, b with
  | _, None -> true
  | None, Some _ -> false
  | Some a, Some b -> a.value < b.value || (a.value = b.value && a.closed <= b.closed)
;;

let congruent_within a of_ =
  match of_.modulus with
  | 1 -> true
  | 0 -> a.modulus = 0 && a.residue = of_.residue
  | m ->
    (a.modulus = 0 || (a.modulus > 1 && a.modulus mod m = 0))
    && floor_mod a.residue m = of_.residue
;;

let subset a ~of_ =
  is_empty a
  || (low_within a.low of_.low
      && high_within a.high of_.high
      && ((not of_.nonzero) || excludes_zero a)
      && ((not of_.whole) || a.whole)
      && congruent_within a of_)
;;

let negate t =
  let mirrored = Option.map (fun b -> { b with value = -.b.value }) in
  make
    ~integral:t.integral
    ~nonzero:t.nonzero
    ~whole:t.whole
    ~modulus:t.modulus
    ~residue:(-t.residue)
    (mirrored t.high)
    (mirrored t.low)
;;

let abs t =
  match t.low, t.high with
  | Some l, _ when l.value >= 0.0 -> t
  | _, Some h when h.value <= 0.0 -> negate t
  | low, high ->
    let mirrored = Option.map (fun b -> { b with value = -.b.value }) low in
    make
      ~integral:t.integral
      ~nonzero:t.nonzero
      ~whole:t.whole
      ~modulus:(if t.modulus = 1 then 1 else gcd t.modulus (2 * t.residue))
      ~residue:t.residue
      (Some { value = 0.0; closed = true })
      (looser_high mirrored high)
;;

let low_end t = Option.value t.low ~default:{ value = neg_infinity; closed = false }
let high_end t = Option.value t.high ~default:{ value = infinity; closed = false }

let settle ~integral ~strict_zero { value; closed } =
  { value
  ; closed = (if integral then closed else closed || not (strict_zero && value = 0.0))
  }
;;

let add a b =
  let integral = a.integral && b.integral in
  let la = low_end a
  and lb = low_end b
  and ha = high_end a
  and hb = high_end b in
  let low = { value = la.value +. lb.value; closed = la.closed && lb.closed } in
  let high = { value = ha.value +. hb.value; closed = ha.closed && hb.closed } in
  make
    ~integral
    ~nonzero:false
    ~whole:(a.whole && b.whole)
    ~modulus:(gcd a.modulus b.modulus)
    ~residue:(a.residue + b.residue)
    (Some (settle ~integral ~strict_zero:true low))
    (Some (settle ~integral ~strict_zero:true high))
;;

let sub a b = add a (negate b)

let mul a b =
  let integral = a.integral && b.integral in
  let ends t = [ low_end t; high_end t ] in
  let corners =
    List.concat_map
      (fun x ->
         List.map
           (fun y ->
              let value =
                if x.value = 0.0 || y.value = 0.0 then 0.0 else x.value *. y.value
              in
              let attains_zero end_ = end_.value = 0.0 && end_.closed in
              { value
              ; closed = (x.closed && y.closed) || attains_zero x || attains_zero y
              })
           (ends b))
      (ends a)
  in
  let extreme better =
    List.fold_left
      (fun best c ->
         match best with
         | None -> Some c
         | Some best ->
           if better c.value best.value
           then Some c
           else if c.value = best.value
           then Some { best with closed = best.closed || c.closed }
           else Some best)
      None
      corners
  in
  let settle_corner = Option.map (settle ~integral ~strict_zero:false) in
  let modulus, residue =
    match
      ( product a.modulus b.modulus
      , product a.modulus b.residue
      , product b.modulus a.residue
      , product a.residue b.residue )
    with
    | Some mm, Some mr, Some rm, Some rr -> gcd (gcd mm mr) rm, rr
    | _ -> 1, 0
  in
  make
    ~integral
    ~nonzero:(integral && excludes_zero a && excludes_zero b)
    ~whole:(a.whole && b.whole)
    ~modulus
    ~residue
    (settle_corner (extreme ( < )))
    (settle_corner (extreme ( > )))
;;

let to_float t = make ~integral:false ~nonzero:t.nonzero ~whole:t.whole t.low t.high

let complement t =
  let flipped = Option.map (fun b -> { b with closed = not b.closed }) in
  match t.low, t.high with
  | Some _, None -> Some (make ~integral:t.integral ~nonzero:false None (flipped t.low))
  | None, Some _ -> Some (make ~integral:t.integral ~nonzero:false (flipped t.high) None)
  | _ when as_point t = Some 0.0 -> Some (nonzero ~integral:t.integral)
  | _ -> None
;;

let floored r d =
  let m = r mod d in
  if m <> 0 && m < 0 <> (d < 0) then m + d else m
;;

let modulo a b =
  let integral = a.integral && b.integral in
  match as_point b with
  | Some d when d <> 0.0 ->
    let range =
      if d > 0.0
      then
        make
          ~integral
          ~nonzero:false
          (Some { value = 0.0; closed = true })
          (Some { value = d; closed = false })
      else
        make
          ~integral
          ~nonzero:false
          (Some { value = d; closed = false })
          (Some { value = 0.0; closed = true })
    in
    let di = Float.to_int d in
    if
      integral
      && Float.is_integer d
      && (a.modulus = 0 || (a.modulus > 1 && a.modulus mod Int.abs di = 0))
    then point ~integral (Float.of_int (floored a.residue di))
    else if subset a ~of_:range
    then a
    else range
  | _ -> top ~integral
;;

let number value =
  let value = value +. 0.0 in
  if Float.is_integer value && Float.abs value < 1e16
  then Printf.sprintf "%.0f" value
  else (
    let rec shortest digits =
      let text = Printf.sprintf "%.*g" digits value in
      if digits >= 17 || Float.of_string text = value then text else shortest (digits + 1)
    in
    shortest 1)
;;

let display t =
  let low =
    match t.low with
    | None -> "(-inf"
    | Some { value; closed } -> (if closed then "[" else "(") ^ number value
  in
  let high =
    match t.high with
    | None -> "inf)"
    | Some { value; closed } -> number value ^ if closed then "]" else ")"
  in
  low ^ ", " ^ high
;;

let range_text t =
  match t.low, t.high with
  | None, None -> None
  | low, high ->
    let lower =
      match low with
      | None -> ""
      | Some { value; closed } -> number value ^ if closed then "" else "<"
    in
    let upper =
      match high with
      | None -> ""
      | Some { value; closed } -> (if closed then "" else "<") ^ number value
    in
    Some (lower ^ ".." ^ upper)
;;

let strictly_nonzero t =
  t.nonzero
  && (not (excludes_zero { t with nonzero = false }))
  && not (t.modulus > 1 && t.residue <> 0)
;;

let only_whole t = t.whole && (not t.integral) && as_point t = None

let stride t =
  if t.modulus > 1 then Some (Printf.sprintf "%% %d == %d" t.modulus t.residue) else None
;;

let notation t =
  let parts =
    List.filter_map
      Fun.id
      [ range_text t
      ; (if strictly_nonzero t then Some "!= 0" else None)
      ; (if only_whole t then Some "whole" else None)
      ; stride t
      ]
  in
  if parts = [] then "any value" else String.concat " and " parts
;;

let describe ~subject t =
  String.concat
    ", "
    (List.filter_map
       Fun.id
       [ Option.map (fun range -> subject ^ " in " ^ range) (range_text t)
       ; (if strictly_nonzero t then Some (subject ^ " != 0") else None)
       ; (if only_whole t then Some (subject ^ " whole") else None)
       ; Option.map (fun s -> subject ^ " " ^ s) (stride t)
       ])
;;
