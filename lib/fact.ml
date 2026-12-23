module C = TransformIR
module T = Types

type subject =
  | Column of string
  | Variable of C.id

module Subject = struct
  type t = subject

  let compare a b =
    match a, b with
    | Column a, Column b -> String.compare a b
    | Variable a, Variable b -> Int.compare a.C.stamp b.C.stamp
    | Column _, Variable _ -> -1
    | Variable _, Column _ -> 1
  ;;
end

module Intervals = Map.Make (Subject)
module Subjects = Set.Make (Subject)

type literal = int * subject

type relation =
  { first : subject
  ; combination : C.combination
  ; second : subject
  ; within : Interval.t
  }

type t =
  { intervals : Interval.t Intervals.t
  ; relations : relation list
  ; present : Subjects.t
  ; helpers : C.id -> (C.id list * C.expr) option
  ; known : C.id -> Interval.t option
  ; nonempty : bool
  }

let same a b = Subject.compare a b = 0

let empty =
  { intervals = Intervals.empty
  ; relations = []
  ; present = Subjects.empty
  ; helpers = (fun _ -> None)
  ; known = (fun _ -> None)
  ; nonempty = false
  }
;;

let with_helpers helpers t = { t with helpers }
let with_rows ~nonempty t = { t with nonempty }

let of_table (table : C.table) =
  { empty with
    intervals = Intervals.of_list (List.map (fun (n, i) -> Column n, i) table.refinements)
  ; relations =
      List.map
        (fun (x, combination, y, within) ->
           { first = Column x; combination; second = Column y; within })
        table.relations
  }
;;

let relations t =
  List.filter_map
    (function
      | { first = Column x; combination; second = Column y; within } ->
        Some (x, combination, y, within)
      | _ -> None)
    t.relations
;;

let columns t =
  List.filter_map
    (function
      | Column n, i -> Some (n, i)
      | Variable _, _ -> None)
    (Intervals.bindings t.intervals)
;;

let present_subjects t = Subjects.elements t.present

let present_columns t =
  List.filter_map
    (function
      | Column n -> Some n
      | Variable _ -> None)
    (Subjects.elements t.present)
;;

let interval_of t subject =
  match Intervals.find_opt subject t.intervals, subject with
  | Some i, _ -> Some i
  | None, Variable id -> t.known id
  | None, Column _ -> None
;;

let literals r =
  let second_sign =
    match r.combination with
    | C.Difference -> -1
    | Sum -> 1
  in
  (1, r.first), (second_sign, r.second)
;;

let same_literal ((s, x) : literal) ((s', y) : literal) = s = s' && same x y
let opposite (s, x) = -s, x
let scaled sign i = if sign > 0 then i else Interval.negate i

let combination t a b =
  List.find_map
    (fun r ->
       let p, q = literals r in
       if (same_literal p a && same_literal q b) || (same_literal p b && same_literal q a)
       then Some r.within
       else if
         (same_literal p (opposite a) && same_literal q (opposite b))
         || (same_literal p (opposite b) && same_literal q (opposite a))
       then Some (Interval.negate r.within)
       else None)
    t.relations
;;

let relation t x y = combination t (1, x) (-1, y)

let numeric typ =
  match T.repr (T.present typ).base with
  | T.Int | T.Float | T.Var { contents = T.Unbound { kind = T.Number; _ } } -> true
  | _ -> false
;;

let rec subject_of (e : C.expr) =
  match (C.inlined e).node with
  | Column n -> Some (Column n)
  | Variable id -> Some (Variable id)
  | Convert x when numeric x.typ -> subject_of x
  | _ -> None
;;

let rec integral (e : C.expr) =
  match T.repr (T.present e.typ).base with
  | T.Int -> true
  | T.Var _ ->
    let rec literal (x : C.expr) =
      match x.node with
      | Constant (Int _ | Number _) -> true
      | Unary (Negate, x) -> literal x
      | _ -> false
    in
    (match (C.inlined e).node with
     | Unary (Negate, a) -> integral a
     | Binary ((Add | Sub | Mul | Mod), a, b) ->
       (integral a && (integral b || literal b)) || (literal a && integral b)
     | _ -> false)
  | _ -> false
;;

(* A call to a known helper says what its body says about the arguments, so every
   question starts by putting the bodies in place. *)
let rec expanded t (e : C.expr) =
  match e.node with
  | Apply ({ node = Variable helper; _ }, args) | Call { helper; args; body = None; _ } ->
    (match t.helpers helper with
     | Some (parameters, body) when List.length parameters = List.length args ->
       expanded t (C.replace (List.combine parameters args) body)
     | _ -> C.map (expanded t) e)
  | Column _ | Variable _ | Constant _ -> e
  | _ -> C.map (expanded t) e
;;

type derived =
  | Pair of literal * literal * Interval.t
  | Single of subject * Interval.t

let relation_limit = 64

let rec interval t (e : C.expr) =
  let integral = integral e in
  let top = Interval.top ~integral in
  let known = Option.bind (subject_of e) (interval_of t) |> Option.value ~default:top in
  (* Int arithmetic has Int operands, though a helper's literal may not say so. *)
  let operand x =
    let known = interval t x in
    if integral then Interval.for_values ~integral known else known
  in
  let computed =
    match (C.inlined e).node with
    | Constant (Int i | Number i) -> Interval.point ~integral (Integer.to_float i)
    | Constant (Float f) -> Interval.point ~integral f
    | Unary (Negate, a) -> Interval.negate (operand a)
    | Binary (Sub, a, b) ->
      let by_operands = Interval.sub (operand a) (operand b) in
      (match
         Option.bind (subject_of a) (fun x -> Option.map (fun y -> x, y) (subject_of b))
       with
       | Some (x, y) ->
         (match relation t x y with
          | Some related ->
            Interval.meet by_operands (Interval.for_values ~integral related)
          | None -> by_operands)
       | None -> by_operands)
    | Binary (Add, a, b)
      when Option.is_some (subject_of a) && Option.is_some (subject_of b) ->
      let by_operands = Interval.add (operand a) (operand b) in
      (match subject_of a, subject_of b with
       | Some x, Some y ->
         (match combination t (1, x) (1, y) with
          | Some related ->
            Interval.meet by_operands (Interval.for_values ~integral related)
          | None -> by_operands)
       | _ -> by_operands)
    | Binary (Add, a, b) -> Interval.add (operand a) (operand b)
    | Binary (Mul, a, b) -> Interval.mul (operand a) (operand b)
    | Binary (Mod, a, b) -> Interval.modulo (operand a) (operand b)
    | Builtin (Abs, [ a ]) -> Interval.abs (interval t a)
    | Builtin (Sqrt, [ a ]) ->
      let positive = Interval.above ~integral:false ~closed:false 0.0 in
      Interval.above
        ~integral:false
        ~closed:(not (Interval.subset (Interval.to_float (interval t a)) ~of_:positive))
        0.0
    | Builtin (Exp, [ _ ]) -> Interval.above ~integral:false ~closed:true 0.0
    | Builtin (Floor, [ a ]) ->
      Interval.rounded ~low:Float.floor ~high:Float.floor (interval t a)
    | Builtin (Ceiling, [ a ]) ->
      Interval.rounded ~low:Float.ceil ~high:Float.ceil (interval t a)
    | Builtin (Trunc, [ a ]) ->
      Interval.rounded ~low:Float.trunc ~high:Float.trunc (interval t a)
    | Builtin (Round, [ a ]) ->
      Interval.rounded ~low:Float.floor ~high:Float.ceil (interval t a)
    | Builtin (Round_digits, [ _; digits ])
      when Interval.subset
             (interval t digits)
             ~of_:(Interval.below ~integral:true ~closed:true 0.0) ->
      Interval.whole_values
    | Convert { node = Constant (Bool b); _ } ->
      Interval.point ~integral (if b then 1.0 else 0.0)
    | Convert a when not (numeric a.typ) ->
      Interval.meet
        (Interval.above ~integral:true ~closed:true 0.0)
        (Interval.below ~integral:true ~closed:true 1.0)
    | Convert a when integral -> interval t a
    | Convert a -> Interval.to_float (interval t a)
    | Count ->
      Interval.above ~integral:true ~closed:true (if t.nonempty then 1.0 else 0.0)
    | Window ((Position | Rank | Ranking _), _) ->
      Interval.above ~integral:true ~closed:true 1.0
    | If (c, a, b) ->
      let branch truth (x : C.expr) =
        match (C.inlined x).node with
        | Absent -> None
        | _ -> Some (interval (assume t c truth) x)
      in
      (match branch true a, branch false b with
       | Some i, Some j -> Interval.join i j
       | Some i, None | None, Some i -> i
       | None, None -> top)
    | _ -> top
  in
  Interval.for_values ~integral (Interval.meet known computed)

and strict t (e : C.expr) =
  match (C.inlined e).node with
  | Column _ | Variable _ -> Option.to_list (subject_of e)
  | Binary ((And | Or), _, _) -> []
  | Binary (_, a, b) -> strict t a @ strict t b
  | Unary (_, a) | Convert a -> strict t a
  | Builtin ((Present | Absent), _) -> []
  | Builtin (_, args) -> List.concat_map (strict t) args
  | Lift (bound, body) -> List.concat_map (fun (_, v) -> strict t v) bound @ strict t body
  | _ -> []

and mark_present t subjects =
  { t with present = Subjects.add_seq (List.to_seq subjects) t.present }

and learn t subject restriction =
  let integral = Interval.integral restriction in
  let current = Option.value (interval_of t subject) ~default:(Interval.top ~integral) in
  let refined =
    Interval.for_values
      ~integral:(Interval.integral current)
      (Interval.meet current restriction)
  in
  if Interval.is_top refined || refined = current
  then t
  else { t with intervals = Intervals.add subject refined t.intervals }

and join a b =
  { a with
    intervals =
      Intervals.filter_map
        (fun s i ->
           Option.bind (interval_of b s) (fun j ->
             let joined = Interval.join i j in
             if Interval.is_top joined then None else Some joined))
        a.intervals
  ; relations =
      List.filter_map
        (fun r ->
           let p, q = literals r in
           Option.bind (combination b p q) (fun j ->
             let within = Interval.join r.within j in
             if Interval.is_top within then None else Some { r with within }))
        a.relations
  ; present = Subjects.inter a.present b.present
  }

and negated : Syntax.binary -> Syntax.binary option = function
  | Less -> Some Greater_equal
  | Less_equal -> Some Greater
  | Greater -> Some Less_equal
  | Greater_equal -> Some Less
  | Equal -> Some Not_equal
  | Not_equal -> Some Equal
  | _ -> None

and mirrored : Syntax.binary -> Syntax.binary = function
  | Less -> Greater
  | Less_equal -> Greater_equal
  | Greater -> Less
  | Greater_equal -> Less_equal
  | op -> op

and restriction ~integral (op : Syntax.binary) (other : Interval.t) =
  let top = Interval.top ~integral in
  match op with
  | Less ->
    (match Interval.high other with
     | Some h -> Interval.below ~integral ~closed:false h.value
     | None -> top)
  | Less_equal ->
    (match Interval.high other with
     | Some h -> Interval.below ~integral ~closed:h.closed h.value
     | None -> top)
  | Greater ->
    (match Interval.low other with
     | Some l -> Interval.above ~integral ~closed:false l.value
     | None -> top)
  | Greater_equal ->
    (match Interval.low other with
     | Some l -> Interval.above ~integral ~closed:l.closed l.value
     | None -> top)
  | Equal -> Interval.for_values ~integral other
  | Not_equal ->
    if
      Interval.subset other ~of_:(Interval.point ~integral:false 0.0)
      && not (Interval.is_empty other)
    then Interval.nonzero ~integral
    else top
  | _ -> top

and oriented ((s1, x) : literal) ((s2, y) : literal) within =
  let s2, within = if s1 > 0 then s2, within else -s2, Interval.negate within in
  { first = x
  ; combination = (if s2 > 0 then C.Sum else C.Difference)
  ; second = y
  ; within
  }

and store t a b within =
  let kept =
    List.filter
      (fun r -> Option.is_none (combination { t with relations = [ r ] } a b))
      t.relations
  in
  if Interval.is_top within
  then { t with relations = kept }
  else if List.length kept >= relation_limit
  then t
  else { t with relations = oriented a b within :: kept }

and strengthen t a b addition =
  let integral = Interval.integral addition in
  let current = Option.value (combination t a b) ~default:(Interval.top ~integral) in
  store
    t
    a
    b
    (Interval.for_values
       ~integral:(Interval.integral current)
       (Interval.meet current addition))

and derive (a, b, i) r =
  let c, d = literals r in
  let j = r.within in
  List.filter_map
    (fun ((p, u), (q, v)) ->
       if not (same (snd p) (snd q))
       then None
       else (
         let u, v, k =
           if fst p = -fst q
           then u, v, Interval.add i j
           else u, opposite v, Interval.sub i j
         in
         if same (snd u) (snd v)
         then
           if fst u = fst v
           then
             Some
               (Single
                  ( snd u
                  , scaled (fst u) (Interval.mul k (Interval.point ~integral:false 0.5))
                  ))
           else None
         else Some (Pair (u, v, k))))
    [ (a, b), (c, d); (a, b), (d, c); (b, a), (c, d); (b, a), (d, c) ]

and learn_relation ?(depth = 2) t a b addition =
  if same (snd a) (snd b)
  then t
  else (
    let before = t.relations in
    let t = strengthen t a b addition in
    match combination t a b with
    | None -> t
    | Some combined ->
      if depth = 0
      then t
      else
        List.fold_left
          (fun t derived ->
             match derived with
             | Single (x, k) ->
               learn t x (Interval.for_values ~integral:(Interval.integral addition) k)
             | Pair (u, v, k) -> learn_relation ~depth:(depth - 1) t u v k)
          t
          (List.concat_map (derive (a, b, combined)) before))

and permitted (e : C.expr) offset = integral e || offset = 0.0

and linear t (e : C.expr) =
  match subject_of e with
  | Some s -> Some ([ 1, s ], 0.0)
  | None ->
    (match Interval.as_point (interval t e) with
     | Some c -> Some ([], c)
     | None ->
       let negated (terms, c) = List.map (fun (s, x) -> -s, x) terms, -.c in
       (match (C.inlined e).node with
        | Binary (Add, a, b) ->
          (match linear t a, linear t b with
           | Some (p, c), Some (q, d) -> Some (p @ q, c +. d)
           | _ -> None)
        | Binary (Sub, a, b) ->
          (match linear t a, linear t b with
           | Some (p, c), Some q -> Some (p @ fst (negated q), c +. snd (negated q))
           | _ -> None)
        | Unary (Negate, a) -> Option.map negated (linear t a)
        | _ -> None))

and collect terms =
  List.fold_left
    (fun acc (s, x) ->
       match List.partition (fun (_, y) -> same x y) acc with
       | [ (s', _) ], rest -> if s + s' = 0 then rest else (s + s', x) :: rest
       | _ -> (s, x) :: acc)
    []
    terms
  |> List.rev

and constrain t (x : C.expr) op (other : Interval.t) =
  match Option.map (fun (terms, c) -> collect terms, c) (linear t x) with
  | Some ([ (sign, subject) ], offset)
    when numeric x.typ && permitted x offset && Int.abs sign = 1 ->
    let integral = integral x in
    let shifted =
      if offset = 0.0 then other else Interval.sub other (Interval.point ~integral offset)
    in
    learn t subject (scaled sign (restriction ~integral op shifted))
  | _ -> t

and relate t (l : C.expr) op (r : C.expr) =
  match linear t l, linear t r with
  | Some (p, c), Some (q, d) when numeric l.typ ->
    (match collect (p @ List.map (fun (s, x) -> -s, x) q) with
     | [ ((s1, _) as a); ((s2, _) as b) ]
       when Int.abs s1 = 1 && Int.abs s2 = 1 && permitted l (d -. c) ->
       let integral = integral l in
       learn_relation t a b (restriction ~integral op (Interval.point ~integral (d -. c)))
     | _ -> t)
  | _ -> t

and propagate t =
  List.fold_left
    (fun t r ->
       let (s1, x), (s2, y) = literals r in
       let integral = Interval.integral r.within in
       let top = Interval.top ~integral in
       let ix = Option.value (interval_of t x) ~default:top
       and iy = Option.value (interval_of t y) ~default:top in
       let t = learn t x (scaled s1 (Interval.sub r.within (scaled s2 iy))) in
       learn t y (scaled s2 (Interval.sub r.within (scaled s1 ix))))
    t
    t.relations

and residue_class t (op : Syntax.binary) (l : C.expr) (r : C.expr) =
  match (C.inlined l).node, Interval.as_point (interval t r) with
  | Binary (Mod, x, d), Some c when integral x && Float.is_integer c ->
    (match subject_of x, Interval.as_point (interval t d) with
     | Some subject, Some d when Float.is_integer d && d <> 0.0 ->
       let d = Float.to_int d
       and c = Float.to_int c in
       let valid = if d > 0 then 0 <= c && c < d else d < c && c <= 0 in
       (match op with
        | Equal when valid -> learn t subject (Interval.congruent ~modulus:d ~residue:c)
        | Not_equal when valid && Int.abs d = 2 ->
          learn t subject (Interval.congruent ~modulus:2 ~residue:(1 - Int.abs c))
        | _ -> t)
     | _ -> t)
  | _ -> t

and compare_facts t op (l : C.expr) (r : C.expr) =
  let t = mark_present t (strict t l @ strict t r) in
  let t = residue_class (residue_class t op l r) (mirrored op) r l in
  let t = relate t l op r in
  let il = interval t l
  and ir = interval t r in
  let t = constrain t l op ir in
  propagate (constrain t r (mirrored op) il)

and transfer t ~from ~onto =
  match subject_of onto with
  | None -> t
  | Some target ->
    let t = if Subjects.mem from t.present then mark_present t [ target ] else t in
    (match interval_of t from with
     | Some i -> learn t target (Interval.for_values ~integral:(integral onto) i)
     | None -> t)

and assume t (e : C.expr) truth =
  match (C.inlined e).node, truth with
  | Unary (Not, a), _ -> assume t a (not truth)
  | Binary (And, a, b), true | Binary (Or, a, b), false ->
    assume (assume t a truth) b truth
  | Binary (And, a, b), false | Binary (Or, a, b), true ->
    join (assume t a truth) (assume t b truth)
  | ( Binary
        (((Less | Less_equal | Greater | Greater_equal | Equal | Not_equal) as op), l, r)
    , _ ) ->
    let op = if truth then Some op else negated op in
    (match op with
     | Some op -> compare_facts t op l r
     | None -> t)
  | Builtin (Present, [ x ]), true | Builtin (Absent, [ x ]), false ->
    mark_present t (Option.to_list (subject_of x))
  | Coalesce (a, { node = Constant (Bool fallback); _ }), _ ->
    if fallback <> truth then assume t a truth else t
  | Require a, _ -> assume t a truth
  | Lift (bound, body), _ ->
    List.fold_left
      (fun t (id, value) -> transfer t ~from:(Variable id) ~onto:value)
      (mark_present
         (assume t body truth)
         (List.concat_map (fun (_, v) -> strict t v) bound))
      bound
  | Let (id, value, body), _ ->
    transfer (assume t body truth) ~from:(Variable id) ~onto:value
  | _ -> if truth then mark_present t (strict t e) else t
;;

let interval t e = interval t (expanded t e)
let assume t e truth = assume t (expanded t e) truth
let restrict = learn

let with_known known t =
  { t with
    known =
      (fun id ->
        Option.bind (known id) (fun i ->
          interval_of (learn empty (Variable id) i) (Variable id)))
  }
;;

type domain =
  | Nonzero
  | Nonnegative
  | Positive

type obligation =
  | Domain of C.expr * domain
  | Power of C.expr * C.expr

type verdict =
  | Proven
  | Invalid
  | Unknown

let positive = Interval.above ~integral:false ~closed:false 0.0
let nonnegative = Interval.above ~integral:false ~closed:true 0.0

let required x = function
  | Nonzero -> Interval.nonzero ~integral:(integral x)
  | Nonnegative -> nonnegative
  | Positive -> positive
;;

let obligation (e : C.expr) =
  match (C.inlined e).node with
  | Binary ((Div | Mod), _, b) -> [ Domain (b, Nonzero) ]
  | Binary (Power, a, b) -> [ Power (a, b) ]
  | Builtin (Sqrt, [ x ]) -> [ Domain (x, Nonnegative) ]
  | Builtin ((Log | Log2 | Log10), [ x ]) -> [ Domain (x, Positive) ]
  | _ -> []
;;

let operands = function
  | Domain (x, _) -> [ x ]
  | Power (a, b) -> [ a; b ]
;;

let map_obligation f = function
  | Domain (x, domain) -> Domain (f x, domain)
  | Power (a, b) -> Power (f a, f b)
;;

let check t = function
  | Domain (x, domain) ->
    let known = interval t x in
    let required =
      Interval.for_values ~integral:(Interval.integral known) (required x domain)
    in
    if Interval.subset known ~of_:required
    then Proven
    else if Interval.is_empty (Interval.meet known required)
    then Invalid
    else Unknown
  | Power (a, b) ->
    let ia = interval t a
    and ib = interval t b in
    let inside i r = Interval.subset (Interval.to_float i) ~of_:r
    and meets i r = not (Interval.is_empty (Interval.meet (Interval.to_float i) r)) in
    let whole_point = Option.map (fun v -> Float.is_integer v) (Interval.as_point ib) in
    let surely_whole = integral b || whole_point = Some true
    and possibly_whole = integral b || whole_point <> Some false in
    if
      inside ia positive
      || (inside ia nonnegative && inside ib nonnegative)
      || (surely_whole && (Interval.excludes_zero ia || inside ib nonnegative))
    then Proven
    else if
      (not (meets ia positive))
      && (not (meets ia nonnegative && meets ib nonnegative))
      && not
           (possibly_whole
            && ((not (Interval.as_point ia = Some 0.0)) || meets ib nonnegative))
    then Invalid
    else Unknown
;;

let requirement_text = function
  | Domain (x, domain) -> Interval.notation (required x domain)
  | Power _ ->
    "a base above 0, or a base and exponent both at least 0, or a whole exponent with a \
     nonzero base or an exponent at least 0"
;;

let known_text t = function
  | Domain (x, _) -> Interval.notation (interval t x)
  | Power (a, b) ->
    Printf.sprintf
      "base %s, exponent %s"
      (Interval.notation (interval t a))
      (Interval.notation (interval t b))
;;

let unproven e = List.filter (fun o -> check empty o <> Proven) (obligation e)

let violation_text obligation =
  let instead =
    match obligation with
    | Domain (_, Nonzero) -> ", or use ratio(a, b) or nonzero(x)"
    | Domain (_, Nonnegative) -> ", or use nonnegative(x)"
    | Domain (_, Positive) -> ", or use positive(x)"
    | Power _ -> ""
  in
  Printf.sprintf
    "This operation needs %s, and a value here is outside that. Filter or branch on the \
     condition first%s"
    (requirement_text obligation)
    instead
;;

let violation obligation =
  let bool (like : C.expr) node =
    { like with C.typ = { like.typ with base = Bool }; node }
  in
  let compare op (x : C.expr) =
    let zero : C.constant =
      match T.repr (T.scalar x.typ) with
      | Int -> Int Integer.zero
      | _ -> Float 0.0
    in
    let typ = T.single (T.scalar x.typ) in
    bool x (Binary (op, x, { x with typ; node = Constant zero }))
  in
  match obligation with
  | Domain (x, Nonzero) -> compare Equal x
  | Domain (x, Nonnegative) -> compare Less x
  | Domain (x, Positive) -> compare Less_equal x
  | Power (a, b) ->
    let fractional =
      bool b (Binary (Not_equal, { b with node = Builtin (Floor, [ b ]) }, b))
    in
    let both x y = bool a (Binary (And, x, y)) in
    bool
      a
      (Binary
         (Or, both (compare Less a) fractional, both (compare Equal a) (compare Less b)))
;;
