module C = Grammar
module T = Types

type subject =
  | Column of string
  | Variable of C.id
  | Place of (string * C.direction) list
  | Row_count

module Subject = struct
  type t = subject

  let compare a b =
    match a, b with
    | Column a, Column b -> String.compare a b
    | Variable a, Variable b -> Int.compare a.C.stamp b.C.stamp
    | Place a, Place b -> compare a b
    | Row_count, Row_count -> 0
    | Column _, _ -> -1
    | _, Column _ -> 1
    | Variable _, _ -> -1
    | _, Variable _ -> 1
    | Place _, Row_count -> -1
    | Row_count, Place _ -> 1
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

type number =
  | Whole
  | Real
  | Undecided
  | Generic
  | Other

type operands =
  | Literals
  | Whole_operands
  | Unknown_operands

type bound =
  { numeric : bool
  ; holds : operands
  }

type 't facts =
  { intervals : Interval.t Intervals.t
  ; relations : relation list
  ; present : Subjects.t
  ; helpers : C.id -> (C.id list * 't C.tree) option
  ; number : 't -> number
  ; within : 't -> Interval.t option
  ; known : C.id -> Interval.t option
  ; values : C.id -> 't C.tree option
  ; bound : (int * bound) list
  ; nonempty : bool
  }

let same a b = Subject.compare a b = 0

let empty ~number ~within =
  { intervals = Intervals.empty
  ; relations = []
  ; present = Subjects.empty
  ; helpers = (fun _ -> None)
  ; known = (fun _ -> None)
  ; values = (fun _ -> None)
  ; bound = []
  ; number
  ; within
  ; nonempty = false
  }
;;

let draft =
  empty
    ~number:(fun (t : T.t) ->
      match T.representation (T.present t).base with
      | Int -> Whole
      | Float -> Real
      | Var { contents = Unbound { kind = Number; _ } } -> Undecided
      | Var _ -> Generic
      | _ -> Other)
    ~within:(fun t ->
      match T.repr (T.present t).base with
      | Newtype { within; _ } -> within
      | _ -> None)
;;

let solved =
  empty
    ~number:(fun (t : Ground.t) ->
      match Ground.scalar (Ground.present t) with
      | Int -> Whole
      | Float -> Real
      | Parameter { kind = Number; _ } -> Undecided
      | Parameter _ -> Generic
      | _ -> Other)
    ~within:(fun t ->
      match (Ground.present t).base with
      | Newtype { within; _ } -> within
      | _ -> None)
;;

let with_helpers helpers t = { t with helpers }
let with_values values t = { t with values }
let with_rows ~nonempty t = { t with nonempty }

let of_table (table : Draft.table) =
  { draft with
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
      | (Variable _ | Place _ | Row_count), _ -> None)
    (Intervals.bindings t.intervals)
;;

let present_subjects t = Subjects.elements t.present

let present_columns t =
  List.filter_map
    (function
      | Column n -> Some n
      | Variable _ | Place _ | Row_count -> None)
    (Subjects.elements t.present)
;;

let interval_of t subject =
  match Intervals.find_opt subject t.intervals, subject with
  | Some i, _ -> Some i
  | None, Variable id -> t.known id
  | None, (Column _ | Place _ | Row_count) -> None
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

let numeric t typ =
  match t.number typ with
  | Whole | Real | Undecided -> true
  | Generic | Other -> false
;;

let uses (id : C.id) body =
  let count = ref 0 in
  let counted (x : _ C.tree) =
    (match x.node with
     | Variable v when v.stamp = id.stamp -> incr count
     | _ -> ());
    false
  in
  ignore (C.exists counted body);
  !count
;;

let applied parameters args (body : _ C.tree) =
  let plain (x : _ C.tree) =
    match (C.inlined x).node with
    | Column _ | Variable _ | Constant _ | Absent -> true
    | _ -> false
  in
  let placed, shared =
    List.partition
      (fun (id, x) -> plain x || uses id body <= 1)
      (List.combine parameters args)
  in
  let body = if placed = [] then body else C.replace placed body in
  List.fold_right (fun (id, x) body -> C.remake body (C.Let (id, x, body))) shared body
;;

let same_type_operands (e : _ C.tree) =
  match (C.inlined e).node with
  | Unary (Negate, a) -> [ a ]
  | Binary ((Add | Sub | Mul | Mod), a, b)
  | Builtin ((Pmin | Pmax), [ a; b ])
  | If (_, a, b)
  | Coalesce (a, b) -> [ a; b ]
  | Match (_, arms) -> List.map (fun (arm : _ C.branch) -> arm.body) arms
  | _ -> []
;;

let bound t (id : C.id) = List.assoc_opt id.stamp t.bound

let rec number : type t. t facts -> t C.tree -> bool =
  fun t e ->
  numeric t e.typ
  ||
  match (C.inlined e).node with
  | Variable id -> Option.fold (bound t id) ~none:false ~some:(fun b -> b.numeric)
  | Let (id, value, body) -> number (binding t id value) body
  | Invoke (_, Some { parameters; meaning }, args) ->
    number t (applied (List.map fst parameters) args meaning)
  | _ ->
    let operands = same_type_operands e in
    operands <> [] && List.for_all (number t) operands

and subject_of : type t. t facts -> t C.tree -> subject option =
  fun t e ->
  match (C.inlined e).node with
  | Column n -> Some (Column n)
  | Variable id -> Some (Variable id)
  | Convert x when number t x -> subject_of t x
  | Nominal x -> subject_of t x
  | Count -> Some Row_count
  | Window (Position, order) ->
    let key ((x : t C.tree), direction) =
      match x.node with
      | Column name -> Some (name, direction)
      | _ -> None
    in
    let keys = List.filter_map key order in
    if List.compare_lengths keys order = 0 then Some (Place keys) else None
  | _ -> None

and combined kinds =
  if List.mem Unknown_operands kinds
  then Unknown_operands
  else if List.mem Whole_operands kinds
  then Whole_operands
  else Literals

and holds_whole_values : type t. t facts -> t C.tree -> bool =
  fun t e ->
  Option.bind (subject_of t e) (interval_of t)
  |> Option.fold ~none:false ~some:Interval.whole

and operands : type t. t facts -> t C.tree -> operands =
  fun t e ->
  match t.number e.typ with
  | Whole -> Whole_operands
  | Real | Other -> Unknown_operands
  | Undecided when holds_whole_values t e -> Literals
  | Undecided | Generic ->
    (match (C.inlined e).node with
     | Constant (Int _ | Number _) | Absent -> Literals
     | Convert a -> operands t a
     | Variable id ->
       Option.fold (bound t id) ~none:Unknown_operands ~some:(fun b -> b.holds)
     | Let (id, value, body) -> operands (binding t id value) body
     | Invoke (_, Some { parameters; meaning }, args) ->
       operands t (applied (List.map fst parameters) args meaning)
     | _ ->
       (match List.map (operands t) (same_type_operands e) with
        | [] -> Unknown_operands
        | kinds -> combined kinds))

and binding : type t. t facts -> C.id -> t C.tree -> t facts =
  fun t id value ->
  let known = { numeric = number t value; holds = operands t value } in
  { t with bound = (id.stamp, known) :: t.bound }
;;

let integral t e = operands t e = Whole_operands
let compares_integers t l r = combined [ operands t l; operands t r ] = Whole_operands

(* A call to a known helper says what its body says about the arguments, so every
   question starts by putting the bodies in place. *)
let rec expanded : type t. t facts -> t C.tree -> t C.tree =
  fun t e ->
  let known helper args =
    match t.helpers helper with
    | Some (parameters, body) when List.length parameters = List.length args ->
      applied parameters (List.map (expanded t) args) (expanded t body)
    | _ -> C.map (expanded t) e
  in
  match e.node with
  | Apply ({ node = Variable helper; _ }, args) -> known helper args
  | Call { helper; args; _ } -> known helper args
  | Use { used; given; instance = None } -> known used given
  | Invoke (_, Some { parameters; meaning }, args) ->
    applied (List.map fst parameters) (List.map (expanded t) args) (expanded t meaning)
  | Column _ | Variable _ | Constant _ -> e
  | _ -> C.map (expanded t) e
;;

type derived =
  | Pair of literal * literal * Interval.t
  | Single of subject * Interval.t

let relation_limit = 64

let forgetting id t =
  let other subject = not (same subject (Variable id)) in
  { t with
    intervals = Intervals.remove (Variable id) t.intervals
  ; present = Subjects.remove (Variable id) t.present
  ; relations = List.filter (fun r -> other r.first && other r.second) t.relations
  }
;;

let rec interval : type t. t facts -> t C.tree -> Interval.t =
  fun t e ->
  Work.record Ranges_derived;
  let integral = integral t e in
  let top = Interval.top ~integral in
  let known = Option.bind (subject_of t e) (interval_of t) |> Option.value ~default:top in
  let known = Option.fold (t.within e.typ) ~none:known ~some:(Interval.meet known) in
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
         Option.bind (subject_of t a) (fun x ->
           Option.map (fun y -> x, y) (subject_of t b))
       with
       | Some (x, y) ->
         (match relation t x y with
          | Some related ->
            Interval.meet by_operands (Interval.for_values ~integral related)
          | None -> by_operands)
       | None -> by_operands)
    | Binary (Add, a, b)
      when Option.is_some (subject_of t a) && Option.is_some (subject_of t b) ->
      let by_operands = Interval.add (operand a) (operand b) in
      (match subject_of t a, subject_of t b with
       | Some x, Some y ->
         (match combination t (1, x) (1, y) with
          | Some related ->
            Interval.meet by_operands (Interval.for_values ~integral related)
          | None -> by_operands)
       | _ -> by_operands)
    | Binary (Add, a, b) -> Interval.add (operand a) (operand b)
    | Binary (Mul, a, b) -> Interval.mul (operand a) (operand b)
    | Binary (Mod, a, b) -> Interval.modulo (operand a) (operand b)
    | Invoke (f, _, args) ->
      (match Function.range f with
       | Anything -> top
       | At_least_zero -> Interval.above ~integral:false ~closed:true 0.0
       | Above_zero_with_argument ->
         let positive = Interval.above ~integral:false ~closed:false 0.0 in
         let above a = Interval.subset (Interval.to_float (interval t a)) ~of_:positive in
         Interval.above ~integral:false ~closed:(not (List.for_all above args)) 0.0)
    | Builtin (Floor, [ a ]) ->
      Interval.rounded ~low:Float.floor ~high:Float.floor (interval t a)
    | Builtin (Round_digits, [ _; digits ])
      when Interval.subset
             (interval t digits)
             ~of_:(Interval.below ~integral:true ~closed:true 0.0) ->
      Interval.whole_values
    | Convert { node = Constant (Bool b); _ } ->
      Interval.point ~integral (if b then 1.0 else 0.0)
    | Convert a when t.number a.typ = Other ->
      Interval.meet
        (Interval.above ~integral:true ~closed:true 0.0)
        (Interval.below ~integral:true ~closed:true 1.0)
    | Convert a when integral -> interval t a
    | Convert a -> Interval.to_float (interval t a)
    | Nominal a -> interval t a
    | Count ->
      Interval.above ~integral:true ~closed:true (if t.nonempty then 1.0 else 0.0)
    | Window ((Position | Rank | Ranking _), _) ->
      Interval.above ~integral:true ~closed:true 1.0
    | If (c, a, b) ->
      let branch truth (x : t C.tree) =
        match (C.inlined x).node with
        | Absent -> None
        | _ -> Some (interval (assume t c truth) x)
      in
      (match branch true a, branch false b with
       | Some i, Some j -> Interval.join i j
       | Some i, None | None, Some i -> i
       | None, None -> top)
    | Let (id, value, body) -> interval (within t id value) body
    | _ -> top
  in
  Interval.for_values ~integral (Interval.meet known computed)

and within : type t. t facts -> C.id -> t C.tree -> t facts =
  fun t id value ->
  let known = interval t value in
  let inside = binding (forgetting id t) id value in
  if number t value then learn inside (Variable id) known else inside

and strict : type t. t facts -> t C.tree -> subject list =
  fun t e ->
  match (C.inlined e).node with
  | Column _ | Variable _ -> Option.to_list (subject_of t e)
  | Binary ((And | Or), _, _) -> []
  | Binary (_, a, b) -> strict t a @ strict t b
  | Unary (_, a) | Convert a | Nominal a -> strict t a
  | Builtin ((Present | Absent), _) -> []
  | Builtin (_, args) | Invoke (_, _, args) -> List.concat_map (strict t) args
  | Lift (bound, body) -> List.concat_map (fun (_, v) -> strict t v) bound @ strict t body
  | Let (id, value, body) ->
    let read, others = List.partition (same (Variable id)) (strict t body) in
    if read = [] then others else strict t value @ others
  | If (_, a, b) ->
    let either = Subjects.of_list (strict t b) in
    List.filter (fun subject -> Subjects.mem subject either) (strict t a)
  | _ -> []

and mark_present : 't. 't facts -> subject list -> 't facts =
  fun t subjects -> { t with present = Subjects.add_seq (List.to_seq subjects) t.present }

and learn : 't. 't facts -> subject -> Interval.t -> 't facts =
  fun t subject restriction ->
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

and join : 't. 't facts -> 't facts -> 't facts =
  fun a b ->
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

and store : 't. 't facts -> literal -> literal -> Interval.t -> 't facts =
  fun t a b within ->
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

and strengthen : 't. 't facts -> literal -> literal -> Interval.t -> 't facts =
  fun t a b addition ->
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

and learn_relation
  : 't. ?depth:int -> 't facts -> literal -> literal -> Interval.t -> 't facts
  =
  fun ?(depth = 2) t a b addition ->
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

and permitted : type t. t facts -> t C.tree -> float -> bool =
  fun t e offset -> integral t e || offset = 0.0

and linear : type t. t facts -> t C.tree -> (literal list * float) option =
  fun t e ->
  match subject_of t e with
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
        | Convert a when number t a -> linear t a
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

and constrain : type t. t facts -> t C.tree -> Syntax.binary -> Interval.t -> t facts =
  fun t x op other ->
  match Option.map (fun (terms, c) -> collect terms, c) (linear t x) with
  | Some ([ (sign, subject) ], offset)
    when number t x && permitted t x offset && Int.abs sign = 1 ->
    let integral = integral t x in
    let shifted =
      if offset = 0.0 then other else Interval.sub other (Interval.point ~integral offset)
    in
    learn t subject (scaled sign (restriction ~integral op shifted))
  | _ -> t

and relate : type t. t facts -> t C.tree -> Syntax.binary -> t C.tree -> t facts =
  fun t l op r ->
  let integral = compares_integers t l r in
  match linear t l, linear t r with
  | Some (p, c), Some (q, d) when number t l ->
    (match collect (p @ List.map (fun (s, x) -> -s, x) q) with
     | [ ((s1, _) as a); ((s2, _) as b) ]
       when Int.abs s1 = 1 && Int.abs s2 = 1 && (integral || d = c) ->
       learn_relation t a b (restriction ~integral op (Interval.point ~integral (d -. c)))
     | _ -> t)
  | _ -> t

and propagate : 't. 't facts -> 't facts =
  fun t ->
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

and residue_class : type t. t facts -> Syntax.binary -> t C.tree -> t C.tree -> t facts =
  fun t op l r ->
  match (C.inlined l).node, Interval.as_point (interval t r) with
  | Binary (Mod, x, d), Some c when integral t x && Float.is_integer c ->
    (match subject_of t x, Interval.as_point (interval t d) with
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

and compare_facts : type t. t facts -> Syntax.binary -> t C.tree -> t C.tree -> t facts =
  fun t op l r ->
  let t = mark_present t (strict t l @ strict t r) in
  let t = residue_class (residue_class t op l r) (mirrored op) r l in
  let t = relate t l op r in
  let il = interval t l
  and ir = interval t r in
  let t = constrain t l op ir in
  propagate (constrain t r (mirrored op) il)

and transfer : type t. t facts -> from:subject -> onto:t C.tree -> t facts =
  fun t ~from ~onto ->
  match subject_of t onto with
  | None -> t
  | Some target ->
    let t = if Subjects.mem from t.present then mark_present t [ target ] else t in
    (match interval_of t from with
     | Some i -> learn t target (Interval.for_values ~integral:(integral t onto) i)
     | None -> t)

and assume : type t. t facts -> t C.tree -> bool -> t facts =
  fun t e truth ->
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
    mark_present t (Option.to_list (subject_of t x))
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
    let inside = assume (within t id value) body truth in
    let read = Subjects.mem (Variable id) inside.present in
    let t = { (transfer inside ~from:(Variable id) ~onto:value) with bound = t.bound } in
    forgetting id (if read then mark_present t (strict t value) else t)
  | _ -> if truth then mark_present t (strict t e) else t
;;

let interval t e = interval t (expanded t e)
let assume t e truth = assume t (expanded t e) truth
let restrict = learn

let with_known known t =
  let blank = empty ~number:t.number ~within:t.within in
  { t with
    known =
      (fun id ->
        Option.bind (known id) (fun i ->
          interval_of (learn blank (Variable id) i) (Variable id)))
  }
;;

type domain = Function.domain =
  | Nonzero
  | Nonnegative
  | Positive

type 't obligation =
  | Domain of 't C.tree * domain
  | Divisor of
      { dividend : 't C.tree
      ; divisor : 't C.tree
      }
  | Power of 't C.tree * 't C.tree
  | Row_exists of
      { read : 't C.tree
      ; place : 't C.tree
      ; offset : 't C.tree
      }

type verdict =
  | Proven
  | Invalid
  | Unknown

let positive = Interval.above ~integral:false ~closed:false 0.0
let nonnegative = Interval.above ~integral:false ~closed:true 0.0

let required t x = function
  | Nonzero -> Interval.nonzero ~integral:(integral t x)
  | Nonnegative -> nonnegative
  | Positive -> positive
;;

let obligation (type t) (e : t C.tree) =
  match (C.inlined e).node with
  | Binary ((Div | Mod), dividend, divisor) -> [ Divisor { dividend; divisor } ]
  | Binary (Power, a, b) -> [ Power (a, b) ]
  | Invoke (f, _, x :: _) ->
    List.map (fun domain -> Domain (x, domain)) (Option.to_list (Function.domain f))
  | Window (Read { offset; _ }, order) ->
    let place = C.remake ~typ:offset.typ e (Window (Position, order)) in
    [ Row_exists { read = e; place; offset } ]
  | _ -> []
;;

let operands = function
  | Domain (x, _) | Divisor { divisor = x; _ } -> [ x ]
  | Power (a, b) -> [ a; b ]
  | Row_exists { place; offset; _ } -> [ place; offset ]
;;

let domain = function
  | Domain (x, domain) -> Some (x, domain)
  | Divisor { divisor; _ } -> Some (divisor, Nonzero)
  | Power _ | Row_exists _ -> None
;;

let map_obligation f = function
  | Domain (x, domain) -> Domain (f x, domain)
  | Divisor { dividend; divisor } ->
    Divisor { dividend = f dividend; divisor = f divisor }
  | Power (a, b) -> Power (f a, f b)
  | Row_exists { read; place; offset } ->
    Row_exists { read = f read; place = f place; offset = f offset }
;;

let rec resolved : type t. t facts -> t C.tree -> t C.tree =
  fun t e ->
  let e = C.inlined e in
  match e.node with
  | Variable id -> Option.fold (t.values id) ~none:e ~some:(resolved t)
  | Convert x | Nominal x -> resolved t x
  | _ -> e
;;

let beneath t bound =
  let values (id : C.id) =
    match List.find_opt (fun ((b : C.id), _) -> b.stamp = id.stamp) bound with
    | Some (_, x) -> Some x
    | None -> t.values id
  in
  { t with values }
;;

let rec source : type t. t facts -> t C.tree -> subject option =
  fun t e ->
  match subject_of t e with
  | Some (Variable id) as itself ->
    (match Option.bind (t.values id) (source t) with
     | None -> itself
     | found -> found)
  | other -> other
;;

let rec carries : type t. t facts -> subject -> t C.tree -> bool =
  fun t subject e ->
  match (C.inlined e).node with
  | Column _ -> Option.fold (source t e) ~none:false ~some:(same subject)
  | Variable id ->
    Option.fold (source t e) ~none:false ~some:(same subject)
    || Option.fold (t.values id) ~none:false ~some:(carries t subject)
  | Convert x | Nominal x | Unary (_, x) -> carries t subject x
  | Binary ((And | Or), _, _) -> false
  | Binary (_, a, b) -> carries t subject a || carries t subject b
  | Let (id, value, body) -> carries (beneath t [ id, value ]) subject body
  | Lift (bound, body) -> carries (beneath t bound) subject body
  | Each (bound, body) -> carries (beneath t bound) subject body
  | _ -> false
;;

let rec flagged : type t. t facts -> t C.tree -> subject option =
  fun t e ->
  match (resolved t e).node with
  | Let (id, value, body) -> flagged (beneath t [ id, value ]) body
  | Builtin (Present, [ x ]) -> source t x
  | Lift (bound, body) -> flagged (beneath t bound) body
  | Each (bound, body) -> flagged (beneath t bound) body
  | _ -> None
;;

let rec ones : type t. t facts -> t C.tree -> subject option =
  fun t e ->
  let is n x = Interval.as_point (interval t x) = Some n in
  match (resolved t e).node with
  | Let (id, value, body) -> ones (beneath t [ id, value ]) body
  | If (flag, one, zero) when is 1.0 one && is 0.0 zero -> flagged t flag
  | Lift (bound, body) -> ones (beneath t bound) body
  | Each (bound, body) -> ones (beneath t bound) body
  | _ -> None
;;

let rec counted : type t. t facts -> t C.tree -> subject option =
  fun t e ->
  match (resolved t e).node with
  | Let (id, value, body) -> counted (beneath t [ id, value ]) body
  | Lift (bound, body) -> counted (beneath t bound) body
  | Reduce (Fold Add, _, flags) -> ones t flags
  | _ -> None
;;

let none_without_values : Prelude.reduction -> bool = function
  | Fold (Add | Multiply | Least | Greatest) -> true
  | Defined d -> d.none_without_values
  | Fold (Either | Both) | Distinct | Count -> false
;;

let rec missing_without : type t. t facts -> subject -> t C.tree -> bool =
  fun t subject e ->
  match (resolved t e).node with
  | Let (id, value, body) -> missing_without (beneath t [ id, value ]) subject body
  | Lift (bound, body) -> missing_without (beneath t bound) subject body
  | Unary (_, x) -> missing_without t subject x
  | Binary ((Add | Sub | Mul | Div | Mod | Power), a, b) ->
    missing_without t subject a || missing_without t subject b
  | Reduce (reduction, _, x) -> none_without_values reduction && carries t subject x
  | _ -> false
;;

let rec check t = function
  | Divisor { dividend; divisor } ->
    (match counted t (expanded t divisor) with
     | Some subject when missing_without t subject (expanded t dividend) -> Proven
     | _ -> check t (Domain (divisor, Nonzero)))
  | Domain (x, domain) ->
    let known = interval t x in
    let required =
      Interval.for_values ~integral:(Interval.integral known) (required t x domain)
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
    let surely_whole = integral t b || whole_point = Some true
    and possibly_whole = integral t b || whole_point <> Some false in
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
  | Row_exists { place; offset; _ } ->
    let integral = true in
    let at_least n = Interval.above ~integral ~closed:true n in
    let moved op a b = interval t (C.remake place (Binary (op, a, b))) in
    let back =
      Interval.subset (interval t offset) ~of_:(Interval.below ~integral ~closed:true 0.0)
    and forward = Interval.subset (interval t offset) ~of_:(at_least 0.0) in
    let after_start =
      forward || Interval.subset (moved Add place offset) ~of_:(at_least 1.0)
    and before_end =
      back
      ||
      let rows = C.remake place C.Count in
      match Interval.as_point (interval t offset) with
      | Some n -> Interval.subset (moved Sub rows place) ~of_:(at_least n)
      | None -> false
    in
    if after_start && before_end then Proven else Unknown
;;

let requirement_text t = function
  | Domain (x, domain) -> Interval.notation (required t x domain)
  | Divisor { divisor; _ } -> Interval.notation (required t divisor Nonzero)
  | Power _ ->
    "a base above 0, or a base and exponent both at least 0, or a whole exponent with a \
     nonzero base or an exponent at least 0"
  | Row_exists _ -> "a row at that position"
;;

let known_text t = function
  | Domain (x, _) | Divisor { divisor = x; _ } -> Interval.notation (interval t x)
  | Power (a, b) ->
    Printf.sprintf
      "base %s, exponent %s"
      (Interval.notation (interval t a))
      (Interval.notation (interval t b))
  | Row_exists { place; offset; _ } ->
    Printf.sprintf
      "row %s, moved by %s"
      (Interval.notation (interval t place))
      (Interval.notation (interval t offset))
;;

let unproven ?(values = fun _ -> None) e =
  let facts = with_values values solved in
  List.filter (fun o -> check facts o <> Proven) (obligation e)
;;

let outside_rows offset =
  let n = Option.value (Interval.as_point (interval solved offset)) ~default:0.0 in
  let rows = Printf.sprintf "%.0f" (Float.abs n) in
  let position, edge, condition =
    if n < 0.0
    then "row_number() - " ^ rows, "before the first row", "row_number() > " ^ rows
    else
      ( "row_number() + " ^ rows
      , "after the last row"
      , Printf.sprintf "row_number() + %s <= n()" rows )
  in
  Printf.sprintf
    "x[%s] reads a position %s, where the column has no value. Write if (%s) x[%s] else \
     None"
    position
    edge
    condition
    position
;;

let violation_text obligation =
  let outside instead =
    Printf.sprintf
      "This operation needs %s, and a value here is outside that. Filter or branch on \
       the condition first%s"
      (requirement_text solved obligation)
      instead
  in
  match obligation with
  | Domain (_, Nonzero) | Divisor _ -> outside ", or use ratio(a, b) or nonzero(x)"
  | Domain (_, Nonnegative) -> outside ", or use nonnegative(x)"
  | Domain (_, Positive) -> outside ", or use positive(x)"
  | Power _ -> outside ""
  | Row_exists { offset; _ } -> outside_rows offset
;;

let violation obligation =
  let bool (like : Program.expr) node : Program.expr =
    C.remake ~typ:{ like.typ with base = Bool } like node
  in
  let compare op (x : Program.expr) =
    let zero : C.constant =
      match x.typ.base with
      | Int -> Int Integer.zero
      | _ -> Float 0.0
    in
    let typ = Ground.single x.typ.base in
    bool x (Binary (op, x, C.remake ~typ x (Constant zero)))
  in
  match obligation with
  | Row_exists { read; place; offset } ->
    let typ = { read.typ with Ground.base = Int; optional = Some false } in
    let place = C.remake ~typ place place.node in
    let whole n = C.remake offset (C.Constant (Int n)) in
    (match offset.node with
     | Constant (Int n | Number n) when Integer.compare n Integer.zero < 0 ->
       bool place (Binary (Less_equal, place, whole (Integer.neg n)))
     | Constant (Int n | Number n) ->
       let rows = C.remake offset C.Count in
       bool place (Binary (Greater, place, C.remake offset (Binary (Sub, rows, whole n))))
     | _ -> invalid_arg "Fact.violation: a position moves by a constant")
  | Domain (x, Nonzero) | Divisor { divisor = x; _ } -> compare Equal x
  | Domain (x, Nonnegative) -> compare Less x
  | Domain (x, Positive) -> compare Less_equal x
  | Power (a, b) ->
    let fractional =
      bool b (Binary (Not_equal, C.remake b (Builtin (Floor, [ b ])), b))
    in
    let both x y = bool a (Binary (And, x, y)) in
    bool
      a
      (Binary
         (Or, both (compare Less a) fractional, both (compare Equal a) (compare Less b)))
;;

type 't t = 't facts
