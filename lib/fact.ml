module C = TransformIR
module T = Types

type subject =
  | Column of string
  | Variable of C.id

type t =
  { intervals : (subject * Interval.t) list
  ; relations : (subject * subject * Interval.t) list
  ; present : subject list
  ; helpers : C.id -> (C.id list * C.expr) option
  }

type proposition =
  { parameters : C.id list
  ; when_true : t
  ; when_false : t
  }

let same a b =
  match a, b with
  | Column a, Column b -> String.equal a b
  | Variable a, Variable b -> a.C.stamp = b.C.stamp
  | _ -> false
;;

let empty = { intervals = []; relations = []; present = []; helpers = (fun _ -> None) }
let with_helpers helpers t = { t with helpers }

let of_table (table : C.table) =
  { empty with
    intervals = List.map (fun (n, i) -> Column n, i) table.refinements
  ; relations = List.map (fun (x, y, i) -> Column x, Column y, i) table.relations
  }
;;

let relations t =
  List.filter_map
    (function
      | Column x, Column y, i -> Some (x, y, i)
      | _ -> None)
    t.relations
;;

let columns t =
  List.filter_map
    (function
      | Column n, i -> Some (n, i)
      | Variable _, _ -> None)
    t.intervals
;;

let present_subjects t = t.present

let present_columns t =
  List.filter_map
    (function
      | Column n -> Some n
      | Variable _ -> None)
    t.present
;;

let interval_of t subject =
  List.find_map (fun (s, i) -> if same s subject then Some i else None) t.intervals
;;

let without subject entries = List.filter (fun (s, _) -> not (same s subject)) entries

let relation t x y =
  List.find_map
    (fun (p, q, i) ->
       if same p x && same q y
       then Some i
       else if same p y && same q x
       then Some (Interval.negate i)
       else None)
    t.relations
;;

let rec subject_of (e : C.expr) =
  match (C.inlined e).node with
  | Column n -> Some (Column n)
  | Variable id -> Some (Variable id)
  | Convert x -> subject_of x
  | _ -> None
;;

let numeric typ =
  match T.repr (T.present typ).base with
  | T.Int | T.Float | T.Var { contents = T.Unbound { kind = T.Number; _ } } -> true
  | _ -> false
;;

let integral (e : C.expr) =
  match T.repr (T.present e.typ).base with
  | T.Int -> true
  | _ -> false
;;

let with_interval t subject interval =
  if Interval.is_top interval
  then t
  else { t with intervals = (subject, interval) :: without subject t.intervals }
;;

let rec interval t (e : C.expr) =
  let integral = integral e in
  let top = Interval.top ~integral in
  let known = Option.bind (subject_of e) (interval_of t) |> Option.value ~default:top in
  let computed =
    match (C.inlined e).node with
    | Constant (Int i) -> Interval.point ~integral (Int64.to_float i)
    | Constant (Float f) -> Interval.point ~integral f
    | Constant (Number s) ->
      (match Float.of_string_opt s with
       | Some f -> Interval.point ~integral f
       | None -> top)
    | Unary (Negate, a) -> Interval.negate (interval t a)
    | Binary (Add, a, b) -> Interval.add (interval t a) (interval t b)
    | Binary (Sub, a, b) ->
      let by_operands = Interval.sub (interval t a) (interval t b) in
      (match
         Option.bind (subject_of a) (fun x -> Option.map (fun y -> x, y) (subject_of b))
       with
       | Some (x, y) ->
         (match relation t x y with
          | Some related ->
            Interval.meet by_operands (Interval.for_values ~integral related)
          | None -> by_operands)
       | None -> by_operands)
    | Binary (Mul, a, b) -> Interval.mul (interval t a) (interval t b)
    | Builtin (Abs, [ a ]) -> Interval.abs (interval t a)
    | Convert a -> Interval.to_float (interval t a)
    | Call { helper; args; body = None } ->
      (match t.helpers helper with
       | Some (parameters, body) when List.length parameters = List.length args ->
         let inner =
           List.fold_left2
             (fun inner parameter argument ->
                with_interval inner (Variable parameter) (interval t argument))
             { empty with helpers = t.helpers }
             parameters
             args
         in
         interval inner body
       | _ -> top)
    | _ -> top
  in
  Interval.for_values ~integral (Interval.meet known computed)
;;

let rec strict (e : C.expr) =
  match (C.inlined e).node with
  | Column _ | Variable _ -> Option.to_list (subject_of e)
  | Binary ((And | Or), _, _) -> []
  | Binary (_, a, b) -> strict a @ strict b
  | Unary (_, a) | Convert a -> strict a
  | Builtin ((Present | Absent), _) -> []
  | Builtin (_, args) -> List.concat_map strict args
  | Lift (bound, body) -> List.concat_map (fun (_, v) -> strict v) bound @ strict body
  | _ -> []
;;

let mark_present t subjects =
  List.fold_left
    (fun t s ->
       if List.exists (same s) t.present then t else { t with present = s :: t.present })
    t
    subjects
;;

let learn t subject restriction =
  let integral = Interval.integral restriction in
  let current = Option.value (interval_of t subject) ~default:(Interval.top ~integral) in
  let refined =
    Interval.for_values
      ~integral:(Interval.integral current)
      (Interval.meet current restriction)
  in
  if Interval.is_top refined
  then t
  else { t with intervals = (subject, refined) :: without subject t.intervals }
;;

let restrict = learn

let join a b =
  { a with
    intervals =
      List.filter_map
        (fun (s, i) ->
           Option.bind (interval_of b s) (fun j ->
             let joined = Interval.join i j in
             if Interval.is_top joined then None else Some (s, joined)))
        a.intervals
  ; relations =
      List.filter_map
        (fun (x, y, i) ->
           Option.bind (relation b x y) (fun j ->
             let joined = Interval.join i j in
             if Interval.is_top joined then None else Some (x, y, joined)))
        a.relations
  ; present = List.filter (fun s -> List.exists (same s) b.present) a.present
  }
;;

let negated : Syntax.binary -> Syntax.binary option = function
  | Less -> Some Greater_equal
  | Less_equal -> Some Greater
  | Greater -> Some Less_equal
  | Greater_equal -> Some Less
  | Equal -> Some Not_equal
  | Not_equal -> Some Equal
  | _ -> None
;;

let mirrored : Syntax.binary -> Syntax.binary = function
  | Less -> Greater
  | Less_equal -> Greater_equal
  | Greater -> Less
  | Greater_equal -> Less_equal
  | op -> op
;;

let restriction ~integral (op : Syntax.binary) (other : Interval.t) =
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
;;

let relation_limit = 64
let pair p q (x, y, _) = (same p x && same q y) || (same p y && same q x)

let store t x y related =
  let others = List.filter (fun r -> not (pair x y r)) t.relations in
  if Interval.is_top related
  then { t with relations = others }
  else { t with relations = (x, y, related) :: others }
;;

let strengthen t x y addition =
  let integral = Interval.integral addition in
  let current = Option.value (relation t x y) ~default:(Interval.top ~integral) in
  store
    t
    x
    y
    (Interval.for_values
       ~integral:(Interval.integral current)
       (Interval.meet current addition))
;;

let learn_relation t x y addition =
  if same x y || List.length t.relations >= relation_limit
  then t
  else (
    let before = t in
    let t = strengthen t x y addition in
    let combined = Option.value (relation t x y) ~default:addition in
    let others =
      List.concat_map (fun (p, q, _) -> [ p; q ]) before.relations
      |> List.filter (fun s -> not (same s x || same s y))
    in
    let into =
      List.filter_map (fun z -> Option.map (fun a -> z, a) (relation before z x)) others
    and out_of =
      List.filter_map (fun z -> Option.map (fun b -> z, b) (relation before y z)) others
    in
    let t =
      List.fold_left (fun t (z, a) -> strengthen t z y (Interval.add a combined)) t into
    in
    let t =
      List.fold_left (fun t (z, b) -> strengthen t x z (Interval.add combined b)) t out_of
    in
    List.fold_left
      (fun t (z, a) ->
         List.fold_left
           (fun t (z', b) ->
              if same z z'
              then t
              else strengthen t z z' (Interval.add (Interval.add a combined) b))
           t
           out_of)
      t
      into)
;;

let permitted (e : C.expr) offset = integral e || offset = 0.0

let rec affine t (e : C.expr) =
  match subject_of e with
  | Some s -> Some (Some s, 0.0)
  | None ->
    (match Interval.as_point (interval t e) with
     | Some c -> Some (None, c)
     | None ->
       (match (C.inlined e).node with
        | Binary (Add, a, b) ->
          (match affine t a, affine t b with
           | Some (Some s, c), Some (None, d) | Some (None, d), Some (Some s, c) ->
             Some (Some s, c +. d)
           | _ -> None)
        | Binary (Sub, a, b) ->
          (match affine t a, affine t b with
           | Some (Some s, c), Some (None, d) -> Some (Some s, c -. d)
           | _ -> None)
        | _ -> None))
;;

let constrain t (x : C.expr) op (other : Interval.t) =
  match affine t x with
  | Some (Some subject, offset) when numeric x.typ && permitted x offset ->
    let integral = integral x in
    let shifted =
      if offset = 0.0 then other else Interval.sub other (Interval.point ~integral offset)
    in
    learn t subject (restriction ~integral op shifted)
  | _ -> t
;;

let relate t (l : C.expr) op (r : C.expr) =
  match affine t l, affine t r with
  | Some (Some x, c), Some (Some y, d)
    when numeric l.typ && permitted l c && permitted l d ->
    let integral = integral l in
    learn_relation t x y (restriction ~integral op (Interval.point ~integral (d -. c)))
  | _ -> t
;;

let propagate t =
  List.fold_left
    (fun t (x, y, related) ->
       let integral = Interval.integral related in
       let top = Interval.top ~integral in
       let ix = Option.value (interval_of t x) ~default:top
       and iy = Option.value (interval_of t y) ~default:top in
       let t = learn t x (Interval.add iy related) in
       learn t y (Interval.sub ix related))
    t
    t.relations
;;

let compare_facts t op (l : C.expr) (r : C.expr) =
  let t = mark_present t (strict l @ strict r) in
  let t = relate t l op r in
  let il = interval t l
  and ir = interval t r in
  let t = constrain t l op ir in
  propagate (constrain t r (mirrored op) il)
;;

let transfer t ~from ~onto =
  match subject_of onto with
  | None -> t
  | Some target ->
    let t = if List.exists (same from) t.present then mark_present t [ target ] else t in
    (match interval_of t from with
     | Some i -> learn t target (Interval.for_values ~integral:(integral onto) i)
     | None -> t)
;;

let rec assume t (e : C.expr) truth =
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
         (List.concat_map (fun (_, v) -> strict v) bound))
      bound
  | Let (id, value, body), _ ->
    transfer (assume t body truth) ~from:(Variable id) ~onto:value
  | Apply ({ node = Variable f; _ }, args), _ | Call { helper = f; args; body = None }, _
    ->
    (match
       Option.map
         (fun (parameters, body) -> prove t.helpers parameters body)
         (t.helpers f)
     with
     | Some p when List.length p.parameters = List.length args ->
       let about = if truth then p.when_true else p.when_false in
       let merged =
         { t with
           intervals = about.intervals @ t.intervals
         ; present = about.present @ t.present
         }
       in
       let transferred =
         List.fold_left2
           (fun acc parameter arg -> transfer acc ~from:(Variable parameter) ~onto:arg)
           merged
           p.parameters
           args
       in
       let is_parameter s = List.exists (fun id -> same s (Variable id)) p.parameters in
       { transferred with
         intervals =
           List.filter (fun (s, _) -> not (is_parameter s)) transferred.intervals
       ; present = List.filter (fun s -> not (is_parameter s)) transferred.present
       }
     | _ -> t)
  | _ -> if truth then mark_present t (strict e) else t

and prove helpers parameters body =
  let base = { empty with helpers } in
  let about_parameters t =
    let is_parameter s = List.exists (fun id -> same s (Variable id)) parameters in
    { t with
      intervals = List.filter (fun (s, _) -> is_parameter s) t.intervals
    ; relations = []
    ; present = List.filter is_parameter t.present
    }
  in
  { parameters
  ; when_true = about_parameters (assume base body true)
  ; when_false = about_parameters (assume base body false)
  }
;;

let named names = function
  | Column n -> List.mem n names
  | Variable _ -> false
;;

let drop_columns t names =
  { t with
    intervals = List.filter (fun (s, _) -> not (named names s)) t.intervals
  ; relations =
      List.filter (fun (x, y, _) -> not (named names x || named names y)) t.relations
  ; present = List.filter (fun s -> not (named names s)) t.present
  }
;;

let keep_columns t names =
  let keeps = function
    | Column n -> List.mem n names
    | Variable _ -> true
  in
  { t with
    intervals = List.filter (fun (s, _) -> keeps s) t.intervals
  ; relations = List.filter (fun (x, y, _) -> keeps x && keeps y) t.relations
  ; present = List.filter keeps t.present
  }
;;

let rename_columns t f =
  let rename = function
    | Column n -> Column (f n)
    | Variable _ as v -> v
  in
  { t with
    intervals = List.map (fun (s, i) -> rename s, i) t.intervals
  ; relations = List.map (fun (x, y, i) -> rename x, rename y, i) t.relations
  ; present = List.map rename t.present
  }
;;

let set_column t name interval =
  if Interval.is_top interval
  then t
  else { t with intervals = (Column name, interval) :: without (Column name) t.intervals }
;;
