module C = TransformIR
module T = Types

type subject =
  | Column of string
  | Variable of C.id

type t =
  { intervals : (subject * Interval.t) list
  ; present : subject list
  }

type proposition =
  { parameters : C.id list
  ; when_true : t
  ; when_false : t
  ; requires : (C.id * Interval.t) list
  }

let same a b =
  match a, b with
  | Column a, Column b -> String.equal a b
  | Variable a, Variable b -> a.C.stamp = b.C.stamp
  | _ -> false
;;

let empty = { intervals = []; present = [] }

let of_columns columns =
  { empty with intervals = List.map (fun (n, i) -> Column n, i) columns }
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

let rec subject_of (e : C.expr) =
  match e.node with
  | Column n -> Some (Column n)
  | Variable id -> Some (Variable id)
  | Convert x -> subject_of x
  | _ -> None
;;

let integral (e : C.expr) =
  match T.repr (T.present e.typ) with
  | T.Int -> true
  | _ -> false
;;

let rec interval t (e : C.expr) =
  let integral = integral e in
  let top = Interval.top ~integral in
  let known = Option.bind (subject_of e) (interval_of t) |> Option.value ~default:top in
  let computed =
    match e.node with
    | Constant (Int i) -> Interval.point ~integral (Int64.to_float i)
    | Constant (Float f) -> Interval.point ~integral f
    | Constant (Number s) ->
      (match Float.of_string_opt s with
       | Some f -> Interval.point ~integral f
       | None -> top)
    | Unary (Negate, a) -> Interval.negate (interval t a)
    | Binary (Add, a, b) -> Interval.add (interval t a) (interval t b)
    | Binary (Sub, a, b) -> Interval.sub (interval t a) (interval t b)
    | Binary (Mul, a, b) -> Interval.mul (interval t a) (interval t b)
    | Builtin (Abs, [ a ]) -> Interval.abs (interval t a)
    | Convert a -> Interval.to_float (interval t a)
    | _ -> top
  in
  Interval.for_values ~integral (Interval.meet known computed)
;;

let rec strict (e : C.expr) =
  match e.node with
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
  { intervals =
      List.filter_map
        (fun (s, i) ->
           Option.bind (interval_of b s) (fun j ->
             let joined = Interval.join i j in
             if Interval.is_top joined then None else Some (s, joined)))
        a.intervals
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

let constrain t (x : C.expr) op (other : Interval.t) =
  match subject_of x with
  | Some subject when T.numeric (T.present x.typ) ->
    learn t subject (restriction ~integral:(integral x) op other)
  | _ -> t
;;

let compare_facts t op (l : C.expr) (r : C.expr) =
  let t = mark_present t (strict l @ strict r) in
  let il = interval t l
  and ir = interval t r in
  let t = constrain t l op ir in
  constrain t r (mirrored op) il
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

let rec assume ?propositions t (e : C.expr) truth =
  let assume t e truth = assume ?propositions t e truth in
  match e.node, truth with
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
  | Apply ({ node = Variable f; _ }, args), _ ->
    (match Option.bind propositions (fun lookup -> lookup f) with
     | Some p when List.length p.parameters = List.length args ->
       let about = if truth then p.when_true else p.when_false in
       let merged =
         { intervals = about.intervals @ t.intervals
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
       { intervals =
           List.filter (fun (s, _) -> not (is_parameter s)) transferred.intervals
       ; present = List.filter (fun s -> not (is_parameter s)) transferred.present
       }
     | _ -> t)
  | _ -> if truth then mark_present t (strict e) else t
;;

let prove ?propositions parameters body =
  let about_parameters t =
    let is_parameter s = List.exists (fun id -> same s (Variable id)) parameters in
    { intervals = List.filter (fun (s, _) -> is_parameter s) t.intervals
    ; present = List.filter is_parameter t.present
    }
  in
  { parameters
  ; when_true = about_parameters (assume ?propositions empty body true)
  ; when_false = about_parameters (assume ?propositions empty body false)
  ; requires = []
  }
;;

let named names = function
  | Column n -> List.mem n names
  | Variable _ -> false
;;

let drop_columns t names =
  { intervals = List.filter (fun (s, _) -> not (named names s)) t.intervals
  ; present = List.filter (fun s -> not (named names s)) t.present
  }
;;

let keep_columns t names =
  let keeps = function
    | Column n -> List.mem n names
    | Variable _ -> true
  in
  { intervals = List.filter (fun (s, _) -> keeps s) t.intervals
  ; present = List.filter keeps t.present
  }
;;

let rename_columns t f =
  let rename = function
    | Column n -> Column (f n)
    | Variable _ as v -> v
  in
  { intervals = List.map (fun (s, i) -> rename s, i) t.intervals
  ; present = List.map rename t.present
  }
;;

let set_column t name interval =
  if Interval.is_top interval
  then t
  else { t with intervals = (Column name, interval) :: without (Column name) t.intervals }
;;
