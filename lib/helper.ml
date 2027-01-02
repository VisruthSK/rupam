module T = Types
module C = Draft
open Scope

let signature (h : helper) copy =
  match copy h.scheme.body with
  | { T.base = Arrow (params, result); _ } -> params, result
  | _ -> invalid_arg "A helper scheme is a function type"
;;

let flag presence = { (T.single Bool) with presence }
let scope copy (h : helper) = copy (flag h.empty)
let retype copy = C.rewrite (fun (e : C.expr) -> C.retype (copy e.typ) e)

let generic_number (t : T.t) =
  match T.repr (T.present t).base with
  | Var { contents = Unbound { kind = Number; _ } } -> true
  | _ -> false
;;

let host_promoted =
  let operand (e : C.expr) =
    match e.node with
    | Convert x when generic_number x.typ || generic_number e.typ -> x
    | _ -> e
  in
  C.rewrite (fun (e : C.expr) ->
    match e.node with
    | Binary
        ( (( Add
           | Sub
           | Mul
           | Mod
           | Div
           | Power
           | Approx
           | Equal
           | Not_equal
           | Less
           | Greater
           | Less_equal
           | Greater_equal ) as op)
        , a
        , b ) -> C.remake e (Binary (op, operand a, operand b))
    | _ -> e)
;;

let at span (h : helper) =
  { h with
    body = C.rewrite (fun (e : C.expr) -> C.respan span e) h.body
  ; requirements =
      List.map (fun (r : Requirement.t) -> { r with origin = span }) h.requirements
  }
;;

let freshen env e =
  match C.binders e with
  | [] -> e
  | bound ->
    let renamed = List.map (fun (id : C.id) -> id.stamp, fresh_id env id.name) bound in
    C.rename
      (fun (id : C.id) -> Option.value (List.assoc_opt id.stamp renamed) ~default:id)
      e
;;

let opened env (h : helper) copy = freshen env (retype copy h.body)

let declared level (h : helper) =
  let params, result = signature h (T.instantiation level h.scheme) in
  List.iter
    (fun (p : T.t) ->
       if T.shape_now p.shape = None then T.restrict [ T.Scalar ] p.shape;
       if T.shape_now p.shape = Some Scalar && T.presence_now p.presence = None
       then T.set_presence p.presence false)
    params;
  params, result
;;

let meaning (h : helper) : (T.t, T.t C.grammar) Core.definition =
  { parameters =
      List.map2 (fun (p : parameter) t -> p.id, t) h.parameters (Scope.parameter_types h)
  ; meaning = h.body
  }
;;

let body env (h : helper) copy args =
  opened env h copy
  |> C.replace (List.map2 (fun (p : parameter) a -> p.id, a) h.parameters args)
;;

let propagates (id : C.id) body =
  not
    (C.exists
       (fun (x : C.expr) ->
          C.mentions [ id ] x
          &&
          match x.node with
          | Variable _
          | Constant _
          | Unary _
          | Convert _
          | Nominal _
          | Invoke _
          | Field _
          | Let _
          | Apply _
          | Use _ -> false
          | Binary (op, _, _) -> op = And || op = Or
          | Builtin (row, _) -> row = Present || row = Absent
          | Absent
          | Column _
          | Reduce _
          | Rowwise _
          | Window _
          | Count
          | If _
          | Coalesce _
          | Require _
          | Halt _
          | Match _
          | Lambda _
          | Construct _
          | Tuple _
          | List _
          | Record _
          | Member _
          | Sequence _
          | Element _
          | Slice _
          | Foreign _
          | Text _
          | Absolute_path _
          | Embedded _ -> true)
       body)
;;

let lifts (h : helper) =
  List.map2
    (fun (t : T.t) (p : parameter) ->
       T.allows t.shape Vector && T.allows t.shape Scalar, propagates p.id h.body)
    (parameter_types h)
    h.parameters
;;

let closed (h : helper) =
  let copy = T.instantiation 1 h.scheme in
  T.unify (scope copy h) (T.optional (T.single Bool));
  copy, fst (signature h copy)
;;
