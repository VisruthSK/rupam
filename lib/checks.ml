module T = Ground
module C = Program

type condition =
  | Int_range of C.expr
  | Int_sum of C.expr
  | Finite of C.expr
  | Date_range of C.expr
  | Whole_range of C.expr
  | Parsed of
      { text : C.expr
      ; value : C.expr
      ; expected : Prelude.parsed
      }
  | Condition_present of C.expr
  | Values_present of C.expr
  | In_domain of Ground.t Fact.obligation

type t =
  { condition : condition
  ; rows : C.expr list
  ; groups : C.expr list list
  }

type scope =
  { each_row : bool
  ; within_rows : C.expr list
  ; within_groups : C.expr list list
  }

let bool (like : C.expr) node =
  { like with C.typ = { like.typ with optional = Some false }; node }
;;

let truth like b = bool like (C.Constant (Bool b))

let selected ((decider : C.expr), (selection : C.selection)) =
  let present value =
    if T.is_optional decider.typ
    then bool decider (Coalesce (decider, truth decider value))
    else decider
  in
  let test row =
    { decider with
      C.typ = { decider.typ with base = T.Bool; optional = Some false }
    ; node = Builtin (row, [ decider ])
    }
  in
  match selection with
  | Holds -> decider
  | Fails -> { decider with node = Unary (Not, decider) }
  | Is_missing -> test Absent
  | Is_present -> test Present
  | Not_false -> present true
  | Not_true -> bool decider (Unary (Not, present false))
;;

let at rows scope = { scope with within_rows = scope.within_rows @ rows }

(* A reduction reads whole groups, wherever the rows that asked for it are. *)
let whole scope =
  match scope.within_rows with
  | [] -> { scope with each_row = true }
  | rows ->
    { each_row = true; within_rows = []; within_groups = scope.within_groups @ [ rows ] }
;;

let into scope : _ C.demand -> scope = function
  | Same_rows | Matched _ -> scope
  | Selected decisions -> at (List.map selected decisions) scope
  | Whole_group -> whole scope
;;

let rec differs_by_row (e : C.expr) =
  match e.node with
  | Column _ | Window _ -> true
  | Reduce _ | Count -> false
  | _ -> List.exists differs_by_row (C.children e)
;;

let has_rows (like : C.expr) =
  let typ = T.single T.Int in
  let count = { like with C.typ = T.column typ; node = C.Count }
  and zero = { like with C.typ; node = Constant (Int Integer.zero) } in
  { like with typ = T.column (T.single T.Bool); node = Binary (Greater, count, zero) }
;;

let conditions ~each_row ~stops e =
  let found = ref [] in
  let note scope condition =
    found
    := { condition; rows = scope.within_rows; groups = scope.within_groups } :: !found
  in
  (* [visit] says whether the value can be infinite or NaN. With [hidden], what reads
     it can turn such a value into an ordinary one, so it is verified here. *)
  let rec visit ?(hidden = true) scope (e : C.expr) =
    let absorbed scope x = ignore (visit scope x) in
    let through scope x = visit ~hidden:false scope x in
    let operands () = List.map (fun (demand, x) -> into scope demand, x) (C.operands e) in
    let absorb_operands () =
      List.iter (fun (scope, x) -> absorbed scope x) (operands ())
    in
    let overflows =
      if stops e
      then false
      else (
        match e.node with
        | Column _ | Variable _ | Constant _ | Absent | Count | Absolute_path _ -> false
        | If _ | Coalesce _ ->
          (match operands () with
           | [] -> false
           | (scope, decider) :: sides ->
             absorbed scope decider;
             List.fold_left (fun found (scope, x) -> through scope x || found) false sides)
        | Let (id, v, body) -> through scope (C.substitute id v body)
        | Lift (bound, body) -> through scope (Dialect.lifted bound body)
        | Call { inline; _ } -> through scope inline
        | Convert x when T.scalar x.typ = Float && T.scalar e.typ = Int ->
          absorbed scope x;
          note scope (Whole_range x);
          false
        | Convert x | Unary (Negate, x) -> through scope x
        | Builtin ((Abs | Floor | Ceiling | Trunc | Round), [ x ]) -> through scope x
        | Builtin ((Sqrt | Log | Log2 | Log10), [ x ]) ->
          absorbed scope x;
          in_domain scope e;
          false
        | Builtin (Exp, [ x ]) ->
          absorbed scope x;
          true
        | Builtin (Parse (Date_text, Fails), [ s; _ ]) ->
          absorbed scope s;
          note scope (Parsed { text = s; value = e; expected = Date_text });
          note scope (Date_range e);
          false
        | Builtin (Parse (Date_text, Is_missing), [ s; _ ]) ->
          absorbed scope s;
          note scope (Date_range e);
          false
        | Builtin (Parse ((Primitive_text _ as expected), Fails), [ s ]) ->
          absorbed scope s;
          note scope (Parsed { text = s; value = e; expected });
          false
        | Binary ((And | Or), _, _) ->
          absorb_operands ();
          false
        | Binary (((Add | Sub | Mul) as op), a, b) ->
          (match T.scalar e.typ with
           | Float ->
             ignore (through scope a);
             ignore (through scope b);
             true
           | Int when Host.integer a && Host.integer b ->
             absorbed scope a;
             absorbed scope b;
             note scope (Int_range e);
             false
           | Date ->
             absorbed scope a;
             absorbed scope b;
             if op <> Mul then note scope (Date_range e);
             false
           | _ ->
             absorbed scope a;
             absorbed scope b;
             false)
        | Binary (((Div | Mod | Power) as op), a, b) ->
          absorbed scope a;
          absorbed scope b;
          in_domain scope e;
          op <> Mod
        | Require x ->
          absorbed scope x;
          note scope (Condition_present x);
          false
        | Reduce (r, decision, x) ->
          let inside = whole scope in
          absorbed inside x;
          if C.decided decision = Fail && T.is_optional x.typ
          then note inside (Values_present x);
          (match r with
           | Fold Add when Host.integer x ->
             let missing_wins = C.decided decision = Keep && T.is_optional x.typ in
             note
               (if missing_wins then at [ none_absent x ] inside else inside)
               (Int_sum x);
             false
           | Fold (Add | Multiply) | Mean | Median | Var | Sd -> true
           | Fold (Least | Greatest | Either | Both) | First | Last | Count | Distinct ->
             false)
        | Window ((Ranking { input; decision; _ } | Running { input; decision; _ }), _) ->
          let inside = whole scope in
          ignore (through inside input);
          if C.decided decision = Fail && T.is_optional input.typ
          then note inside (Values_present input);
          (match e.node with
           | Window (Running _, _) when Host.integer input -> note inside (Int_sum input)
           | Window (Running _, _) ->
             let typ = { input.typ with shape = Some Scalar } in
             note
               inside
               (Finite { e with typ; node = Reduce (Fold Add, Decided Skip, input) })
           | _ -> ());
          false
        | _ ->
          absorb_operands ();
          false)
    in
    if hidden && overflows && T.scalar e.typ = Float
    then (
      note scope (Finite e);
      false)
    else overflows
  and in_domain scope e =
    let check obligation =
      let once = not (differs_by_row (Fact.violation obligation)) in
      let scope = if scope.each_row && once then at [ has_rows e ] scope else scope in
      note scope (In_domain obligation)
    in
    List.iter check (Fact.unproven e)
  and none_absent (x : C.expr) =
    let absent = selected (x, Is_missing) in
    let some_absent = { absent with node = Reduce (Fold Either, Decided Skip, absent) } in
    { absent with node = Unary (Not, some_absent) }
  in
  ignore (visit { each_row; within_rows = []; within_groups = [] } e);
  List.rev !found
;;

let domain_conditions ~stops (grid : C.grid) =
  let present (like : C.expr) name =
    let typ = T.optional (T.column (T.single T.Bool)) in
    let column = { like with C.typ; node = Column name } in
    bool column (Unary (Not, bool column (Builtin (Absent, [ column ]))))
  in
  C.grid_expressions grid
  |> List.filter C.reads_rows
  |> List.concat_map (fun values ->
    let kept = if grid.present then List.map (present values) grid.within else [] in
    (match C.computed_domain values with
     | Some (Domain_range (first, last)) -> [ first; last ]
     | Some (Domain_items items) -> items
     | None -> invalid_arg "A computed domain is a range or list")
    |> List.concat_map (conditions ~each_row:false ~stops)
    |> List.map (fun c -> { c with rows = kept @ c.rows }))
;;
