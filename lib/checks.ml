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
  | In_match of
      { call : C.expr
      ; inside : t
      }

and t =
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
  C.remake ~typ:{ like.typ with optional = Some false } like node
;;

let truth like b = bool like (C.Constant (Bool b))

let selected ((decider : C.expr), (selection : C.selection)) =
  let present value =
    if T.is_optional decider.typ
    then bool decider (Coalesce (decider, truth decider value))
    else decider
  in
  let test row =
    C.remake
      ~typ:{ decider.typ with base = T.Bool; optional = Some false }
      decider
      (Builtin (row, [ decider ]))
  in
  match selection with
  | Holds -> decider
  | Fails -> C.remake decider (Unary (Not, decider))
  | Is_missing -> test Absent
  | Is_present -> test Present
  | Not_false -> present true
  | Not_true -> bool decider (Unary (Not, present false))
;;

let rec map f c =
  let condition =
    match c.condition with
    | Int_range x -> Int_range (f x)
    | Int_sum x -> Int_sum (f x)
    | Finite x -> Finite (f x)
    | Date_range x -> Date_range (f x)
    | Whole_range x -> Whole_range (f x)
    | Parsed { text; value; expected } ->
      Parsed { text = f text; value = f value; expected }
    | Condition_present x -> Condition_present (f x)
    | Values_present x -> Values_present (f x)
    | In_domain obligation -> In_domain (Fact.map_obligation f obligation)
    | In_match { call; inside } -> In_match { call = f call; inside = map f inside }
  in
  { condition; rows = List.map f c.rows; groups = List.map (List.map f) c.groups }
;;

let absolute (x : C.expr) =
  let typ = { x.typ with shape = Some Scalar; optional = Some false } in
  let id : C.id = { name = "x"; stamp = -1 } in
  let given = C.remake ~typ x (Variable id) in
  let negative =
    C.remake
      ~typ:{ typ with base = Bool }
      x
      (Binary (Less, given, C.remake ~typ x (Constant (Int Integer.zero))))
  in
  let meaning =
    C.remake ~typ x (If (negative, C.remake ~typ x (Unary (Negate, given)), given))
  in
  C.remake
    x
    (Invoke (Function.named "abs", Some { parameters = [ id, typ ]; meaning }, [ x ]))
;;

let magnitudes (x : C.expr) =
  let absolute = absolute x in
  C.remake ~typ:{ x.typ with base = T.Float } absolute (Convert absolute)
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
  let count = C.remake ~typ:(T.beside like.typ typ) like C.Count
  and zero = C.remake ~typ like (Constant (Int Integer.zero)) in
  C.remake ~typ:(T.beside like.typ (T.single T.Bool)) like (Binary (Greater, count, zero))
;;

let magnitude ~skips values =
  let size (x : C.expr) =
    let size = absolute x in
    if skips && T.is_optional x.typ
    then
      C.remake
        ~typ:(T.present x.typ)
        x
        (Coalesce (size, C.remake ~typ:(T.present x.typ) x (Constant (Int Integer.zero))))
    else size
  in
  match List.map size values with
  | first :: rest ->
    List.fold_left
      (fun (total : C.expr) (x : C.expr) ->
         let typ = if T.is_optional x.typ then x.typ else total.typ in
         C.remake ~typ total (Binary (Add, total, x)))
      first
      rest
  | [] -> invalid_arg "A row has at least one value"
;;

let rec conditions ~each_row ~stops e =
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
        | Convert x | Nominal x | Unary (Negate, x) -> through scope x
        | Builtin (Floor, [ x ]) -> through scope x
        | Invoke (_, Some _, xs) ->
          List.fold_left (fun found x -> through scope x || found) false xs
        | Invoke (f, _, _) ->
          absorb_operands ();
          if Option.is_some (Function.domain f) then in_domain scope e;
          Function.overflows f
        | Builtin (Parse (Date_text, Fails), [ s; _ ]) ->
          absorbed scope s;
          note scope (Parsed { text = s; value = e; expected = Date_text });
          note scope (Date_range e);
          false
        | Builtin (Parse (Date_text, Is_missing), [ s; _ ]) ->
          absorbed scope s;
          note scope (Date_range e);
          false
        | Builtin (Parse (((Primitive_text _ | Stored_value _) as expected), Fails), [ s ])
          ->
          absorbed scope s;
          note scope (Parsed { text = s; value = e; expected });
          false
        | Builtin (Replace _, [ x; _; { node = Lambda (ids, body); _ } ]) ->
          absorbed scope x;
          conditions
            ~each_row:false
            ~stops:(fun e -> stops e && not (C.mentions ids e))
            body
          |> List.iter (fun inside -> note scope (In_match { call = e; inside }));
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
           | Defined { exact = Within_range; _ } when Host.integer x -> false
           | Defined { exact = Within_range; _ } ->
             let typ = { x.typ with shape = Some Scalar } in
             note inside (Finite (C.remake ~typ e (Reduce (Fold Add, Decided Skip, x))));
             false
           | Fold (Add | Multiply) | Defined { exact = From_least | As_given; _ } -> true
           | Fold (Least | Greatest | Either | Both) | First | Last | Count | Distinct ->
             false)
        | Rowwise { values; body } ->
          (match Dialect.rowwise values body with
           | Expression x -> through scope x
           | Reduction (r, decision, item) ->
             List.iter (absorbed scope) values;
             if C.decided decision = Fail
             then
               values
               |> List.filter (fun (x : C.expr) -> T.is_optional x.typ)
               |> List.iter (fun x -> note scope (Condition_present x));
             (match r with
              | Fold Add when Host.integer item ->
                note
                  scope
                  (Int_range (magnitude ~skips:(C.decided decision <> Keep) values));
                false
              | Defined { exact = Within_range; _ } when Host.integer item -> false
              | Defined { exact = Within_range; _ } ->
                let sum = C.remake body (Reduce (Fold Add, Decided Skip, item)) in
                note scope (Finite (C.remake e (Rowwise { values; body = sum })));
                false
              | Fold (Add | Multiply) | Defined { exact = From_least | As_given; _ } ->
                true
              | Fold (Least | Greatest | Either | Both) | First | Last | Count | Distinct
                -> false))
        | Window
            ( ((Ranking { input; decision; _ } | Running { input; decision; _ }) as window)
            , order ) ->
          let inside = whole scope in
          ignore (through inside input);
          if C.decided decision = Fail && T.is_optional input.typ
          then note inside (Values_present input);
          (match window with
           | Running _ when Host.integer input ->
             let input = magnitudes input in
             let total = C.Running { average = false; input; decision } in
             note
               scope
               (Int_range
                  (C.remake ~typ:{ e.typ with base = T.Float } e (Window (total, order))))
           | Running _ ->
             let total = C.Running { average = false; input; decision } in
             note scope (Finite (C.remake e (Window (total, order))))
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
    let some_absent = C.remake absent (Reduce (Fold Either, Decided Skip, absent)) in
    C.remake absent (Unary (Not, some_absent))
  in
  ignore (visit { each_row; within_rows = []; within_groups = [] } e);
  List.rev !found
;;

let domain_conditions ~stops (grid : C.grid) =
  let present (like : C.expr) name =
    let typ = T.optional (T.beside like.typ (T.single T.Bool)) in
    let column = C.remake ~typ like (Column name) in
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
