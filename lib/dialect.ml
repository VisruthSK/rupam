module C = Program

type reduction =
  { reduction : Prelude.reduction
  ; input : C.expr
  ; policy : C.policy
  ; require_present : bool
  ; drop_missing : bool
  ; missing_if_any : bool
  }

let reduction ~checked r decision input =
  let policy = C.decided decision in
  { reduction = r
  ; input
  ; policy
  ; require_present = checked && policy = Fail
  ; drop_missing =
      (match (r : Prelude.reduction) with
       | Fold (Either | Both) | Distinct -> policy <> Keep
       | Defined { exact = Read_at_a_place _; _ } -> policy = Skip
       | Fold (Add | Multiply | Least | Greatest) | Defined _ | Count -> true)
  ; missing_if_any = policy = Keep && not (Prelude.reads_missing r)
  }
;;

type window =
  { native : Window_function.native
  ; input : C.expr
  ; args : C.expr list
  ; decision : Ground.t C.decision
  }

let window (w : C.window) =
  match w with
  | Called { f; input; args; decision } ->
    Some { native = Window_function.native f; input; args; decision }
  | So_far { reduction; input; decision } ->
    Option.map
      (fun native -> { native; input; args = []; decision })
      (Window_function.so_far reduction)
  | Read { input; offset } ->
    let steps, f =
      match offset.node with
      | Constant (Int n | Number n) when Integer.compare n Integer.zero > 0 ->
        n, Window_function.lead
      | Constant (Int n | Number n) -> Integer.neg n, Window_function.lag
      | _ -> invalid_arg "A position moves by a constant"
    in
    let native = Window_function.native f in
    let args = [ C.remake offset (Constant (Int steps)) ] in
    Some { native; input; args; decision = Decided Keep }
  | Position | Rank | Ranking _ -> None
;;

let accumulates : C.window -> bool = function
  | Called { f; _ } ->
    (match Window_function.kind f with
     | Adds_up _ -> true
     | Reads_a_row -> false)
  | So_far _ -> true
  | Read _ | Position | Rank | Ranking _ -> false
;;

let replace_input x : C.window -> C.window = function
  | Called c -> Called { c with input = x }
  | So_far s -> So_far { s with input = x }
  | Read r -> Read { r with input = x }
  | Ranking r -> Ranking { r with input = x }
  | (Position | Rank) as w -> w
;;

let form { input; decision; _ } (forms : Window_function.forms) =
  if not (Ground.is_optional input.typ)
  then forms.present
  else (
    match C.decided decision with
    | Keep -> forms.keeps
    | Skip | Fail -> forms.skips)
;;

let lifted bound body =
  List.fold_left (fun body ((id : C.id), value) -> C.substitute id value body) body bound
;;

type rowwise =
  | Reduction of Prelude.reduction * Ground.t C.decision * C.expr
  | Expression of C.expr

let rowwise values (body : C.expr) =
  let columnar =
    match values with
    | (first : C.expr) :: _ -> first.typ.shape
    | [] -> invalid_arg "A row has at least one value"
  in
  let raised (e : C.expr) =
    if
      e.typ.shape = Some Scalar
      && List.exists (fun x -> C.shape x = Columnar) (C.children e)
    then C.remake ~typ:{ e.typ with shape = columnar } e e.node
    else e
  in
  let rec whole (e : C.expr) =
    match e.node with
    | Reduce (r, decision, x) ->
      let item = C.remake x (Column C.row_value) in
      C.remake
        ~typ:{ e.typ with shape = columnar }
        e
        (Rowwise
           { values = List.map (fun value -> at value x) values
           ; body = C.remake e (Reduce (r, decision, item))
           })
    | _ -> unfolded whole e
  and at value (e : C.expr) =
    match e.node with
    | Column name when name = C.row_value -> value
    | Reduce _ -> whole e
    | _ -> unfolded (at value) e
  and unfolded visit (e : C.expr) =
    match e.node with
    | Count -> C.remake e (Constant (Int (Integer.of_int (List.length values))))
    | Let (id, value, body) -> visit (C.substitute id value body)
    | Lift (bound, body) -> visit (lifted bound body)
    | Call { inline; _ } -> visit inline
    | _ -> raised (C.map visit e)
  in
  match body.node with
  | Reduce (r, decision, ({ node = Column _; _ } as item)) -> Reduction (r, decision, item)
  | _ -> Expression (whole body)
;;

let rec table ~checked (t : C.table) =
  let source : C.source =
    match t.source with
    | Join j ->
      Join
        { j with
          left = table ~checked j.left
        ; right = table ~checked j.right
        ; covered = j.covered && checked
        ; relationship =
            (match j.relationship with
             | Some Many_to_many -> j.relationship
             | relationship -> if checked then relationship else None)
        }
    | Bind_rows tables -> Bind_rows (List.map (table ~checked) tables)
    | (Read _ | Load _ | Bound _ | Rows _) as source -> source
  in
  let kept (s : C.stage) =
    match s.step with
    | Assert_key _ | Assert_present _ | Assert_total _ | Assert_cutoff _ | Validate _ ->
      checked
    | _ -> true
  in
  { t with source; stages_rev = List.filter kept t.stages_rev }
;;
