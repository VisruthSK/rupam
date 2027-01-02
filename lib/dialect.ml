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
       | First | Last -> policy = Skip
       | Fold (Add | Multiply | Least | Greatest) | Defined _ | Count -> true)
  ; missing_if_any = policy = Keep && not (Prelude.reads_missing r)
  }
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

let without_asserts e =
  C.rewrite
    (fun e ->
       match e.node with
       | If (_, value, { node = Halt _; _ }) -> value
       | _ -> e)
    e
;;

let asserts e =
  C.exists
    (fun e ->
       match e.node with
       | Halt _ -> true
       | _ -> false)
    e
;;

let with_asserts e =
  C.rewrite
    (fun e ->
       match e.node with
       | Invoke (_, Some { parameters; meaning }, args) when asserts meaning ->
         lifted (List.map2 (fun (id, _) x -> id, x) parameters args) meaning
       | _ -> e)
    e
;;

let rec staged ~checked (t : C.table) =
  let source : C.source =
    match t.source with
    | Join j ->
      Join
        { j with
          left = staged ~checked j.left
        ; right = staged ~checked j.right
        ; covered = j.covered && checked
        ; relationship =
            (match j.relationship with
             | Some Many_to_many -> j.relationship
             | relationship -> if checked then relationship else None)
        }
    | Bind_rows tables -> Bind_rows (List.map (staged ~checked) tables)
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

let table ~checked t =
  let t = staged ~checked t in
  TransformIR.map_table (if checked then with_asserts else without_asserts) t
;;
