module C = TransformIR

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
       | Fold (Add | Multiply | Least | Greatest) | Mean | Median | Var | Sd | Count ->
         true)
  ; missing_if_any = policy = Keep && not (Prelude.reads_missing r)
  }
;;

let lifted bound body =
  List.fold_left (fun body ((id : C.id), value) -> C.substitute id value body) body bound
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
