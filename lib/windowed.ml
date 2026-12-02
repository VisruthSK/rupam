module C = TransformIR

let total e =
  not
    (Host.risky e
     || C.exists
          (fun (e : C.expr) ->
             match e.node with
             | Require _ | Convert _ -> true
             | _ -> false)
          e)
;;

let rowwise_step : C.step -> bool = function
  | Filter x -> not (C.reduces x)
  | Mutate { value; by; _ } -> by = [] && not (C.reduces value)
  | Arrange keys -> List.for_all (fun (x, _) -> total x && not (C.reduces x)) keys
  | Select _ | Rename _ | Take _ | Assert_key _ -> true
  | Summarize _ | Distinct _ | Pivot_longer _ | Pivot_wider _ -> false
;;

let rowwise (table : C.table) =
  (match table.source with
   | Read _ | Load _ | Bound _ -> true
   | Join _ -> false)
  && List.for_all (fun (s : C.stage) -> rowwise_step s.step) table.stages
;;

let computed (table : C.table) =
  List.fold_left
    (fun computed (s : C.stage) ->
       match s.step with
       | Mutate { name; _ } -> name :: List.filter (( <> ) name) computed
       | Rename changes ->
         List.map
           (fun name ->
              Option.fold
                ~none:name
                ~some:fst
                (List.find_opt (fun (_, old) -> old = name) changes))
           computed
       | Select columns -> List.filter (fun n -> List.mem n columns) computed
       | Filter _
       | Arrange _
       | Take _
       | Assert_key _
       | Summarize _
       | Distinct _
       | Pivot_longer _
       | Pivot_wider _ -> computed)
    []
    table.stages
;;

module Names = Set.Make (String)

let referenced e = Names.of_list (C.columns e)

let needed (table : C.table) =
  let step need (s : C.stage) =
    match need, s.step with
    | None, _ -> None
    | Some need, Filter x -> Some (Names.union need (referenced x))
    | Some need, Mutate { name; value; by } ->
      Some
        (Names.union
           (Names.remove name need)
           (Names.union (referenced value) (Names.of_list by)))
    | Some need, (Select _ | Take _) -> Some need
    | Some need, Rename changes ->
      Some
        (Names.map
           (fun name ->
              Option.fold
                ~none:name
                ~some:snd
                (List.find_opt (fun (fresh, _) -> fresh = name) changes))
           need)
    | Some _, Summarize { by; measures } ->
      Some
        (List.fold_left
           (fun need (_, x) -> Names.union need (referenced x))
           (Names.of_list by)
           measures)
    | Some need, Arrange keys ->
      Some (List.fold_left (fun need (x, _) -> Names.union need (referenced x)) need keys)
    | Some need, Assert_key columns -> Some (Names.union need (Names.of_list columns))
    | Some _, (Distinct _ | Pivot_longer _ | Pivot_wider _) -> None
  in
  match table.source with
  | Join _ -> None
  | Read _ | Load _ | Bound _ ->
    Option.map
      Names.elements
      (List.fold_left step (Some (Names.of_list (C.names table))) (List.rev table.stages))
;;
