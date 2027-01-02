let fail = Diagnostic.fail

let placed span callee names args =
  let named = function
    | Some (Syntax.Configures (Plain name)), x when List.mem name names ->
      Either.Left (name, x)
    | other -> Right other
  in
  match List.partition_map named args with
  | [], _ -> args
  | given, others ->
    let unnamed = List.filter (fun (label, _) -> label = None) others in
    let first = List.filteri (fun place _ -> place < List.length unnamed) names in
    let labelled = List.filter (fun (label, _) -> label <> None) others in
    let rec in_order named_yet = function
      | [] -> ()
      | ((None, (x : Syntax.expr)) : Syntax.argument option * Syntax.expr) :: _
        when named_yet ->
        fail
          ~span:x.span
          Wrong_arguments
          (Printf.sprintf
             "This argument of `%s` has no name, but it follows one that has. Write the \
              arguments without names first"
             callee)
      | arg :: rest -> in_order (named_yet || Either.is_left (named arg)) rest
    in
    in_order false args;
    List.iteri
      (fun place (name, (x : Syntax.expr)) ->
         if
           List.mem name first
           || List.exists
                (fun (other, _) -> other = name)
                (List.filteri (fun i _ -> i < place) given)
         then
           fail
             ~span:x.span
             Wrong_arguments
             (Printf.sprintf
                "`%s` already has a value for `%s`. Leave one out"
                callee
                name))
      given;
    let rest = List.filteri (fun place _ -> place >= List.length unnamed) names in
    let value name =
      match List.assoc_opt name given with
      | Some x -> None, x
      | None ->
        fail
          ~span
          Wrong_arguments
          (Printf.sprintf
             "`%s` has no value for its argument `%s`. Write `%s = ...`"
             callee
             name
             name)
    in
    labelled @ unnamed @ List.map value rest
;;
