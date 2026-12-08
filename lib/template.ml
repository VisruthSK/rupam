open Syntax

type expansion =
  { tables : (string * Syntax.expr) list
  ; closure : Scope.env
  ; body : Syntax.expr
  }

let defines body =
  let found = ref false in
  Syntax.iter
    (fun x ->
       match x.form with
       | Call ({ form = Name (Bare, n); _ }, _) when Verb.find n <> None -> found := true
       | _ -> ())
    body;
  !found
;;

let piped params body =
  let piped = ref [] in
  Syntax.iter
    (fun x ->
       match x.form with
       | Pipe ({ form = Name (Bare, p); _ }, _) -> piped := p :: !piped
       | _ -> ())
    body;
  List.filter (fun p -> List.mem p !piped) params
;;

let define env (params : Syntax.parameter list) (body : Syntax.expr) : Scope.template =
  let annotate (p : Syntax.parameter) (body : Syntax.expr) =
    match p.annotation with
    | None -> body
    | Some a ->
      let var = { body with form = Name (Bare, p.name) } in
      { body with form = Local (p.name, { body with form = Annotated (var, a) }, body) }
  in
  let names = List.map (fun (p : Syntax.parameter) -> p.name) params in
  let body = List.fold_right annotate params body in
  { params = names; tables = piped names body; body; closure = env }
;;

let rec substitute names (x : Syntax.expr) =
  match x.form with
  | Name (Bare, n) when List.mem_assoc n names -> List.assoc n names
  | Lambda (params, _) when List.exists (fun p -> List.mem_assoc p names) params -> x
  | _ -> Syntax.map (substitute names) x
;;

let expand (caller : Scope.env) (template : Scope.template) arguments =
  let tables, deferred =
    List.partition
      (fun (p, _) -> List.mem p template.tables)
      (List.combine template.params arguments)
  in
  let aliases = ref [] in
  let rec hygienic (x : Syntax.expr) =
    match x.form with
    | Name (Bare, n) when List.mem_assoc n caller.names ->
      let alias = "\xc2\xb7" ^ n in
      if not (List.mem_assoc alias !aliases)
      then aliases := (alias, List.assoc n caller.names) :: !aliases;
      { x with form = Name (Bare, alias) }
    | _ -> Syntax.map hygienic x
  in
  let deferred = List.map (fun (p, x) -> p, hygienic x) deferred in
  { tables
  ; closure =
      List.fold_left
        (fun env (alias, binding) -> Scope.bind env alias binding)
        template.closure
        !aliases
  ; body = substitute deferred template.body
  }
;;
