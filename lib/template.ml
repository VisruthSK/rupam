open Syntax

type expansion =
  { tables : (string * Syntax.expr) list
  ; closure : Scope.env
  ; body : Syntax.expr
  }

let expands (env : Scope.env) name =
  match Scope.lookup env name with
  | Some (Table_function _) -> true
  | Some _ -> false
  | None ->
    Verb.find name <> None
    || Source.column_names name
    ||
      (match List.assoc_opt name env.library with
      | Some (Table_function _) -> true
      | _ -> false)
;;

let defines env (params : Syntax.parameter list) body =
  let parameter name = List.exists (fun (p : Syntax.parameter) -> p.name = name) params in
  let found = ref false in
  Syntax.iter
    (fun x ->
       match x.form with
       | (Call ({ form = Name (Bare, n); _ }, _) | Pipe (_, { form = Name (Bare, n); _ }))
         when (not (parameter n)) && expands env n -> found := true
       | _ -> ())
    body;
  !found
;;

let rec gives_table (env : Scope.env) (body : Syntax.expr) =
  match body.form with
  | Local (_, _, body) -> gives_table env body
  | Call ({ form = Name (Bare, n); _ }, _)
  | Pipe (_, { form = Name (Bare, n) | Call ({ form = Name (Bare, n); _ }, _); _ }) ->
    (match Scope.lookup env n with
     | Some (Table_function t) -> t.gives_table
     | Some _ -> false
     | None ->
       (match List.assoc_opt n env.library with
        | Some (Table_function t) -> t.gives_table
        | _ -> Verb.find n <> None || Source.mem n || n = "Table"))
  | _ -> true
;;

let at span (template : Scope.template) =
  let rec placed (x : Syntax.expr) = { (Syntax.map placed x) with span } in
  { template with body = placed template.body }
;;

let tables params body =
  let tables = ref [] in
  Syntax.iter
    (fun x ->
       match x.form with
       | Pipe ({ form = Name (Bare, p); _ }, _) -> tables := p :: !tables
       | Call ({ form = Name (Bare, n); _ }, (None, { form = Name (Bare, p); _ }) :: _)
         when Source.column_names n -> tables := p :: !tables
       | _ -> ())
    body;
  List.filter (fun p -> List.mem p !tables) params
;;

let define env (params : Syntax.parameter list) (body : Syntax.expr) : Scope.template =
  let annotate (p : Syntax.parameter) (body : Syntax.expr) =
    match p.annotation with
    | None -> body
    | Some a ->
      let var = { body with form = Name (Bare, p.name) } in
      { body with form = Local (p.name, { body with form = Annotated (var, a) }, body) }
  in
  let packs, params = List.partition (fun (p : Syntax.parameter) -> p.pack) params in
  let pack : Scope.pack option =
    match packs with
    | [] -> None
    | [ { name; annotation = None; _ } ] -> Some { name; columns = Any_columns }
    | [ { name; annotation = Some (Arow ([], Some _)); _ } ] ->
      Some { name; columns = Named_columns }
    | _ ->
      Diagnostic.fail
        ~span:body.span
        Unsupported_feature
        "This function has more than one pack, or a pack whose type is not one of \
         columns. Write one pack: `...keys` for any columns, or `...names: {...new}` for \
         columns with new names"
  in
  let names = List.map (fun (p : Syntax.parameter) -> p.name) params in
  let body = List.fold_right annotate params body in
  { params = names
  ; pack
  ; tables = tables names body
  ; gives_table = gives_table env body
  ; body
  ; closure = env
  }
;;

type given =
  | Argument of Syntax.expr
  | Column of Syntax.expr
  | Named_column of
      { column : string
      ; value : Syntax.expr
      }

type packed =
  { label : Syntax.argument option
  ; written : Syntax.expr
  ; value : Syntax.expr
  }

let takes_names (callee : Syntax.expr) names =
  match callee.form with
  | Name (Bare, n) -> List.mem_assoc n names || Verb.find n <> Some Filter
  | _ -> true
;;

let element { label; value; written } =
  match label with
  | Some label ->
    Named_column { column = Syntax.label_name (Syntax.argument_label label); value }
  | None -> Column written
;;

let rec substitute names pack (x : Syntax.expr) =
  let go = substitute names pack in
  let packed n =
    Option.bind pack (fun (p, given) -> if p = n then Some given else None)
  in
  let defined n = List.mem_assoc n names in
  let spread callee (label, (argument : Syntax.expr)) =
    match label, argument.form with
    | None, Spread { form = Name (Bare, n); _ } when packed n <> None ->
      List.map (fun { label; written; _ } -> label, written) (Option.get (packed n))
    | None, Spread { form = Name _; _ } -> [ None, argument ]
    | ( None
      , Spread
          { form =
              Call
                ( { form = Name (Bare, "map"); _ }
                , [ (None, { form = Name (Bare, n); _ }); (None, f) ] )
          ; _
          } )
      when (not (defined "map")) && packed n <> None ->
      let item, body =
        match f.form with
        | Lambda ([ item ], body) -> item, body
        | _ ->
          Diagnostic.fail
            ~span:f.span
            Wrong_arguments
            (Printf.sprintf
               "`map` over the pack `%s` needs a function of one column. Write \
                `...map(%s, fn(k) k.value)`"
               n
               n)
      in
      let mapped given =
        ( (if takes_names callee names then given.label else None)
        , substitute ((item, element given) :: names) pack body )
      in
      List.map mapped (Option.get (packed n))
    | _ -> [ label, go argument ]
  in
  match x.form with
  | Field ({ form = Name (Bare, n); _ }, field) when defined n ->
    (match List.assoc n names, field with
     | Named_column { column; _ }, "column" -> { x with form = Name (Column, column) }
     | Named_column { value; _ }, "value" -> value
     | Named_column _, _ ->
       Diagnostic.fail
         ~span:x.span
         Unknown_name
         (Printf.sprintf
            "`%s` is a column of a pack, which has no field `%s`. Write `%s.column` or \
             `%s.value`"
            n
            field
            n
            n)
     | Column (given : Syntax.expr), ("column" | "value") ->
       let written = Format.expression given in
       Diagnostic.fail
         ~span:given.span
         Wrong_arguments
         (Printf.sprintf
            "`%s` has no name, but this function reads `%s.%s`, which only a named \
             column has. Write `new_name := %s`"
            written
            n
            field
            written)
     | (Argument given | Column given), _ -> { x with form = Field (given, field) })
  | Name (Bare, n) when defined n ->
    (match List.assoc n names with
     | Argument given | Column given -> given
     | Named_column _ ->
       Diagnostic.fail
         ~span:x.span
         Wrong_arguments
         (Printf.sprintf
            "`%s` is a name and a value, so it is not a value itself. Write `%s.column` \
             for the column with that name, or `%s.value` for what was given"
            n
            n
            n))
  | Name (Bare, n) when packed n <> None ->
    let column { label; written = (x : Syntax.expr); _ } =
      match label with
      | None ->
        ignore (Verbs.column_name x);
        x
      | Some label ->
        Diagnostic.fail
          ~span:x.span
          Wrong_arguments
          (Printf.sprintf
             "`%s` is a new name, but this function uses the columns in `%s` as they \
              are. Write `%s`"
             (Syntax.label_name (Syntax.argument_label label))
             n
             (Format.expression x))
    in
    { x with form = List (List.map column (Option.get (packed n))) }
  | Pipe (t, { form = Call (({ form = Name (Bare, n); _ } as f), args); _ })
    when args <> []
         && (not (defined n))
         && Verb.find n = Some Filter
         && List.concat_map (spread f) args = [] -> go t
  | Call (f, args) -> { x with form = Call (go f, List.concat_map (spread f) args) }
  | Lambda (params, _)
    when List.exists (fun p -> List.mem_assoc p names || packed p <> None) params -> x
  | _ -> Syntax.map go x
;;

let expand (caller : Scope.env) (template : Scope.template) named rest =
  let tables, deferred =
    List.partition
      (fun (p, _) -> List.mem p template.tables)
      (List.combine template.params named)
  in
  let aliases = ref [] in
  let rec hygienic (x : Syntax.expr) =
    match x.form with
    | Name (Bare, n) when List.mem_assoc n caller.names ->
      let alias = Scope.alias n in
      if not (List.mem_assoc alias !aliases)
      then aliases := (alias, List.assoc n caller.names) :: !aliases;
      { x with form = Name (Bare, alias) }
    | _ -> Syntax.map hygienic x
  in
  let deferred = List.map (fun (p, x) -> p, Argument (hygienic x)) deferred in
  let packed =
    List.map (fun (label, written) -> { label; written; value = hygienic written }) rest
  in
  { tables
  ; closure =
      List.fold_left
        (fun env (alias, binding) -> Scope.bind env alias binding)
        template.closure
        !aliases
  ; body =
      substitute
        deferred
        (Option.map (fun (p : Scope.pack) -> p.name, packed) template.pack)
        template.body
  }
;;
