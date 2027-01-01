open Syntax
module T = Types
module C = Draft

type rows =
  | Nonempty
  | Possibly_empty

type context =
  { expression :
      ?missing:C.policy
      -> ?hidden:string list
      -> ?earlier:(string * C.expr) list
      -> rows:rows
      -> C.table
      -> Syntax.expr
      -> C.expr
  ; facts : C.table -> Types.t Fact.t
  ; table : Syntax.expr -> C.table
  ; missing : C.policy option
  ; group_missing : C.policy option
  ; scalar : Syntax.expr -> C.expr
  ; constant : Syntax.expr -> C.constant option
  ; levels : C.table -> string -> string list
  }

type arguments = (Syntax.argument option * Syntax.expr) list

let fail = Scope.fail
let make = Terms.make
let distinct xs = List.length xs = List.length (List.sort_uniq compare xs)

let join_keys =
  " needs by = key, by = (left_key == right_key), or a vector of these, like by = [name, \
   age]"
;;

let column span (t : C.table) name = Terms.column 1 span (C.row t) name

let rec held_in_cell span (typ : T.t) =
  let refused message = fail span Unsupported_column_type message in
  let part (typ : T.t) =
    match T.repr typ.base with
    | Enum { name; _ } ->
      refused
        (Printf.sprintf
           "A record or a vector in a cell cannot hold the enum %s yet. Store \
            String(value) instead"
           name)
    | _ -> held_in_cell span typ
  in
  match T.repr typ.base with
  | Regex ->
    refused "A column cannot hold a Regex, because no file or data frame stores one"
  | (Variant _ | Tuple _ | Arrow _) as base ->
    refused
      (Printf.sprintf "A column cannot hold values of type %s yet" (T.display_base base))
  | Table _ -> Terms.table_in_cell span
  | Nested vector -> part { vector with shape = T.known_shape Scalar }
  | Record { fields; _ } ->
    List.iter (fun (_, field) -> part field) fields;
    if T.is_optional typ && List.for_all (fun (_, field) -> T.is_optional field) fields
    then
      refused
        (Printf.sprintf
           "A column cannot hold %s: every field may be missing, so R stores a missing \
            record and a record of missing fields in the same way. Add a field that is \
            always present"
           (T.display typ))
  | _ -> ()
;;

let nested (typ : T.t) =
  match T.repr typ.base with
  | Record _ | Nested _ -> true
  | _ -> false
;;

let literal_cell (cell : C.expr) =
  let rec written (e : C.expr) =
    let holds = Option.value (T.vector_element e.typ) ~default:e.typ in
    match e.node with
    | Absent -> ()
    | Record fields -> List.iter (fun (_, field) -> written field) fields
    | List items -> List.iter written items
    | _ when nested holds ->
      fail
        e.span
        Unsupported_feature
        (Printf.sprintf
           "Table cannot take this %s from a name or a computation yet. Write it out \
            here, as in {a = 1} or [{a = 1}]"
           (T.display e.typ))
    | _ -> ()
  in
  written cell;
  held_in_cell cell.span (T.cell cell.typ)
;;

let storable span (value : C.expr) =
  if T.vector_element value.typ <> None
  then
    fail
      span
      Row_domain_mismatch
      "A vector does not line up with a table's rows. Join a table that holds the \
       values, or compute them from this table's columns";
  let stored = T.element value.typ in
  held_in_cell span stored;
  stored
;;

let typ (t : C.table) name =
  match T.field 1 (C.row t) name with
  | Some typ -> typ
  | None -> invalid_arg ("No column " ^ name)
;;

let column_name (x : Syntax.expr) =
  match x.form with
  | Name ((Bare | Column), n) -> Scope.unaliased n
  | Literal (Text n) -> n
  | _ ->
    fail
      x.span
      Invalid_selector
      (Printf.sprintf "Expected a column name, not %s" (Format.expression x))
;;

let several (x : Syntax.expr) =
  match x.form with
  | Tuple xs | List xs -> xs
  | _ -> [ x ]
;;

let column_names (x : Syntax.expr) =
  match x.form with
  | Tuple xs | List xs -> List.map column_name xs
  | _ -> [ column_name x ]
;;

let unique = C.unique

let rec prefix keep = function
  | c :: rest when keep c -> c :: prefix keep rest
  | _ -> []
;;

let restrict keep (t : C.table) =
  { t with
    keys = List.filter (List.for_all keep) t.keys
  ; order = C.keep_order t (fun id -> if keep (C.column_name t id) then Some id else None)
  }
;;

let positional_reduction e =
  let found = ref None in
  ignore
    (C.exists
       (fun e ->
          match e.node with
          | Reduce (r, _, x) when Prelude.positional r && C.shape x = Columnar ->
            found := Some (e.span, Prelude.reduction_name r);
            true
          | Window (((Position | Rank | Shift _ | Running _) as window), [])
            when C.shape e = Columnar ->
            let name =
              match window with
              | Position | Rank | Ranking _ -> "row_number"
              | Running { average; _ } -> if average then "cummean" else "cumsum"
              | Shift { positions; _ } -> if positions < 0 then "lead" else "lag"
            in
            found := Some (e.span, name);
            true
          | _ -> false)
       e);
  !found
;;

let with_total_order ?(by = []) span verb (entry : C.table) (t : C.table) =
  match C.totality ~by entry with
  | Total -> t
  | Unproved columns ->
    let added = List.length t.stages_rev - List.length entry.stages_rev in
    let later = List.filteri (fun i _ -> i < added) t.stages_rev in
    let check : C.stage = { step = Assert_total columns; at = span } in
    let order =
      if by = []
      then Option.map (fun (o : C.order) -> { o with total = true }) t.order
      else t.order
    in
    { t with stages_rev = later @ (check :: entry.stages_rev); order }
  | Unordered ->
    fail
      span
      Unordered_slice
      (verb ^ " needs an order, and this table's rows have none. arrange the table first")
  | Unprovable ->
    fail
      span
      Unordered_slice
      (verb
       ^ " needs rows whose order is fully decided. After the sort, a step removed or \
          replaced a column the table was sorted by, or gave several rows to one, so \
          ties cannot be ruled out. Use it before that step, or arrange again")
;;

let private_ (t : C.table) e =
  List.exists (fun n -> List.mem n t.restricted) (C.columns e)
;;

let everything (t : C.table) = { t with restricted = C.names t }

let key_columns = function
  | C.Distinct names
  | Assert_key names
  | Assert_total names
  | Assert_cutoff { columns = names; _ }
  | Mutate { by = names; _ }
  | Summarize { by = names; _ }
  | Sample { by = names; _ } -> Some names
  | Pivot_longer _ | Pivot_wider _ | Expand _ | Complete _ -> None
  | Filter _
  | Select _
  | Rename _
  | Arrange _
  | Take _
  | Unnest _
  | Validate _
  | Assert_present _
  | Assert_aligned _ -> Some []
;;

let not_a_key span (t : C.table) names =
  List.iter
    (fun name ->
       match List.assoc_opt name t.schema with
       | Some typ when nested typ ->
         fail
           span
           Unsupported_feature
           (Printf.sprintf
              "%s holds %s, which cannot group, join, sort or reshape rows. Use one of \
               its fields in a column of its own"
              name
              (T.display typ))
       | Some _ | None -> ())
    names
;;

let add span step (t : C.table) =
  not_a_key span t (Option.value (key_columns step) ~default:(List.map fst t.schema));
  C.add_stage span step t
;;

(* One physical listing of levels per column, so that rows from two tables combine. *)
let relisted span (t : C.table) name onto =
  let held = typ t name in
  let settled =
    match T.enum_order held, T.enum_order { held with order = (onto : T.t).order } with
    | None, _ -> true
    | Some a, Some b -> a.listing = b.listing
    | Some _, None -> false
  in
  if settled
  then t
  else (
    let column = make span (T.column held) (Column name) in
    let held = { held with order = onto.order } in
    let value = C.remake ~typ:(T.column held) column (Convert column) in
    let t = add span (Mutate { name; value; by = [] }) t in
    { t with
      schema = List.map (fun (n, old) -> n, if n = name then held else old) t.schema
    })
;;

let renamed changes n =
  match List.find_opt (fun (_, old) -> old = n) changes with
  | Some (fresh, _) -> fresh
  | None -> n
;;

let rename_columns changes (t : C.table) =
  let renamed = renamed changes in
  { t with
    schema = List.map (fun (n, typ) -> renamed n, typ) t.schema
  ; keys = List.map (List.map renamed) t.keys
  ; restricted = List.map renamed t.restricted
  ; refinements = List.map (fun (n, i) -> renamed n, i) t.refinements
  ; relations = List.map (fun (x, c, y, i) -> renamed x, c, renamed y, i) t.relations
  }
;;

type given =
  { verb : string
  ; options : (string * Syntax.expr) list
  ; rest : arguments
  }

let given span (d : Verb.declaration) (arguments : arguments) =
  let declared = Verb.labels d in
  List.iter
    (function
      | Some argument, (x : Syntax.expr) ->
        let name = label_name (argument_label argument) in
        (match argument, Verb.canonical d argument with
         | Configures _, Defines _ ->
           fail
             x.span
             Wrong_arguments
             (Printf.sprintf
                "`%s` names a column of the result, but `=` sets an option of `%s`. \
                 Write `%s := %s`"
                name
                d.name
                name
                (Format.expression x))
         | Defines _, Configures _ ->
           fail
             span
             Wrong_arguments
             (Printf.sprintf
                "%s configures %s, so write %s = ...; `:=` declares a column"
                name
                d.name
                name)
         | Configures _, Configures _ | Defines _, Defines _ -> ())
      | None, _ -> ())
    arguments;
  let options, rest =
    List.partition
      (function
        | Some (Configures (Plain l)), _ -> List.mem l declared
        | Some (Defines (Plain l)), _ when List.mem l Verb.column_labels ->
          List.mem l declared
        | Some (Configures (Quoted _) | Defines _), _ | None, _ -> false)
      arguments
  in
  let options =
    List.filter_map
      (function
        | Some argument, x ->
          (match argument_label argument with
           | Plain l -> Some (l, x)
           | Quoted _ -> None)
        | None, _ -> None)
      options
  in
  List.iter
    (fun l ->
       if List.length (List.filter (fun (o, _) -> o = l) options) > 1
       then fail span Wrong_arguments (l ^ " is given twice"))
    declared;
  (match d.labels, List.find_map fst rest with
   | Options_only, Some l ->
     fail
       span
       Unknown_option
       (d.name ^ " takes no option named " ^ label_name (argument_label l))
   | _ -> ());
  { verb = d.name; options; rest }
;;

let positional g = List.map snd g.rest

let share option (x : Syntax.expr) =
  let limit =
    match x.form with
    | Literal (Int text | Float text) -> float_of_string_opt text
    | _ -> None
  in
  match limit with
  | Some limit when limit >= 0. && limit <= 1. -> limit
  | _ ->
    fail
      x.span
      Wrong_arguments
      (Printf.sprintf
         "%s is a fraction of the rows, from 0 to 1, such as 0.1"
         (Verb.label option))
;;

let read : type a. string -> a Verb.option_ -> Syntax.expr -> a =
  fun verb option x ->
  match option with
  | Missing -> Terms.policy x
  | Group_missing -> Terms.policy x
  | By ->
    (try column_names x with
     | Diagnostic.Error { code = Invalid_selector; _ } ->
       fail
         x.span
         Invalid_selector
         (Printf.sprintf
            "by = takes a column name or a vector of them, like by = species or by = \
             [species, island], not %s. Use by = [] for no grouping"
            (Format.expression x)))
  | Join_by ->
    let key : Syntax.expr -> string * string = function
      | { form = Name (_, k); _ } -> k, k
      | { form = Binary (Equal, { form = Name (_, l); _ }, { form = Name (_, r); _ }); _ }
        -> l, r
      | x -> fail x.span Join_keys (verb ^ join_keys)
    in
    let keys =
      match x.form with
      | List keys -> List.map key keys
      | _ -> [ key x ]
    in
    if keys = [] then fail x.span Join_keys (verb ^ join_keys);
    if not (distinct (List.map fst keys) && distinct (List.map snd keys))
    then fail x.span Join_keys (verb ^ " names a key column twice");
    keys
  | Relationship ->
    (match x.form with
     | Name (_, name) when List.mem_assoc name C.relationships ->
       List.assoc name C.relationships
     | _ ->
       fail
         x.span
         Wrong_arguments
         "relationship is one_to_one, many_to_one, one_to_many or many_to_many")
  | Unmatched ->
    (match x.form with
     | Name (_, "allow") -> false
     | Name (_, "error") -> true
     | _ -> fail x.span Wrong_arguments "unmatched is allow or error")
  | N ->
    (match x.form with
     | Literal (Int n) ->
       (match int_of_string_opt n with
        | Some k when k >= 0 -> k
        | _ -> fail x.span Wrong_arguments (verb ^ " needs a nonnegative n"))
     | _ -> fail x.span Wrong_arguments (verb ^ " takes n = count"))
  | Size -> x
  | Seed -> x
  | Ties ->
    (match x.form with
     | Name (_, "keep") -> Keep_ties
     | Name (_, "drop") -> Drop_ties
     | _ -> fail x.span Wrong_arguments "ties is keep or drop")
  | Order_by ->
    let key : Syntax.expr -> string * C.direction = function
      | { form = Call ({ form = Name (Bare, "desc"); _ }, [ (None, x) ]); _ } ->
        column_name x, Descending
      | x -> column_name x, Ascending
    in
    (match x.form with
     | List keys -> List.map key keys
     | _ -> [ key x ])
  | Cols -> several x
  | Levels -> x
  | Names_to -> column_name x
  | Values_to -> column_name x
  | Names_from -> column_name x
  | Values_from -> column_name x
  | Id_cols -> column_names x
  | Values_fn -> x
  | Values_fill -> x
  | Fill ->
    (match x.form with
     | Record fields -> fields
     | _ -> fail x.span Wrong_arguments "fill takes a record, as in fill = {cases = 0}")
  | Warn_above -> share option x
  | Stop_above -> share option x
  | Explicit ->
    (match x.form with
     | Name (_, "new_only") -> false
     | Name (_, "all") -> true
     | _ -> fail x.span Wrong_arguments "explicit is new_only or all")
  | Empty ->
    (match x.form with
     | Name (_, "drop") -> false
     | Name (_, "keep") -> true
     | _ -> fail x.span Wrong_arguments "empty is drop or keep")
;;

let get : type a. given -> a Verb.option_ -> a option =
  fun g option ->
  Option.map (read g.verb option) (List.assoc_opt (Verb.label option) g.options)
;;

let resolve (t : C.table) (x : Syntax.expr) =
  let n = column_name x in
  ignore (column x.span t n);
  n
;;

let range span fields first last =
  let rec from = function
    | [] -> fail span Invalid_selector "The range starts at a column that does not exist"
    | n :: rest -> if n = first then through (n :: rest) else from rest
  and through = function
    | [] -> fail span Invalid_selector "The range ends before its start"
    | n :: rest -> if n = last then [ n ] else n :: through rest
  in
  from fields
;;

let matching context (t : C.table) (x : Syntax.expr) =
  let fields = C.names t in
  match x.form with
  | Call ({ form = Name (Bare, f); _ }, [ (None, ({ form = argument; span } as given)) ])
    ->
    (match Verb.selector f, argument with
     | Some ((Starts_with | Ends_with | Contains) as selector), _ ->
       let text =
         match context.constant given with
         | Some (Text text) -> text
         | Some _ ->
           fail span Invalid_selector (Verb.selector_name selector ^ "() takes text")
         | None ->
           Diagnostic.needs_constant
             span
             ~what:("The text of " ^ Verb.selector_name selector ^ "()")
             ~written:"a string"
       in
       let keep =
         match selector with
         | Starts_with -> String.starts_with ~prefix:text
         | Ends_with -> String.ends_with ~suffix:text
         | _ -> fun n -> Astring.String.is_infix ~affix:text n
       in
       Some (List.filter keep fields)
     | Some Matches, _ ->
       (match context.constant given with
        | Some (Regex pattern) -> Some (List.filter (Regex.search pattern) fields)
        | Some (Text pattern) ->
          Some (List.filter (Regex.search (Regex.exactly pattern)) fields)
        | Some _ ->
          fail span Invalid_selector "matches() takes a pattern, as r\"...\" or a string"
        | None ->
          Diagnostic.needs_constant
            span
            ~what:"The pattern of matches()"
            ~written:"r\"...\" or a string")
     | Some Where, Name (Bare, "is_number") ->
       Some (List.filter (fun n -> T.numeric (T.scalar (typ t n))) fields)
     | (Some Where | None), _ -> None)
  | _ -> None
;;

let once names =
  List.rev
    (List.fold_left (fun seen n -> if List.mem n seen then seen else n :: seen) [] names)
;;

let selected ?(hidden = []) context span (t : C.table) (selectors : Syntax.expr list) =
  let implicit = List.filter (fun n -> not (List.mem n hidden)) in
  let exclusions, included =
    List.partition_map
      (fun (x : Syntax.expr) ->
         match x.form with
         | Unary (Negate, { form = List names; _ }) -> Left (List.map (resolve t) names)
         | Unary (Negate, x) -> Left [ resolve t x ]
         | _ -> Right x)
      selectors
  in
  let excluded = List.concat exclusions in
  let expand (x : Syntax.expr) =
    match x.form with
    | Range (a, b) -> implicit (range span (C.names t) (resolve t a) (resolve t b))
    | _ ->
      (match matching context t x with
       | Some names -> implicit names
       | None -> [ resolve t x ])
  in
  (if included = [] && exclusions <> []
   then implicit (C.names t)
   else List.concat_map expand included)
  |> List.filter (fun n -> not (List.mem n excluded))
  |> once
;;

type application =
  { called : string option
  ; apply : Syntax.expr -> Syntax.expr
  }

let application ?(taking = "across applies") (f : Syntax.expr) =
  let at form : Syntax.expr = { form; span = f.span } in
  match f.form with
  | Name ((Bare | Lexical), called) ->
    { called = Some called; apply = (fun x -> at (Call (f, [ None, x ]))) }
  | Lambda ([ parameter ], body) ->
    { called = None; apply = (fun x -> at (Local (parameter, x, body))) }
  | _ ->
    fail
      f.span
      Wrong_arguments
      (taking ^ " a function of one column, such as mean or fn(x) x - mean(x)")
;;

let row_columns context ~hidden t (selectors : Syntax.expr) =
  match selected ~hidden context selectors.span t (several selectors) with
  | [] ->
    fail
      selectors.span
      Invalid_selector
      "across_row needs at least one column, and these selectors match none"
  | names -> names
;;

let output_name (names : Syntax.expr) column called =
  let malformed () =
    fail
      names.span
      Wrong_arguments
      "names = is a string in which {col} is the column and {fn} the function, such as \
       \"{col}_{fn}\""
  in
  match names.form with
  | Literal (Text name) -> name
  | Interpolate pieces ->
    String.concat
      ""
      (List.map
         (function
           | Text_piece text -> text
           | Slot
               { value = { form = Name (Bare, "col"); _ }; format = None; echo = None; _ }
             -> column
           | Slot
               { value = { form = Name (Bare, "fn"); _ }; format = None; echo = None; _ }
             ->
             (match called with
              | Some name -> name
              | None ->
                fail
                  names.span
                  Wrong_arguments
                  "{fn} has no name for an anonymous function. Bind the function to a \
                   name, or leave {fn} out of names =")
           | Slot _ | Placeholder _ -> malformed ())
         pieces)
  | _ -> malformed ()
;;

type expansion =
  | Replaces
  | Summarizes

let across context span (t : C.table) expansion ~hidden (arguments : arguments) =
  let names, positional =
    List.partition_map
      (function
        | Some (Configures (Plain "names")), x -> Left x
        | None, x -> Right x
        | Some label, (x : Syntax.expr) ->
          fail
            x.span
            Unknown_option
            ("across takes no option named " ^ label_name (argument_label label)))
      arguments
  in
  let selectors, functions =
    match positional with
    | [ selectors; functions ] ->
      several selectors, List.map application (several functions)
    | _ ->
      fail
        span
        Wrong_arguments
        "across takes the columns and the functions to apply, as in \
         across(starts_with(\"score_\"), mean)"
  in
  let name column { called; _ } =
    match names, expansion, functions, called with
    | [ names ], _, _, _ -> output_name names column called
    | [], Replaces, [ _ ], _ -> column
    | [], _, _, Some called -> column ^ "_" ^ called
    | [], _, _, None ->
      fail
        span
        Wrong_arguments
        "across needs names = to name what an anonymous function computes, as in names = \
         \"{col}_scaled\""
    | _ :: _ :: _, _, _, _ -> fail span Wrong_arguments "names is given twice"
  in
  let outputs =
    List.concat_map
      (fun column ->
         List.map
           (fun f ->
              name column f, f.apply { Syntax.form = Name (Column, column); span }, column)
           functions)
      (selected ~hidden context span t selectors)
  in
  List.iter
    (fun (name, _, column) ->
       if name <> column && expansion = Replaces && List.mem_assoc name t.schema
       then fail span Duplicate_name ("across would replace the existing column " ^ name))
    outputs;
  if not (distinct (List.map (fun (name, _, _) -> name) outputs))
  then
    fail
      span
      Duplicate_name
      "across gives two results the same name. Put {col} and {fn} in names =";
  List.map (fun (name, x, _) -> name, x) outputs
;;

let outputs context t expansion ~verb ~hidden = function
  | Some label, (x : Syntax.expr) -> [ label_name (argument_label label), x ]
  | None, { form = Call ({ form = Name (Bare, "across"); _ }, arguments); span } ->
    across context span t expansion ~hidden arguments
  | None, x -> fail x.span Wrong_arguments (verb ^ " needs named columns, or across")
;;

let rec unused taken name =
  if List.mem name taken then unused taken (name ^ "_") else name
;;

let copied span (t : C.table) name copy =
  let typ = typ t name in
  let refinements =
    Option.fold ~none:[] ~some:(fun i -> [ copy, i ]) (List.assoc_opt name t.refinements)
  in
  add
    span
    (Mutate { name = copy; value = make span (T.column typ) (Column name); by = [] })
    { t with
      schema = t.schema @ [ copy, typ ]
    ; restricted = (if List.mem name t.restricted then [ copy ] else []) @ t.restricted
    ; refinements = t.refinements @ refinements
    }
;;

let with_local_orders ?(by = []) (t : C.table) e =
  let orders = ref [] in
  ignore
    (C.exists
       (fun e ->
          (match e.node with
           | Window ((Position | Shift _ | Running _), (_ :: _ as order)) ->
             orders := (e.span, order) :: !orders
           | _ -> ());
          false)
       e);
  List.fold_left
    (fun (t : C.table) (span, order) ->
       let names =
         List.map
           (fun ((x : C.expr), _) ->
              match x.node with
              | Column n -> n
              | _ ->
                fail
                  x.span
                  Invalid_selector
                  "order_by = takes a column, desc(column) or a vector of them. Compute \
                   a new column in mutate first")
           order
       in
       let columns = by @ List.filter (fun n -> not (List.mem n by)) names in
       if unique t columns then t else add span (Assert_total columns) t)
    t
    (List.rev !orders)
;;

let ordered_for reading ?by entry t =
  match reading with
  | None -> t
  | Some (span, name) -> with_total_order ?by span name entry t
;;

let existing span t keys =
  List.iter (fun k -> ignore (column span t k)) keys;
  keys
;;

let grouping span (t : C.table) g = existing span t (Option.value (get g By) ~default:[])

let present span (t : C.table) keys =
  let tests =
    List.filter_map
      (fun k ->
         let typ = typ t k in
         if T.is_optional typ
         then
           Some
             (make
                span
                (T.column (T.single Bool))
                (Builtin (Present, [ make span (T.column typ) (Column k) ])))
         else None)
      keys
  in
  match tests with
  | [] -> make span (T.single Bool) (Constant (Bool true))
  | first :: rest ->
    List.fold_left
      (fun a b -> make span (T.column (T.single Bool)) (Binary (And, a, b)))
      first
      rest
;;

let group_policy context span (t : C.table) ~missing ~group_missing keys =
  if group_missing <> None && keys = []
  then fail span Group_missing_without_by "group_missing needs by =";
  match List.filter (fun k -> T.is_optional (typ t k)) keys with
  | [] -> None
  | first :: _ ->
    (match
       List.find_map
         Fun.id
         [ group_missing; missing; context.group_missing; context.missing ]
     with
     | Some p -> Some p
     | None ->
       fail
         span
         Missing_policy_required
         ("The grouping key "
          ^ first
          ^ " can be missing. Say what to do with those rows: group_missing = skip \
             leaves them out, keep makes missing a group, error stops the run"))
;;

let apply_group_policy span policy (t : C.table) keys =
  match policy with
  | Some C.Skip ->
    let t = add span (Filter (present span t keys)) t in
    { t with
      schema =
        List.map
          (fun (n, typ) -> n, if List.mem n keys then T.present typ else typ)
          t.schema
    }
  | Some Fail ->
    add span (Assert_present (List.filter (fun k -> T.is_optional (typ t k)) keys)) t
  | Some Keep | None -> t
;;

let summary context span (t : C.table) ~missing ~group_missing keys measures =
  let policy = group_policy context span t ~missing ~group_missing keys in
  let t = apply_group_policy span policy t keys in
  let rows = if keys = [] then Possibly_empty else Nonempty in
  let measure earlier (name, (x : Syntax.expr)) =
    let value = context.expression ?missing ~hidden:keys ~earlier ~rows t x in
    (try T.restrict [ T.Scalar ] (T.parts value.typ).shape with
     | T.Shapes _ | T.Mismatch ->
       fail x.span Scalar_required "A summary needs one value per group");
    name, value
  in
  let measures =
    List.rev
      (List.fold_left
         (fun earlier argument ->
            outputs context t Summarizes ~verb:"summarize" ~hidden:keys argument
            |> List.map (measure earlier)
            |> fun computed -> List.rev_append computed earlier)
         []
         measures)
  in
  let schema =
    List.map (fun k -> k, typ t k) keys
    @ List.map (fun (n, (v : C.expr)) -> n, storable v.span v) measures
  in
  if not (distinct (List.map fst schema))
  then fail span Duplicate_name "A summary repeats a column name";
  let restricted =
    if List.exists (fun k -> List.mem k t.restricted) keys
    then List.map fst schema
    else List.filter_map (fun (n, v) -> if private_ t v then Some n else None) measures
  in
  let names = List.map fst measures in
  let rec shadowing = function
    | [] -> []
    | (n, _) :: later ->
      let read_later = List.exists (fun (_, v) -> List.mem n (C.columns v)) later in
      if List.mem_assoc n t.schema && read_later
      then n :: shadowing later
      else shadowing later
  in
  let hidden = List.map (fun n -> n, unused (C.names t @ names) n) (shadowing measures) in
  let computed =
    List.map (fun (n, v) -> Option.value (List.assoc_opt n hidden) ~default:n, v) measures
  in
  let t =
    ordered_for
      (List.find_map (fun (_, v) -> positional_reduction v) computed)
      ~by:keys
      t
      t
  in
  let t = List.fold_left (fun t (_, v) -> with_local_orders ~by:keys t v) t computed in
  let t = add span (Summarize { by = keys; measures = computed }) t in
  let t = if hidden = [] then t else add span (Rename hidden) t in
  { t with
    schema
  ; keys = [ keys ]
  ; order = (if keys = [] then Some { sorted = []; whole = true; total = true } else None)
  ; restricted
  ; refinements = List.filter (fun (n, _) -> List.mem n keys) t.refinements
  ; relations =
      List.filter (fun (x, _, y, _) -> List.mem x keys && List.mem y keys) t.relations
  }
;;

let summarize context span t g =
  let missing = get g Missing in
  let group_missing = get g Group_missing in
  summary context span t ~missing ~group_missing (grouping span t g) g.rest
;;

let computed_refinement name facts (value : C.expr) =
  if Fact.numeric Fact.draft value.typ && not (C.reduces value)
  then (
    let interval = Fact.interval facts value in
    if Interval.is_top interval then [] else [ name, interval ])
  else []
;;

let assign context span (t : C.table) ~by name (value : C.expr) =
  let stored = storable span value in
  let exists = List.mem_assoc name t.schema in
  let t = if exists then restrict (fun c -> c <> name) t else t in
  let schema =
    if exists
    then List.map (fun (n, typ) -> n, if n = name then stored else typ) t.schema
    else t.schema @ [ name, stored ]
  in
  let restricted =
    List.filter (( <> ) name) t.restricted @ if private_ t value then [ name ] else []
  in
  let refinements =
    List.remove_assoc name t.refinements
    @ computed_refinement name (context.facts t) value
  in
  let relations = List.filter (fun (x, _, y, _) -> x <> name && y <> name) t.relations in
  add
    span
    (Mutate { name; value; by })
    { t with schema; restricted; refinements; relations }
;;

let select context span (t : C.table) (arguments : arguments) =
  let excluded, included =
    List.partition
      (function
        | None, { form = Unary (Negate, _); _ } -> true
        | _ -> false)
      arguments
  in
  let excluded = List.map snd excluded in
  let kept names = List.map (fun n -> n, n) names in
  let others =
    let every_other = function
      | None, ({ form = Others; _ } : Syntax.expr) -> true
      | _ -> false
    in
    match List.filter every_other included with
    | [] -> false
    | [ _ ] -> true
    | _ ->
      fail
        span
        Wrong_arguments
        "`...` is written twice, but it already stands for every other column. Leave one \
         out"
  in
  let t, included =
    List.fold_left_map
      (fun t argument ->
         match argument with
         | Some fresh, ({ form = Field _; _ } as x) when others ->
           let path = Format.expression x in
           fail
             x.span
             Unsupported_feature
             (Printf.sprintf
                "`...` keeps the other columns where they are, and %s is a field inside \
                 a column, so it has no place among them yet. Write mutate(%s := %s) \
                 first, then select the columns"
                path
                (label_name (argument_label fresh))
                path)
         | Some fresh, ({ form = Field _; _ } as x) ->
           let value = context.expression ~rows:Nonempty t x in
           (match value.node with
            | Field _ when C.shape value = Columnar -> ()
            | _ ->
              fail
                x.span
                Invalid_selector
                (Format.expression x
                 ^ " is not a field of a column. select takes a column, or a path such \
                    as owner.name; compute anything else in mutate first"));
           let name = unused (C.names t) (label_name (argument_label fresh)) in
           ( assign context span t ~by:[] name value
           , (Some fresh, { x with form = Name (Column, name) }) )
         | argument -> t, argument)
      t
      included
  in
  let mentioned, renamed =
    List.partition_map
      (function
        | None, { form = Others; _ } -> Left []
        | None, x -> Left (selected context span t (x :: excluded))
        | Some fresh, x -> Right (label_name (argument_label fresh), resolve t x))
      (if others then included else [])
  in
  let every_other () =
    let mentioned = List.concat mentioned in
    (match excluded with
     | [] -> C.names t
     | _ -> selected context span t excluded)
    |> List.concat_map (fun n ->
      match List.filter (fun (_, source) -> source = n) renamed with
      | [] -> if List.mem n mentioned then [] else [ n, n ]
      | renamings -> renamings)
  in
  let chosen =
    if included = []
    then kept (selected context span t excluded)
    else
      List.concat_map
        (function
          | None, { form = Others; _ } -> every_other ()
          | None, x -> kept (selected context span t (x :: excluded))
          | Some _, _ when others -> []
          | Some fresh, x -> [ label_name (argument_label fresh), resolve t x ])
        included
      |> once
  in
  if not (distinct (List.map fst chosen))
  then fail span Duplicate_name "Two selected columns have the same name";
  let (t, _), chosen =
    List.fold_left_map
      (fun ((t : C.table), used) (output, source) ->
         if List.mem source used
         then (
           let copy = unused (C.names t) output in
           (copied span t source copy, used), (output, copy))
         else (t, source :: used), (output, source))
      (t, [])
      chosen
  in
  let selected = List.map snd chosen in
  let everything = others && selected = C.names t in
  let changes = List.filter (fun (output, source) -> output <> source) chosen in
  let kept =
    let order =
      match t.order with
      | (None | Some { sorted = []; _ }) as order -> order
      | Some { sorted = _ :: _; _ } ->
        C.project_order t (List.map (fun n -> Option.get (C.column_id t n)) selected)
    in
    { t with
      schema = List.map (fun n -> n, typ t n) selected
    ; keys = List.filter (List.for_all (fun c -> List.mem c selected)) t.keys
    ; order
    ; restricted = List.filter (fun n -> List.mem n selected) t.restricted
    ; refinements = List.filter (fun (n, _) -> List.mem n selected) t.refinements
    ; relations =
        List.filter
          (fun (x, _, y, _) -> List.mem x selected && List.mem y selected)
          t.relations
    }
  in
  let kept = if everything then t else add span (Select selected) kept in
  if changes = []
  then kept
  else (
    let result = rename_columns changes (add span (Rename changes) kept) in
    result)
;;

let pull context span (t : C.table) column =
  let name = column_name column in
  if List.mem name t.restricted
  then fail span Restricted_output (name ^ " is restricted, so its values cannot be shown");
  select context span (with_total_order span "pull" t t) [ None, column ]
;;

type mutation =
  { result : C.table
  ; reading : (Syntax.span * string) option
  ; assigned : string list
  ; copies : (string * string) list
  }

let current m name = Option.value (List.assoc_opt name m.copies) ~default:name

let preserve span m name =
  if List.mem_assoc name m.copies || not (List.mem_assoc name m.result.schema)
  then m
  else (
    let copy = ".entry_" ^ name in
    { m with result = copied span m.result name copy; copies = (name, copy) :: m.copies })
;;

let redirected name copy =
  C.rewrite (fun e ->
    match e.node with
    | Column n when n = name -> C.remake e (Column copy)
    | _ -> e)
;;

let rec install context keys m = function
  | [] -> m
  | (name, span, value) :: rest ->
    if List.mem name m.assigned
    then fail span Duplicate_name ("mutate repeats the column " ^ name);
    let needed =
      List.mem name keys
      || List.exists (fun (_, _, later) -> List.mem name (C.columns later)) rest
    in
    let m = if needed then preserve span m name else m in
    let rest =
      match List.assoc_opt name m.copies with
      | Some copy -> List.map (fun (n, s, v) -> n, s, redirected name copy v) rest
      | None -> rest
    in
    let result =
      assign context span m.result ~by:(List.map (current m) keys) name value
    in
    install context keys { m with result; assigned = name :: m.assigned } rest
;;

let without span (t : C.table) = function
  | [] -> t
  | dropped ->
    let kept n = not (List.mem n dropped) in
    let names = List.filter kept (C.names t) in
    let visible = restrict kept t in
    add
      span
      (Select names)
      { visible with
        schema = List.map (fun n -> n, typ t n) names
      ; restricted = List.filter kept visible.restricted
      ; refinements = List.filter (fun (n, _) -> kept n) visible.refinements
      }
;;

let mutate context span (t : C.table) g =
  let missing = get g Missing in
  let group_missing = get g Group_missing in
  let keys = grouping span t g in
  let policy = group_policy context span t ~missing ~group_missing keys in
  let t =
    match policy with
    | Some Fail -> apply_group_policy span policy t keys
    | _ -> t
  in
  let compute hidden m (name, (x : Syntax.expr)) =
    let t = m.result in
    let value = context.expression ?missing ~hidden ~rows:Nonempty t x in
    let value =
      if policy = Some Skip && C.reduces value
      then (
        let typ = T.optional (T.element value.typ) in
        make
          value.span
          (T.column typ)
          (If (present span t (List.map (current m) keys), value, make span typ Absent)))
      else value
    in
    name, x.span, value
  in
  let m =
    List.fold_left
      (fun m argument ->
         let hidden = keys @ List.map snd m.copies in
         outputs context m.result Replaces ~verb:"mutate" ~hidden argument
         |> List.map (compute hidden m)
         |> fun computed ->
         let reading =
           match m.reading with
           | Some _ as found -> found
           | None -> List.find_map (fun (_, _, v) -> positional_reduction v) computed
         in
         let by = List.map (current m) keys in
         let result =
           List.fold_left (fun t (_, _, v) -> with_local_orders ~by t v) m.result computed
         in
         install context keys { m with reading; result } computed)
      { result = t; reading = None; assigned = []; copies = [] }
      g.rest
  in
  let m = { m with result = ordered_for m.reading ~by:keys t m.result } in
  without span m.result (List.map snd m.copies)
;;

let place = ".place"
let earlier_place = ".row"

let position context span t ~by name window order =
  let order =
    List.map (fun (n, d) -> make span (T.column (typ t n)) (Column n), d) order
  in
  let number = make span (T.column (T.single Int)) (Window (window, order)) in
  assign context span t ~by name number
;;

let first_places span t n =
  let column = make span (T.column (T.single Int)) (Column place) in
  let count = make span (T.single Int) (Constant (Int (Integer.of_int n))) in
  let within : C.node = Binary (Less_equal, column, count) in
  add span (Filter (make span (T.column (T.single Bool)) within)) t
;;

let slice_sample context span (t : C.table) g =
  let whole option =
    let x : C.expr = context.scalar option in
    Terms.expect x.span (T.single Int) x.typ;
    x
  in
  match get g Size, get g Seed, positional g with
  | Some n, Some seed, [] ->
    let n = whole n in
    let seed = whole seed in
    let keys = grouping span t g in
    let policy =
      group_policy
        context
        span
        t
        ~missing:(get g Missing)
        ~group_missing:(get g Group_missing)
        keys
    in
    let t = apply_group_policy span policy t keys in
    add span (Sample { n; seed; by = keys }) { t with order = None }
  | Some _, None, _ ->
    fail
      span
      Wrong_arguments
      "slice_sample needs a seed, a whole number such as seed = 1. The same seed draws \
       the same rows again"
  | _ -> fail span Wrong_arguments "slice_sample takes n = count and seed = whole number"
;;

let slice_head context span (t : C.table) g =
  let n =
    match get g N, g.rest with
    | Some n, [] -> n
    | _ -> fail span Wrong_arguments "slice_head takes n = count"
  in
  let keys = grouping span t g in
  let policy =
    group_policy
      context
      span
      t
      ~missing:(get g Missing)
      ~group_missing:(get g Group_missing)
      keys
  in
  let t = with_total_order ~by:keys span "slice_head" t t in
  match keys with
  | [] -> add span (Take n) t
  | _ ->
    let t = apply_group_policy span policy t keys in
    let t = position context span t ~by:keys place Position [] in
    without span (first_places span t n) [ place ]
;;

let policy context g = Option.fold ~none:context.missing ~some:Option.some (get g Missing)

let extreme context span (t : C.table) g direction =
  let n, x =
    match get g N, positional g with
    | Some n, [ x ] -> n, resolve t x
    | _ -> fail span Wrong_arguments (g.verb ^ " takes one column and n = count")
  in
  let sorts name =
    ignore (Terms.ordered (make span (T.column (column span t name)) (Column name)))
  in
  sorts x;
  Terms.expect_base span (T.fresh_base ~kind:Comparable 1) (T.scalar (column span t x));
  let missing = get g Missing in
  let keys = grouping span t g in
  let groups =
    group_policy context span t ~missing ~group_missing:(get g Group_missing) keys
  in
  let policy =
    match T.is_optional (typ t x), missing, context.missing with
    | false, _, _ -> None
    | true, Some p, _ | true, None, Some p -> Some p
    | true, None, None ->
      fail
        span
        Missing_policy_required
        (Printf.sprintf
           "%s orders rows by %s, which can be missing. Say what to do with those rows: \
            missing = skip leaves them out, keep puts them last, error stops the run"
           g.verb
           x)
  in
  List.iter (fun (name, _) -> sorts name) (Option.value (get g Order_by) ~default:[]);
  let secret = List.mem x t.restricted in
  let t = apply_group_policy span groups t keys in
  let t = apply_group_policy span policy t [ x ] in
  let t, added =
    match Option.value (get g Ties) ~default:Verb.Keep_ties, get g Order_by with
    | Keep_ties, Some _ ->
      fail
        span
        Wrong_arguments
        "order_by = decides between tied rows, so it needs ties = drop"
    | Keep_ties, None ->
      position context span t ~by:keys place Rank [ x, direction ], [ place ]
    | Drop_ties, breakers ->
      let breakers = Option.value breakers ~default:[] in
      List.iter (fun (n, _) -> ignore (column span t n)) breakers;
      let deciding = keys @ (x :: List.map fst breakers) in
      let undecided, t, last, added =
        match C.totality ~by:keys t with
        | Total ->
          ( None
          , position context span t ~by:[] earlier_place Position []
          , [ earlier_place, C.Ascending ]
          , [ earlier_place ] )
        | Unproved columns ->
          ( Some (deciding @ columns)
          , position context span t ~by:[] earlier_place Position []
          , [ earlier_place, C.Ascending ]
          , [ earlier_place ] )
        | Unordered | Unprovable -> Some deciding, t, [], []
      in
      let order = ((x, direction) :: breakers) @ last in
      let entry = t in
      let t = position context span t ~by:keys place Position order in
      let t =
        match undecided with
        | Some columns when not (unique entry columns) ->
          let columns = List.sort_uniq compare columns in
          add span (Assert_cutoff { place; count = n; columns }) t
        | _ -> t
      in
      t, place :: added
  in
  let t = without span (first_places span t n) added in
  let t =
    match keys with
    | [] ->
      let sorted = [ Option.get (C.column_id t x), direction ] in
      add
        span
        (Arrange [ make span (T.column (typ t x)) (Column x), direction ])
        { t with order = Some { sorted; whole = true; total = false } }
    | _ -> { t with order = None }
  in
  if secret then everything t else t
;;

let filter context span (t : C.table) g =
  match positional g with
  | first :: rest ->
    let x =
      List.fold_left
        (fun (a : Syntax.expr) (b : Syntax.expr) ->
           { Syntax.form = Binary (And, a, b); span = fst a.span, snd b.span })
        first
        rest
    in
    let policy = policy context g in
    let predicate = context.expression ?missing:policy ~rows:Nonempty t x in
    let condition = predicate in
    if C.shape predicate <> Columnar
    then
      fail x.span Row_domain_mismatch "filter needs a condition on this table's columns";
    Terms.expect_base x.span T.Bool (T.scalar predicate.typ);
    let constant b = make span (T.single Bool) (Constant (Bool b)) in
    let predicate =
      match T.is_optional predicate.typ, policy with
      | false, _ -> predicate
      | true, Some Skip ->
        make span (T.column (T.single Bool)) (Coalesce (predicate, constant false))
      | true, Some Keep ->
        make span (T.column (T.single Bool)) (Coalesce (predicate, constant true))
      | true, Some Fail -> make span (T.column (T.single Bool)) (Require predicate)
      | true, None ->
        fail
          x.span
          Optional_condition
          "This condition is missing where its inputs are missing. Say what happens to \
           those rows: missing = skip drops them, missing = keep keeps them, missing = \
           error stops the run"
    in
    let decides_every_row =
      (not (T.is_optional condition.typ)) || policy = Some Skip || policy = Some Fail
    in
    let known = context.facts t in
    let facts = if decides_every_row then Fact.assume known condition true else known in
    let refined = Fact.present_columns facts in
    let t = ordered_for (positional_reduction predicate) t t in
    let t = with_local_orders t predicate in
    let t = add span (Filter predicate) t in
    let t =
      { t with
        schema =
          List.map
            (fun (n, typ) -> n, if List.mem n refined then T.present typ else typ)
            t.schema
      ; refinements = Fact.columns facts
      ; relations = Fact.relations facts
      }
    in
    if private_ t predicate then everything t else t
  | [] -> fail span Wrong_arguments "filter needs at least one condition"
;;

let arrange context span (t : C.table) g =
  if g.rest = [] then fail span Wrong_arguments "arrange needs at least one column";
  let keys =
    List.map
      (function
        | { form = Call ({ form = Name (Bare, "desc"); _ }, [ (None, x) ]); _ } ->
          Terms.ordered (context.expression ~rows:Nonempty t x), C.Descending
        | x -> Terms.ordered (context.expression ~rows:Nonempty t x), C.Ascending)
      (positional g)
  in
  let sorted =
    List.map
      (fun ((x : C.expr), direction) ->
         match x.node with
         | Column n -> Option.map (fun id -> id, direction) (C.column_id t n)
         | _ -> None)
      keys
    |> prefix Option.is_some
    |> List.map Option.get
  in
  let t = ordered_for (List.find_map (fun (x, _) -> positional_reduction x) keys) t t in
  let t = List.fold_left (fun t (x, _) -> with_local_orders t x) t keys in
  let order : C.order =
    { sorted; whole = List.compare_lengths sorted keys = 0; total = false }
  in
  let t = add span (Arrange keys) { t with order = Some order } in
  if List.exists (fun (x, _) -> private_ t x) keys then everything t else t
;;

let renamed_columns span t changes =
  let result = rename_columns changes (add span (Rename changes) t) in
  if not (distinct (C.names result))
  then fail span Duplicate_name "rename gives two columns the same name";
  result
;;

let needed : type a. Diagnostic.span -> given -> a Verb.option_ -> a =
  fun span g option ->
  match get g option with
  | Some x -> x
  | None ->
    fail span Pivot_shape (Printf.sprintf "%s needs %s =" g.verb (Verb.label option))
;;

(* The part of a table that the columns [ids] carry through a reshaping. *)
let reshaped (t : C.table) ids schema ~hidden =
  { t with
    schema
  ; keys = []
  ; order = None
  ; restricted = List.filter (fun n -> List.mem n ids) t.restricted @ hidden
  ; refinements = List.filter (fun (n, _) -> List.mem n ids) t.refinements
  ; relations =
      List.filter (fun (x, _, y, _) -> List.mem x ids && List.mem y ids) t.relations
  }
;;

let stated_levels context (t : C.table) (key : T.t) (x : Syntax.expr) =
  match T.scalar key with
  | Enum _ as base ->
    let level (x : Syntax.expr) =
      let value = context.expression ~rows:Possibly_empty t x in
      match value.node with
      | Construct (tag, []) when T.scalar value.typ = base -> tag
      | _ -> fail x.span Pivot_shape ("A level here is a value of " ^ T.display_base base)
    in
    (match x.form with
     | List xs | Tuple xs -> List.map level xs
     | _ -> [ level x ])
  | _ -> column_names x
;;

let pivot_wider context span (t : C.table) g =
  if g.rest <> [] then fail span Pivot_shape "pivot_wider takes named arguments only";
  let names_from = needed span g Names_from
  and values_from = needed span g Values_from
  and missing = get g Missing in
  let key = column span t names_from in
  let declared =
    match T.scalar key with
    | String -> None
    | Enum _ -> Option.map (fun (o : T.order) -> o.listing) (T.enum_order key)
    | _ -> fail span Pivot_shape "names_from must be a String or enum column"
  in
  let stated = Option.map (stated_levels context t key) (get g Levels) in
  if stated = Some [] || not (distinct (Option.value stated ~default:[]))
  then fail span Pivot_shape "levels must be distinct and nonempty";
  let known = if stated = None then declared else stated in
  if List.mem names_from t.restricted
  then
    fail span Restricted_output (names_from ^ " is restricted, so it cannot name columns");
  ignore (column span t values_from);
  let levels =
    match known with
    | Some levels -> levels
    | None ->
      (match context.levels t names_from with
       | [] -> fail span Pivot_shape (names_from ^ " holds no values to name columns")
       | levels -> levels)
  in
  let rest = List.filter (fun n -> n <> names_from && n <> values_from) (C.names t) in
  let ids = Option.value (get g Id_cols) ~default:rest in
  List.iter (fun n -> ignore (column span t n)) ids;
  if
    (not (distinct (ids @ levels))) || List.mem names_from ids || List.mem values_from ids
  then fail span Pivot_shape "The pivot repeats a column name";
  let t =
    if missing = Some C.Skip && T.is_optional (typ t names_from)
    then apply_group_policy span missing t [ names_from ]
    else t
  in
  let t =
    match get g Values_fn with
    | None -> t
    | Some f ->
      let value =
        (application ~taking:"values_fn takes" f).apply
          { Syntax.form = Name (Column, values_from); span = f.span }
      in
      summary
        context
        span
        t
        ~missing
        ~group_missing:(Some Keep)
        (ids @ [ names_from ])
        [ Some (Defines (Plain values_from)), value ]
  in
  let value = typ t values_from in
  let t, fill, cell =
    match get g Values_fill with
    | None -> t, None, T.optional value
    | Some x ->
      let given = context.expression ~rows:Possibly_empty t x in
      if C.shape given = Columnar || C.reduces given
      then fail x.span Scalar_required "values_fill is a single value, such as 0";
      let stored = make span (T.column value) (Column values_from) in
      let widened, fill, base = Terms.common x.span stored given in
      Terms.tied x.span value given.typ;
      let t =
        if widened == stored
        then t
        else add span (Mutate { name = values_from; value = widened; by = [] }) t
      in
      let present = { value with base } in
      ( t
      , Some { C.cell = fill; beside_missing = T.is_optional value }
      , if T.is_optional given.typ then T.optional present else present )
  in
  let schema = List.map (fun n -> n, typ t n) ids @ List.map (fun l -> l, cell) levels in
  let hidden =
    if List.mem values_from t.restricted || List.mem names_from t.restricted
    then levels
    else []
  in
  let t =
    add
      span
      (Pivot_wider
         { ids; names_from; values_from; levels; fill; discovered = known = None })
      t
  in
  { (reshaped t ids schema ~hidden) with keys = [ ids ] }
;;

let pivot_longer context span (t : C.table) g =
  if g.rest <> [] then fail span Pivot_shape "pivot_longer takes named arguments only";
  let columns = selected context span t (needed span g Cols)
  and names_to = needed span g Names_to
  and values_to = needed span g Values_to in
  if columns = [] then fail span Pivot_shape "cols must select at least one column";
  let types = List.map (column span t) columns in
  let element =
    List.fold_left
      (fun acc typ ->
         match T.repr acc, T.scalar typ with
         | Int, Float | Float, Int -> T.Float
         | _, scalar ->
           (try T.unify_base acc scalar with
            | T.Mismatch -> fail span Pivot_shape "Pivoted columns must share a type");
           acc)
      (T.scalar (List.hd types))
      types
  in
  let order = Terms.followed span 1 types in
  let element = { (T.single element) with order } in
  let value = if List.exists T.is_optional types then T.optional element else element in
  let ids = List.filter (fun n -> not (List.mem n columns)) (C.names t) in
  let schema =
    List.map (fun n -> n, typ t n) ids @ [ names_to, T.single String; values_to, value ]
  in
  if not (distinct (List.map fst schema))
  then fail span Pivot_shape "The pivot repeats a column name";
  let hidden =
    if List.exists (fun c -> List.mem c t.restricted) columns then [ values_to ] else []
  in
  let promotes =
    element.base = Float && List.exists (fun typ -> T.repr (T.scalar typ) = Int) types
  in
  let t = List.fold_left (fun t name -> relisted span t name element) t columns in
  let t = add span (Pivot_longer { ids; columns; names_to; values_to; promotes }) t in
  reshaped t ids schema ~hidden
;;

let items span (t : C.table) name =
  let held = column span t name in
  match T.repr held.base with
  | Nested vector -> T.cell { vector with shape = T.known_shape Scalar }
  | base ->
    let instead =
      match base with
      | Record { fields = (field, _) :: _; _ } ->
        Printf.sprintf
          ". A record needs no unnest: read its fields, such as %s.%s"
          (Identifier.quote name)
          (Identifier.after_dot field)
      | _ -> ""
    in
    fail
      span
      Type_mismatch
      (Printf.sprintf
         "unnest gives each item of a vector its own row, but %s holds one %s in each \
          row%s"
         name
         (T.display (T.present held))
         instead)
;;

let unnest context span (t : C.table) g =
  let columns = List.map (fun (x : Syntax.expr) -> resolve t x, x.span) (positional g) in
  let names = List.map fst columns in
  if names = []
  then
    fail
      span
      Wrong_arguments
      "unnest needs the column whose vectors it opens, as in unnest(tags, empty = drop)";
  if not (distinct names) then fail span Duplicate_name "unnest names a column twice";
  let items = List.map (fun (name, at) -> name, items at t name) columns in
  let shown = String.concat ", " names in
  let keep_empty =
    match get g Empty with
    | Some keep -> keep
    | None ->
      fail
        span
        Wrong_arguments
        (Printf.sprintf
           "A vector in %s may be empty. Say what its row becomes: empty = drop leaves \
            the row out, empty = keep gives one row where %s is missing"
           shown
           shown)
  in
  let given = policy context g in
  let absent = List.filter (fun name -> T.is_optional (typ t name)) names in
  if absent <> [] && given = None
  then
    fail
      span
      Missing_policy_required
      (Printf.sprintf
         "%s can be missing. Say what to do with those rows: missing = skip leaves them \
          out, missing = keep gives one row where it stays missing, missing = error \
          stops the run"
         (String.concat ", " absent));
  let secret = List.exists (fun name -> List.mem name t.restricted) names in
  let t = if absent = [] then t else apply_group_policy span given t absent in
  let t =
    match given with
    | Some (Skip | Fail) ->
      let present (name, held) =
        name, if List.mem name absent then T.present held else held
      in
      { t with schema = List.map present t.schema }
    | Some Keep | None -> t
  in
  let t =
    match names with
    | [ _ ] -> t
    | _ -> add span (Assert_aligned names) t
  in
  let opened (name, held) =
    match List.assoc_opt name items with
    | None -> name, held
    | Some item when keep_empty || (absent <> [] && given = Some Keep) ->
      let item = T.optional item in
      held_in_cell span item;
      name, item
    | Some item -> name, item
  in
  let order =
    Option.map
      (fun (order : C.order) -> { order with whole = false })
      (C.keep_order t Option.some)
  in
  let untouched name = not (List.mem name names) in
  let columns = List.map (fun name -> name, typ t name) names in
  let t = add span (Unnest { columns; keep_empty }) t in
  let t =
    { t with
      schema = List.map opened t.schema
    ; keys = []
    ; order
    ; refinements = List.filter (fun (name, _) -> untouched name) t.refinements
    ; relations = List.filter (fun (a, _, b, _) -> untouched a && untouched b) t.relations
    }
  in
  if secret then everything t else t
;;

let validate context span (t : C.table) g =
  let given = positional g in
  if given = [] then fail span Wrong_arguments "validate needs a condition to check";
  let missing = policy context g in
  let check (x : Syntax.expr) =
    let value = context.expression ?missing ~rows:Possibly_empty t x in
    if C.shape value <> Columnar
    then
      fail x.span Row_domain_mismatch "validate needs conditions on this table's columns";
    (match T.unify_base T.Bool (T.scalar value.typ) with
     | () -> ()
     | exception T.Mismatch ->
       fail x.span Type_mismatch "validate checks conditions, which are TRUE or FALSE");
    if T.is_optional value.typ && missing = None
    then
      fail
        x.span
        Optional_condition
        "This condition is missing where its inputs are missing. Say what those rows do \
         to the failure fraction: missing = skip leaves them out, missing = keep leaves \
         it undefined, missing = error stops the run";
    ( { C.condition = Format.expression x
      ; policy = Option.value missing ~default:C.Skip
      ; warn_above = get g Warn_above
      ; stop_above = get g Stop_above
      }
    , value )
  in
  let checks = List.map check given in
  List.fold_left
    (fun checked (_, x) -> with_local_orders checked x)
    (List.fold_left
       (fun checked (_, x) -> ordered_for (positional_reduction x) t checked)
       t
       checks)
    checks
  |> add span (Validate checks)
;;

let domain context (t : C.table) (label, (x : Syntax.expr)) =
  let observed (x : Syntax.expr) =
    match x.form with
    | Name ((Bare | Column), n) ->
      ignore (column x.span t n);
      n
    | _ ->
      fail
        x.span
        Wrong_arguments
        (Printf.sprintf
           "`%s` is not a domain, because it is neither a column nor values with a name. \
            Write a column, `observed(a, b)`, or `name := values`"
           (Format.expression x))
  in
  match label, x.form with
  | None, Call ({ form = Name (Bare, "observed"); _ }, columns) ->
    if columns = []
    then
      fail
        x.span
        Wrong_arguments
        "`observed()` has no columns, but it stands for the combinations of the columns \
         in it. Write `observed(a, b)`";
    C.Observed
      (List.map
         (function
           | None, x -> observed x
           | Some label, (x : Syntax.expr) ->
             fail
               x.span
               Wrong_arguments
               (Printf.sprintf
                  "`%s` is a name, but `observed` takes columns of the table without \
                   names. Write `observed(%s)`"
                  (label_name (argument_label label))
                  (Format.expression x)))
         columns)
  | None, _ -> Observed [ observed x ]
  | Some argument, _ ->
    let name = label_name (argument_label argument) in
    let values = context.expression ~rows:Nonempty t x in
    let values =
      match T.field 1 (C.row t) name, T.vector_element values.typ with
      | Some stored, Some element
        when T.repr (T.scalar stored) = Float && T.repr (T.scalar element) = Int ->
        Terms.to_float values
      | _ -> values
    in
    let element =
      match T.vector_element values.typ with
      | Some element -> element
      | None ->
        fail
          x.span
          Wrong_arguments
          (Printf.sprintf
             "`%s` is one value, but the domain of `%s` is a vector. Write `%s := [%s]`"
             (Format.expression x)
             name
             name
             (Format.expression x))
    in
    if T.is_optional element
    then fail x.span Wrong_arguments "The values you give a domain cannot be missing";
    ignore (storable x.span (C.retype element values));
    if C.reads_rows values && C.computed_domain values = None
    then
      fail
        x.span
        Unsupported_feature
        "Values that read the table are a range or a list, such as min(year)..max(year) \
         or [min(year), max(year)]";
    Supplied { name; holds = element; values }
;;

let every_level span policy t (_, (x : Syntax.expr)) domain =
  match x.form, domain with
  | Name _, C.Observed [ name ] ->
    let held = typ t name in
    (match T.scalar held with
     | Enum _ ->
       let present = T.present { held with shape = T.known_shape Scalar } in
       let level tag = make span present (C.Construct (tag, [])) in
       let levels =
         let order = Option.get (T.enum_order held) in
         List.map level order.listing
       in
       let holds, values =
         if T.is_optional held && policy = Some C.Keep
         then T.optional present, levels @ [ make span (T.optional present) C.Absent ]
         else present, levels
       in
       C.Supplied { name; holds; values = make span (T.vector holds) (List values) }
     | _ -> domain)
  | _ -> domain
;;

(* The combinations a table's domains span, and the table they are read from. *)
let grid context span (t : C.table) g =
  let within = grouping span t g in
  let domains = List.map (domain context t) g.rest in
  if domains = []
  then fail span Wrong_arguments (g.verb ^ " needs a column or a domain to combine");
  let observed =
    List.concat_map
      (function
        | C.Observed names -> names
        | Supplied _ -> [])
      domains
  in
  let columns = C.grid_columns { among = []; within; domains; present = false } in
  if not (distinct columns)
  then fail span Duplicate_name (g.verb ^ " uses a column in two domains");
  let policy =
    group_policy
      context
      span
      t
      ~missing:(get g Missing)
      ~group_missing:(get g Group_missing)
      (within @ observed)
  in
  let t =
    if policy = Some C.Fail
    then apply_group_policy span policy t (within @ observed)
    else t
  in
  let domains = List.map2 (every_level span policy t) g.rest domains in
  let grid = { C.among = t.schema; within; domains; present = policy = Some Skip } in
  t, grid, within @ observed
;;

let hiding (t : C.table) grid columns (result : C.table) =
  if
    List.exists (fun c -> List.mem c t.restricted) columns
    || List.exists (private_ t) (C.grid_expressions grid)
  then everything result
  else
    { result with
      restricted = List.filter (fun n -> List.mem n t.restricted) (C.names result)
    }
;;

let expand context span (t : C.table) g =
  let t, grid, observed = grid context span t g in
  let columns = C.grid_columns grid in
  let holds name =
    match
      List.find_map
        (function
          | C.Supplied s when s.name = name -> Some s.holds
          | Supplied _ | Observed _ -> None)
        grid.domains
    with
    | Some typ -> typ
    | None -> if grid.present then T.present (typ t name) else typ t name
  in
  let schema = List.map (fun n -> n, holds n) columns in
  let expanded = reshaped (add span (Expand grid) t) observed schema ~hidden:[] in
  hiding t grid observed { expanded with keys = [ columns ]; relations = [] }
;;

let complete context span (t : C.table) g =
  let t, grid, observed = grid context span t g in
  let columns = C.grid_columns grid in
  List.iter
    (function
      | C.Observed _ -> ()
      | Supplied { name; holds; values : C.expr } ->
        let stored = column values.span t name in
        (match T.unify_base (T.scalar stored) (T.scalar holds) with
         | () -> Terms.tied values.span stored holds
         | exception T.Mismatch ->
           fail
             values.span
             Type_mismatch
             (Printf.sprintf "The values for %s do not have the column's type" name)))
    grid.domains;
  let everywhere = Option.value (get g Explicit) ~default:false in
  let given = Option.value (get g Fill) ~default:[] in
  if not (distinct (List.map fst given))
  then fail span Duplicate_name "fill names a column twice";
  let t, fill =
    List.fold_left
      (fun (t, fill) (name, (x : Syntax.expr)) ->
         ignore (column x.span t name);
         if List.mem name columns
         then
           fail
             x.span
             Wrong_arguments
             (Printf.sprintf "%s is a domain, so fill cannot give it a value" name);
         let value = context.expression ~rows:Possibly_empty t x in
         if
           C.shape value = Columnar
           || C.reduces value
           || T.vector_element value.typ <> None
         then fail x.span Scalar_required "A fill is a single value, such as 0";
         let stored = make x.span (T.column (typ t name)) (Column name) in
         let widened, value, base = Terms.common x.span stored value in
         Terms.tied x.span stored.typ value.typ;
         let t =
           if widened == stored
           then t
           else (
             let typ = { (typ t name) with base } in
             let t = add span (Mutate { name; value = widened; by = [] }) t in
             { t with
               schema =
                 List.map (fun (n, old) -> n, if n = name then typ else old) t.schema
             })
         in
         t, (name, value) :: fill)
      (t, [])
      given
  in
  let fill = List.rev fill in
  let schema =
    List.map
      (fun (n, typ) ->
         ( n
         , if List.mem n columns
           then typ
           else (
             match List.assoc_opt n fill with
             | None -> T.optional typ
             | Some (value : C.expr) ->
               if T.is_optional value.typ
               then T.optional typ
               else if everywhere
               then T.present typ
               else typ) ))
      t.schema
  in
  let kept = C.unique t columns in
  let completed =
    reshaped (add span (Complete { grid; fill; everywhere }) t) observed schema ~hidden:[]
  in
  hiding
    t
    grid
    observed
    { completed with keys = (if kept then [ columns ] else []); relations = [] }
;;

(* Columns of the same name meet at one type; one a table lacks is optional. *)
let bind_rows context span (t : C.table) g =
  let others = List.map context.table (positional g) in
  if others = [] then fail span Wrong_arguments "bind_rows needs a table to add";
  let tables = t :: others in
  let names =
    List.fold_left
      (fun names (t : C.table) ->
         names @ List.filter (fun n -> not (List.mem n names)) (C.names t))
      []
      tables
  in
  let shared name =
    let found = List.map (fun (t : C.table) -> List.assoc_opt name t.schema) tables in
    let types = List.filter_map Fun.id found in
    let element =
      List.fold_left
        (fun acc typ ->
           match T.repr acc, T.scalar typ with
           | Int, Float | Float, Int -> T.Float
           | _, scalar ->
             (try T.unify_base acc scalar with
              | T.Mismatch ->
                fail
                  span
                  Type_mismatch
                  (Printf.sprintf
                     "The column %s has different types in these tables, so their rows \
                      do not bind. Convert one, or select it away"
                     name));
             acc)
        (T.scalar (List.hd types))
        types
    in
    let typ = { (T.single element) with order = Terms.followed span 1 types } in
    ( name
    , if List.mem None found || List.exists T.is_optional types
      then T.optional typ
      else typ )
  in
  let schema = List.map shared names in
  let tables =
    List.map
      (fun (t : C.table) ->
         List.fold_left
           (fun t name -> relisted span t name (List.assoc name schema))
           t
           (C.names t))
      tables
  in
  { C.source = Bind_rows tables
  ; stages_rev = []
  ; schema
  ; rest = None
  ; keys = []
  ; order = None
  ; restricted =
      List.filter
        (fun n -> List.exists (fun (t : C.table) -> List.mem n t.restricted) tables)
        names
  ; refinements = []
  ; relations = []
  }
;;

let join_key_policy context span g (left : C.table) (right : C.table) on =
  let explicit = get g Missing in
  if explicit = Some C.Keep
  then
    fail
      span
      Wrong_arguments
      (g.verb
       ^ " takes missing = skip or missing = error: a missing key never matches, so \
          there is nothing to keep");
  let optional t key = T.is_optional (typ t key) in
  match List.find_opt (fun key -> optional left key || optional right key) on with
  | None -> left, right
  | Some key ->
    let require t =
      if List.exists (optional t) on
      then apply_group_policy span (Some C.Fail) t on
      else t
    in
    (match explicit, context.missing with
     | Some C.Skip, _ | None, Some Skip -> left, right
     | Some Fail, _ | None, Some Fail -> require left, require right
     | Some Keep, _ | None, (Some Keep | None) ->
       fail
         span
         Missing_policy_required
         (Printf.sprintf
            "The join key %s can be missing, and a missing key never matches. Say what \
             to do with those rows: missing = skip leaves them unmatched, missing = \
             error stops the run"
            key))
;;

let join context span (kind : C.join_kind) (left : C.table) g : C.table =
  let verb = g.verb in
  let right =
    match positional g with
    | [ x ] -> context.table x
    | [] -> fail span Wrong_arguments "A join needs the table to join"
    | _ -> fail span Wrong_arguments (verb ^ " takes one table")
  in
  let pairs =
    match get g Join_by with
    | Some pairs -> pairs
    | None -> fail span Join_keys (verb ^ join_keys)
  in
  let on = List.map fst pairs in
  let covered =
    match get g Unmatched, kind with
    | Some true, (Semi | Anti) ->
      fail span Wrong_arguments ("unmatched = error is not available on " ^ verb)
    | covered, _ -> covered = Some true
  in
  let declared = get g Relationship in
  let right =
    match List.filter (fun (l, r) -> l <> r) pairs with
    | [] -> right
    | renamed -> renamed_columns span right renamed
  in
  List.iter
    (fun key ->
       not_a_key span left [ key ];
       let left = column span left key
       and right = column span right key in
       try T.unify_base (T.scalar left) (T.scalar right) with
       | T.Mismatch | Diagnostic.Error _ ->
         fail
           span
           Join_keys
           (match on with
            | [ _ ] -> "The join keys have different types"
            | _ -> "The join key " ^ key ^ " has a different type in each table"))
    on;
  let right =
    List.fold_left
      (fun right key -> relisted span right key (column span left key))
      right
      on
  in
  let right_key key =
    { (column span right key) with order = (column span left key).order }
  in
  let left, right = join_key_policy context span g left right on in
  let relationship =
    match declared, kind with
    | Some r, _ -> Some r
    | None, (Semi | Anti) -> None
    | None, (Left | Inner) when unique right on -> Some C.Many_to_one
    | None, Right when unique left on -> Some One_to_many
    | None, Full when unique left on && unique right on -> Some One_to_one
    | None, _ ->
      fail
        span
        Join_relationship
        (verb
         ^ " needs relationship = one_to_one, many_to_one, one_to_many or many_to_many: \
            no key proves how many rows match on "
         ^ String.concat ", " on)
  in
  let optional_left = kind = Right || kind = Full
  and optional_right = kind = Left || kind = Full in
  let lift optional typ =
    let typ = if optional then T.optional typ else typ in
    held_in_cell span typ;
    typ
  in
  let schema =
    List.map
      (fun (n, typ) ->
         ( n
         , if List.mem n on
           then (
             match kind with
             | Right -> right_key n
             | Full -> lift (T.is_optional (right_key n)) typ
             | Left | Inner | Semi | Anti -> typ)
           else lift optional_left typ ))
      left.schema
    @ List.filter_map
        (fun (n, typ) ->
           if List.mem n on || kind = Semi || kind = Anti
           then None
           else (
             if List.mem_assoc n left.schema
             then fail span Join_collision ("Both tables have a column named " ^ n);
             Some (n, lift optional_right typ)))
        right.schema
  in
  let at_most_one_right =
    match relationship with
    | Some (One_to_one | Many_to_one) -> true
    | _ -> kind = Semi || kind = Anti
  and at_most_one_left =
    match relationship with
    | Some (One_to_one | One_to_many) -> true
    | _ -> false
  in
  let keys =
    ((if at_most_one_right && kind <> Right && kind <> Full then left.keys else [])
     @ if at_most_one_left && (kind = Right || kind = Inner) then right.keys else [])
    |> List.filter (List.for_all (fun c -> List.mem_assoc c schema))
  in
  let hidden =
    left.restricted @ List.filter (fun n -> List.mem_assoc n schema) right.restricted
  in
  { source = Join { left; right; on; kind; relationship; covered }
  ; stages_rev = []
  ; schema
  ; rest = None
  ; keys
  ; order = None
  ; restricted =
      (if List.exists (fun key -> List.mem key hidden) on
       then List.map fst schema
       else hidden)
  ; refinements = []
  ; relations = []
  }
;;

let as_in_table span (t : C.table) (verb : Verb.t) (arguments : arguments) =
  let named name = Terms.written_column span (C.names t) name in
  let rec column (x : Syntax.expr) =
    match x.form with
    | Name (((Bare | Column) as reference), name) ->
      { x with form = Name (reference, named name) }
    | Tuple xs -> { x with form = Tuple (List.map column xs) }
    | List xs -> { x with form = List (List.map column xs) }
    | Unary (Negate, excluded) -> { x with form = Unary (Negate, column excluded) }
    | Range (first, last) -> { x with form = Range (column first, column last) }
    | Call (f, arguments) ->
      { x with form = Call (f, List.map (fun (label, x) -> label, column x) arguments) }
    | _ -> x
  in
  let computes =
    match verb with
    | Filter | Mutate | Summarize -> true
    | _ -> false
  in
  List.map
    (fun (label, (x : Syntax.expr)) ->
       match label, x.form with
       | None, Literal (Text name) when not computes ->
         label, { x with form = Literal (Text (named name)) }
       | Some (Defines (Plain name | Quoted name)), _
         when verb = Mutate && named name <> name ->
         Some (Defines (Quoted (named name))), x
       | None, Call ({ form = Name (Bare, "across"); _ }, _) -> label, column x
       | (None | Some (Defines _)), _ when computes -> label, x
       | _ -> label, column x)
    arguments
;;

let apply context span (verb : Verb.t) (t : C.table) arguments =
  let arguments = as_in_table span t verb arguments in
  let g = given span (Verb.declaration verb) arguments in
  match verb with
  | Filter -> filter context span t g
  | Mutate -> mutate context span t g
  | Select -> select context span t g.rest
  | Summarize -> summarize context span t g
  | Arrange -> arrange context span t g
  | Slice_head -> slice_head context span t g
  | Slice_sample -> slice_sample context span t g
  | Slice_min -> extreme context span t g Ascending
  | Slice_max -> extreme context span t g Descending
  | Distinct ->
    let missing = get g Missing in
    let group_missing = get g Group_missing in
    let rest = g.rest in
    let projected = if rest = [] then t else select context span t rest in
    let columns = C.names projected in
    let policy = group_policy context span projected ~missing ~group_missing columns in
    let projected = apply_group_policy span policy projected columns in
    let t = add span (Distinct columns) projected in
    let t = { t with keys = [ columns ]; order = None } in
    if List.exists (fun c -> List.mem c t.restricted) columns then everything t else t
  | Assert_key ->
    let columns =
      List.map
        (fun (x : Syntax.expr) ->
           let n = column_name x in
           ignore (column x.span t n);
           n)
        (positional g)
    in
    if columns = [] then fail span Wrong_arguments "assert_key needs at least one column";
    let schema =
      List.map
        (fun (n, typ) -> n, if List.mem n columns then T.present typ else typ)
        t.schema
    in
    add span (Assert_key columns) { t with schema; keys = columns :: t.keys }
  | Pivot_longer -> pivot_longer context span t g
  | Pivot_wider -> pivot_wider context span t g
  | Unnest -> unnest context span t g
  | Join kind -> join context span kind t g
  | Bind_rows -> bind_rows context span t g
  | Validate -> validate context span t g
  | Expand -> expand context span t g
  | Complete -> complete context span t g
;;
