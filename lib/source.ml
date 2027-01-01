open Syntax
module T = Types
module C = Draft
open Scope

let readers =
  [ ( "read_csv"
    , ((Csv : Input.format), "(String, schema = {..}) -> Table; reads a CSV file") )
  ; "read_tsv", (Tsv, "(String, schema = {..}) -> Table; reads a TSV file")
  ; "read_parquet", (Parquet, "(String, schema = {..}) -> Table; reads a Parquet file")
  ]
;;

let tables =
  List.map (fun (n, (_, doc)) -> n, doc) readers
  @ [ "load", "(contract table) -> Table; reads a table declared in a contract" ]
;;

let mem n = List.mem_assoc n tables
let column_names n = n = "col_names"
let names = tables @ [ "col_names", "(Table) -> [String]; the column names, in order" ]

let supported span name : Input.physical -> T.t = function
  | Supported t -> T.single t
  | Empty -> T.single String
  | Beyond_int_range ->
    fail
      span
      Int_range
      (Printf.sprintf
         "Column %s holds whole numbers outside the Int range %s; read it as text with \
          schema = {%s: String}"
         name
         Integer.range
         name)
  | Beyond_whole_seconds ->
    fail
      span
      Unsupported_column_type
      (Printf.sprintf
         "Column %s holds times that are not whole seconds from 00:00:00 to 23:59:59, \
          which a Time cannot hold"
         name)
  | Unsupported other ->
    fail
      span
      Unsupported_column_type
      (Printf.sprintf "Column %s has unsupported type %s" name other)
;;

let column_bases = T.[ Int; Float; Bool; String; Date; Time ]

let declared env span format (c : Input.column) annotation =
  let text =
    match (format : Input.format) with
    | Csv | Tsv -> true
    | Parquet -> false
  in
  let resolve f = Diagnostic.locate span (fun () -> f env [] 0 annotation) in
  let t = resolve Terms.annotation in
  let refined =
    match T.repr (T.present t).base with
    | Newtype { within = Some _; _ } -> true
    | _ -> Option.is_some (resolve Terms.requirement)
  in
  if refined
  then fail span Wrong_arguments ("Schema column " ^ c.name ^ " cannot be refined");
  let optional, inner =
    match T.option_value t with
    | Some inner -> true, inner
    | None -> false, t
  in
  let base =
    match T.repr inner.base with
    | Enum enumeration -> T.stored_base enumeration
    | base -> T.representation base
  in
  if not (List.mem base column_bases && T.shape_now inner.shape = Some Scalar)
  then
    fail
      span
      Wrong_arguments
      ("Schema column "
       ^ c.name
       ^ " must be Int, Float, Bool, String, Date or Time, or an enum or newtype, \
          optionally with ?");
  let display b = T.display (T.single b) in
  (match c.typ, base with
   | Supported physical, _ when physical = base -> ()
   | Empty, _ -> ()
   | _, String when text -> ()
   | (Supported Int | Beyond_int_range), Float when text -> ()
   | (Supported Int | Beyond_int_range), String -> ()
   | Supported physical, _ ->
     fail
       span
       Type_mismatch
       (Printf.sprintf
          "Column %s is %s in the file, not %s"
          c.name
          (display physical)
          (display base))
   | physical, _ -> ignore (supported span c.name physical : T.t));
  let missing =
    match c.missing, base with
    | Never, _ -> false
    | Only_nan, String when text -> false
    | (Only_nan | Blank), _ -> true
  in
  if missing && not optional
  then
    fail
      span
      Type_mismatch
      (Printf.sprintf
         "Column %s has missing values; declare it %s: %s?"
         c.name
         c.name
         (display inner.base));
  if optional then T.optional (T.single inner.base) else T.single inner.base
;;

let schema_columns env span format file fields =
  let columns = List.map (fun (c : Input.column) -> c.name) file in
  let fields =
    List.map (fun (name, t) -> Terms.written_column span columns name, t) fields
  in
  let names = List.map fst fields in
  List.iter
    (fun n ->
       if List.length (List.filter (String.equal n) names) > 1
       then fail span Duplicate_name ("The schema declares column " ^ n ^ " twice");
       if not (List.exists (fun (c : Input.column) -> c.name = n) file)
       then fail span Unknown_column ("The file has no column " ^ n))
    names;
  List.map
    (fun (c : Input.column) ->
       match List.assoc_opt c.name fields with
       | Some annotation -> c.name, declared env span format c annotation
       | None ->
         fail
           span
           Wrong_arguments
           ("The file has column " ^ c.name ^ ", which the schema does not declare"))
    file
;;

let table_of ?(keys = []) ?(restricted = []) source schema : C.table =
  { source
  ; stages_rev = []
  ; schema
  ; rest = None
  ; keys
  ; order = None
  ; restricted
  ; refinements = []
  ; relations = []
  }
;;

let physical (t : T.t) =
  match T.repr t.base with
  | Enum enumeration -> { t with base = T.stored_base enumeration }
  | _ -> t
;;

let nominal span columns (t : C.table) =
  List.fold_left
    (fun (t : C.table) (name, (typ : T.t)) ->
       match T.repr typ.base with
       | Enum { levels; _ } ->
         let text = Terms.make span (T.column (physical typ)) (Column name) in
         let value =
           Terms.make
             span
             (T.column typ)
             (Builtin (Parse (Stored_value levels, Fails), [ text ]))
         in
         { (C.add_stage span (Mutate { name; value; by = [] }) t) with
           schema = List.map (fun (n, held) -> n, if n = name then typ else held) t.schema
         }
       | _ -> t)
    t
    columns
;;

let unreadable env span written path names =
  let closest =
    match Terms.closest (Filename.basename path) names with
    | Some name -> "; the closest existing name is " ^ name
    | None -> ""
  in
  fail
    span
    Unreadable_input
    (Printf.sprintf
       "No file %s: it resolves to %s under the project root %s%s"
       written
       (Location.slashed path)
       (Location.slashed env.directory)
       closest)
;;

let read env span reader written schema =
  let path = Location.absolute ~root:env.directory written in
  Option.iter (unreadable env span written path) (env.inputs.absent path);
  let expected, _ = List.assoc reader readers in
  let format = Input.format path in
  if format <> expected
  then fail span Unreadable_input (reader ^ " cannot read " ^ Filename.basename path);
  let file = Diagnostic.locate span (fun () -> env.inputs.columns path) in
  let columns =
    match schema with
    | Some fields -> schema_columns env span format file fields
    | None ->
      List.map
        (fun (c : Input.column) ->
           let t = supported span c.name c.typ in
           c.name, if c.missing = Never then t else T.optional t)
        file
  in
  let stored = List.map (fun (name, typ) -> name, physical typ) columns in
  let t =
    table_of
      (Read
         { path
         ; location =
             (if Location.rooted written
              then path
              else Location.relative ~root:env.directory path)
         ; digest = env.inputs.digest path
         ; format
         ; columns = stored
         })
      stored
    |> nominal span columns
  in
  match schema with
  | Some fields when List.map fst fields <> List.map fst columns ->
    let names = List.map fst fields in
    { t with
      schema = List.map (fun n -> n, List.assoc n columns) names
    ; stages_rev = { C.step = Select names; at = span } :: t.stages_rev
    }
  | _ -> t
;;

let load env span contract_name n =
  let contract =
    match lookup env contract_name with
    | Some (Contract c) -> c
    | _ -> fail span Unknown_name (contract_name ^ " is not a contract")
  in
  let table =
    match List.find_opt (fun (t : Contract.table) -> t.name = n) contract.tables with
    | Some t -> t
    | None -> fail span Unknown_table ("Unknown contracted table " ^ n)
  in
  let path =
    match table.parquet with
    | Some p -> p
    | None ->
      fail span Wrong_arguments ("Contracted table " ^ n ^ " has no Parquet source")
  in
  let physical =
    List.map (fun (c : Input.column) -> c.name, c.typ) (env.inputs.columns path)
  in
  let columns =
    List.map
      (fun (c : Contract.column) ->
         let t =
           match List.assoc_opt c.name physical with
           | Some typ -> supported span c.name typ
           | None ->
             fail
               span
               Unknown_column
               ("Contract column " ^ c.name ^ " is missing from the file")
         in
         c.name, if c.required then t else T.optional t)
      table.columns
  in
  let flagged f =
    List.filter_map
      (fun (c : Contract.column) -> if f c then Some c.name else None)
      table.columns
  in
  let primary = flagged (fun c -> c.primary) in
  table_of
    ~keys:
      ((if primary = [] then [] else [ primary ])
       @ List.map (fun n -> [ n ]) (flagged (fun c -> c.unique)))
    ~restricted:(flagged (fun c -> c.restricted))
    (Load
       { contract
       ; table
       ; file =
           { path
           ; location = Location.relative ~root:env.directory path
           ; digest = env.inputs.digest path
           ; format = Parquet
           ; columns
           }
       })
    columns
;;

let rec substitute bindings : Syntax.annotation -> Syntax.annotation = function
  | Named (n, []) when List.mem_assoc n bindings -> List.assoc n bindings
  | Named (n, args) -> Named (n, List.map (substitute bindings) args)
  | Arow (fields, rest) ->
    Arow (List.map (fun (n, a) -> n, substitute bindings a) fields, rest)
  | Atuple ts -> Atuple (List.map (substitute bindings) ts)
  | Alist t -> Alist (substitute bindings t)
  | Aarrow (a, b) -> Aarrow (substitute bindings a, substitute bindings b)
  | Optional a -> Optional (substitute bindings a)
  | Refined (a, r) -> Refined (substitute bindings a, r)
;;

let rec schema_fields env span : Syntax.annotation -> (string * Syntax.annotation) list
  = function
  | Arow (fields, None) -> fields
  | Named (n, args) when List.mem_assoc n env.aliases ->
    let params, body = List.assoc n env.aliases in
    if List.length params <> List.length args
    then fail span Unknown_type ("Wrong number of type arguments to " ^ n);
    schema_fields env span (substitute (List.combine params args) body)
  | _ ->
    fail
      span
      Wrong_arguments
      "schema = takes a record type such as {id: String, visits: Int?}, or the name of \
       one"
;;

let table env span name ~location (args : (argument option * Syntax.expr) list) =
  match name, args with
  | reader, (None, target) :: options when List.mem_assoc reader readers ->
    let path = location target in
    let schema =
      match options with
      | [] -> None
      | [ (Some (Configures (Plain "schema")), ({ form = Type_literal t; _ } as value)) ]
        -> Some (schema_fields env value.span t)
      | [ (Some (Configures (Plain "schema")), value) ] ->
        fail
          value.span
          Wrong_arguments
          "schema = takes a record type such as {id: String, visits: Int?}"
      | _ ->
        fail span Wrong_arguments "A reader takes a file path and an optional schema ="
    in
    read env span reader path schema
  | "load", [ (None, { form = Field ({ form = Name (Bare, d); _ }, n); _ }) ] ->
    load env span d n
  | _ -> fail span Wrong_arguments "A reader takes one file path"
;;
