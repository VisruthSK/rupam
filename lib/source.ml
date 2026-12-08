open Syntax
module T = Types
module C = TransformIR
open Scope

let readers =
  [ "read_csv", ((Csv : Input.format), "(String) -> Table; reads a CSV file")
  ; "read_tsv", (Tsv, "(String) -> Table; reads a TSV file")
  ; "read_parquet", (Parquet, "(String) -> Table; reads a Parquet file")
  ]
;;

let names =
  List.map (fun (n, (_, doc)) -> n, doc) readers
  @ [ "load", "(contract table) -> Table; reads a table declared in a contract" ]
;;

let mem n = List.mem_assoc n names

let supported span name : Input.physical -> T.t = function
  | Supported t -> T.single t
  | Beyond_int_range ->
    fail
      span
      Int_range
      (Printf.sprintf
         "Column %s holds whole numbers outside the Int range %s"
         name
         Integer.range)
  | Unsupported other ->
    fail
      span
      Unsupported_column_type
      (Printf.sprintf "Column %s has unsupported type %s" name other)
;;

let table_of ?(keys = []) ?(restricted = []) source schema : C.table =
  { source
  ; stages = []
  ; schema
  ; rest = None
  ; keys
  ; order = None
  ; restricted
  ; refinements = []
  ; relations = []
  }
;;

let read env span reader path =
  let path =
    if Filename.is_relative path then Filename.concat env.directory path else path
  in
  let expected, _ = List.assoc reader readers in
  let format = Input.format path in
  if format <> expected
  then fail span Unreadable_input (reader ^ " cannot read " ^ Filename.basename path);
  let columns =
    List.map
      (fun (c : Input.column) ->
         let t = supported span c.name c.typ in
         c.name, if c.nullable then T.optional t else t)
      (Diagnostic.locate span (fun () -> env.inputs.columns path))
  in
  table_of (Read { path; digest = env.inputs.digest path; format; columns }) columns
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
       ; file = { path; digest = env.inputs.digest path; format = Parquet; columns }
       })
    columns
;;

let table env span name (args : (label option * Syntax.expr) list) =
  match name, args with
  | reader, [ (None, { form = Literal (Text path); _ }) ]
    when List.mem_assoc reader readers -> read env span reader path
  | "load", [ (None, { form = Field ({ form = Name (Bare, d); _ }, n); _ }) ] ->
    load env span d n
  | _ -> fail span Wrong_arguments "A reader takes one file path"
;;
