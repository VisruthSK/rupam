open Rupam
open Rupam_native

type status = Rupam_case.Case.status =
  | Active
  | Pending
  | Dialect of Target.t list

type outcome =
  { typ : string option
  ; value : string option
  ; diagnostic : string option
  ; message : string option
  ; refinements : string option
  ; validations : string option
  }

type t =
  { id : string
  ; status : status
  ; source : string option
  ; expect : outcome
  }

type result =
  | Passed
  | Failed of string list
  | Unspecified

let load file =
  let document =
    match Toml.Parser.from_filename file with
    | `Ok document -> document
    | `Error (message, _) -> failwith (file ^ ": " ^ message)
  in
  let get path = Toml.Lenses.get document path in
  let expected name = get Toml.Lenses.(key "expect" |-- table |-- key name |-- string) in
  let case = Rupam_case.Case.of_document ~file document in
  { id = case.id
  ; status = case.status
  ; source = get Toml.Lenses.(key "run" |-- table |-- key "source" |-- string)
  ; expect =
      { typ = expected "type"
      ; value = expected "value"
      ; diagnostic = expected "diagnostic"
      ; message = expected "message"
      ; refinements = expected "refinements"
      ; validations = expected "validations"
      }
  }
;;

let all directory =
  Sys.readdir directory
  |> Array.to_list
  |> List.filter (fun f -> Filename.check_suffix f ".toml")
  |> List.sort compare
  |> List.map (fun f -> load (Filename.concat directory f))
;;

let csv (names, rows) = String.concat "\n" (List.map (String.concat ",") (names :: rows))

(* The reference finds a pivot's columns as a session does, by running what precedes it. *)
let levels (env : Scope.env) table column =
  let found = Program.distinct_values table column in
  let typ = Ground.single (Table (Ground.closed found.schema)) in
  let show =
    Program.Show (Program.solved (Program.table_span table) typ (Program.table found))
  in
  let _, shown =
    Reference.run ~root:env.directory [] (List.rev (show :: env.pending_rev))
  in
  match List.map (fun (_, v) -> Reference.rows v) shown with
  | [ Some (_, rows) ] ->
    List.concat rows
    |> List.filter_map (fun cell ->
      match Yojson.Safe.from_string cell with
      | `String s -> Some s
      | _ | (exception Yojson.Json_error _) -> None)
    |> List.sort String.compare
  | _ -> invalid_arg "A pivot's levels are one table"
;;

let inputs = { Native.inputs with levels }

let shown_validations found =
  if found = []
  then None
  else Some (String.concat "\n" (List.map Validation.summary found))
;;

let consistent items =
  Option.iter
    (fun rule -> failwith ("The checked program breaks a rule: " ^ rule))
    (Program.violation items)
;;

let evaluate ?(root = Sys.getcwd ()) source =
  let found = ref [] in
  let report v = found := v :: !found in
  match
    let declarations = Frontend.read source in
    let scope, items =
      Elaborate.program
        (Elaborate.environment ~inputs ~directory:root ~strict:true ())
        declarations
    in
    consistent items;
    let env, shown = Reference.run ~report ~root [] items in
    match List.rev declarations, List.rev items with
    | { declaration = Let (name, Some _, _); _ } :: _, _ ->
      ( (match Scope.lookup scope name with
         | Some (Helper h) -> Some (Scope.signature h)
         | binding -> Option.bind binding Scope.describe)
      , None )
    | _, items ->
      (match items with
       | Program.Define (id, e) :: _ ->
         let render v =
           match Reference.rows v with
           | Some (names, rows) ->
             String.concat "\n" (List.map (String.concat ",") (names :: rows))
           | None -> Reference.display e.typ v
         in
         Some (Ground.display e.typ), Option.map render (List.assoc_opt id.stamp env)
       | (Show e | Write (e, _)) :: _ ->
         ( Some (Ground.display e.typ)
         , Option.map
             (fun ((e : Program.expr), v) -> Reference.display e.typ v)
             (List.nth_opt (List.rev shown) 0) )
       | Variant _ :: _ | [] -> None, None)
  with
  | typ, value ->
    { typ
    ; value
    ; diagnostic = None
    ; message = None
    ; refinements = None
    ; validations = shown_validations (List.rev !found)
    }
  | exception exn ->
    let d = Diagnostic.of_exn exn in
    { typ = None
    ; value = None
    ; diagnostic = Some (Diagnostic.name d.code)
    ; message = Some d.message
    ; refinements = None
    ; validations = None
    }
;;

let cell typ (value : Arrow_result.value) =
  match value with
  | Missing -> "None"
  | Unsupported -> "?"
  | Bool b -> Display.bool b
  | Int i -> Int64.to_string i
  | Float f -> Display.float f
  | Text s when Ground.levels typ <> None -> s
  | Text s -> Display.quote s
  | Date d -> Display.date_literal (Calendar.to_iso d)
  | Time t -> Display.time_literal (Time_of_day.to_iso t)
  | List _ | Record _ -> Page.literal typ value
;;

let rows session name =
  let result = Session.result session (Session.table session name) in
  let schema = (Session.table session name).schema in
  ( List.map fst schema
  , List.init (Session.total result) (fun row ->
      List.map (fun (n, typ) -> cell typ (snd (Session.cell result ~row n))) schema) )
;;

let rec fits (typ : Ground.t) (value : Arrow_result.value) =
  match value, Ground.scalar typ with
  | List items, Nested vector -> Array.for_all (fits (Ground.position vector)) items
  | Record parts, Record { fields; _ } ->
    Ground.is_optional typ
    || List.for_all
         (fun (name, typ) ->
            Array.exists (fun (n, part) -> n = name && fits (Ground.cell typ) part) parts)
         fields
  | Missing, _ -> Ground.is_optional typ
  | Bool _, Bool
  | Int _, Int
  | Float _, Float
  | Text _, (String | Variant _)
  | Date _, Date
  | Time _, Time -> true
  | ( ( Unsupported
      | Bool _
      | Int _
      | Float _
      | Text _
      | Date _
      | Time _
      | List _
      | Record _ )
    , _ ) -> false
;;

let misfit session name =
  let table = Session.table session name in
  let result = Session.result session table in
  List.find_map
    (fun (column, _) ->
       Seq.find_map
         (fun row ->
            let typ, value = Session.cell result ~row column in
            if fits typ value
            then None
            else
              Some
                (Printf.sprintf
                   "%s in row %d of %s holds %s, which is not %s"
                   column
                   (row + 1)
                   name
                   (cell typ value)
                   (Ground.display typ)))
         (Seq.init (Session.total result) Fun.id))
    table.schema
;;

let advertised session name =
  List.find_map
    (function
      | Program.Define (id, e) when id.name = name -> Some (Ground.display e.typ)
      | Define _ | Variant _ | Show _ | Write _ -> None)
    (List.rev (Session.items session))
;;

let on_session session source =
  let last_value events =
    List.fold_left
      (fun last -> function
         | Session.Value (text, typ) -> Some (Ground.display typ), Some text
         | _ -> last)
      (None, None)
      events
  in
  let found = ref [] in
  match
    let items = Frontend.read source in
    let events = Session.submit session items in
    List.iter
      (function
        | Session.Validated checks -> found := List.rev_append checks !found
        | _ -> ())
      events;
    match List.rev items with
    | { declaration = Let (name, Some _, _); _ } :: _ ->
      ( (match Scope.lookup (Session.env session) name with
         | Some (Helper h) -> Some (Scope.signature h)
         | binding -> Option.bind binding Scope.describe)
      , None )
    | { declaration = Let (name, _, _); _ } :: _ ->
      (match Session.table session name with
       | _ -> advertised session name, Some (csv (rows session name))
       | exception Diagnostic.Error _ ->
         last_value (Session.submit session (Frontend.read name)))
    | _ -> last_value events
  with
  | typ, value ->
    { typ
    ; value
    ; diagnostic = None
    ; message = None
    ; refinements = None
    ; validations = shown_validations (List.rev !found)
    }
  | exception exn ->
    let d = Diagnostic.of_exn exn in
    { typ = None
    ; value = None
    ; diagnostic = Some (Diagnostic.name d.code)
    ; message = Some d.message
    ; refinements = None
    ; validations = None
    }
;;

type ordering =
  | Total
  | Sorted_by of string list

let ordering source =
  match
    Elaborate.program
      (Elaborate.environment ~inputs ~directory:"." ~strict:true ())
      (Frontend.read source)
  with
  | _, items ->
    (match List.rev items with
     | ( Define (_, { node = Embedded (Transform (Table t)); _ })
       | Show { node = Embedded (Transform (Table t)); _ }
       | Write ({ node = Embedded (Transform (Table t)); _ }, _) )
       :: _ ->
       (match Program.totality t, Program.sorted_by t with
        | Total, _ -> Total
        | (Unordered | Unproved _ | Unprovable), sorted ->
          Sorted_by (Option.value sorted ~default:[]))
     | _ -> Total)
  | exception _ -> Total
;;

let refinements source =
  match
    Elaborate.program
      (Elaborate.environment ~inputs ~directory:"." ~strict:true ())
      (Frontend.read source)
  with
  | env, _ ->
    (match List.rev (Scope.bindings env) with
     | (_, _, description) :: _ ->
       let marker = " where " in
       let rec find i =
         if i + String.length marker > String.length description
         then ""
         else if String.sub description i (String.length marker) = marker
         then
           String.sub
             description
             (i + String.length marker)
             (String.length description - i - String.length marker)
         else find (i + 1)
       in
       Some (find 0)
     | [] -> None)
  | exception _ -> None
;;

let contains text part =
  let n = String.length part in
  let rec from i =
    i + n <= String.length text && (String.sub text i n = part || from (i + 1))
  in
  from 0
;;

let split_row row =
  let rec cells cell ~quoted ~depth = function
    | [] -> [ List.rev cell ]
    | '\\' :: c :: rest when quoted -> cells (c :: '\\' :: cell) ~quoted ~depth rest
    | '"' :: rest -> cells ('"' :: cell) ~quoted:(not quoted) ~depth rest
    | (('[' | '{') as c) :: rest when not quoted ->
      cells (c :: cell) ~quoted ~depth:(depth + 1) rest
    | ((']' | '}') as c) :: rest when not quoted ->
      cells (c :: cell) ~quoted ~depth:(depth - 1) rest
    | ',' :: rest when (not quoted) && depth = 0 ->
      List.rev cell :: cells [] ~quoted ~depth rest
    | c :: rest -> cells (c :: cell) ~quoted ~depth rest
  in
  List.map
    (fun cs -> String.of_seq (List.to_seq cs))
    (cells [] ~quoted:false ~depth:0 (List.of_seq (String.to_seq row)))
;;

let tie_blocks sorted text =
  match String.split_on_char '\n' text with
  | [] -> []
  | header :: rows ->
    let names = split_row header in
    let key row =
      List.filter_map
        (fun (name, cell) -> if List.mem name sorted then Some cell else None)
        (List.combine names (split_row row))
    in
    let blocks =
      List.fold_left
        (fun blocks row ->
           match blocks with
           | (k, rows) :: rest when k = key row -> (k, row :: rows) :: rest
           | _ -> (key row, [ row ]) :: blocks)
        []
        rows
    in
    [ header ] :: List.rev_map (fun (_, rows) -> List.sort compare rows) blocks
;;

let same ordering expected actual =
  match ordering with
  | Total -> expected = actual
  | Sorted_by sorted -> tie_blocks sorted expected = tie_blocks sorted actual
;;

let rec from_json (typ : Ground.t) (json : Yojson.Safe.t) : Arrow_result.value =
  match json, typ.base with
  | `Null, _ -> Missing
  | `Bool b, _ -> Bool b
  | `Int i, Float -> Float (float_of_int i)
  | `Int i, _ -> Int (Int64.of_int i)
  | `Float f, _ -> Float f
  | `String s, Date ->
    Option.fold (Date_format.of_iso s) ~none:Arrow_result.Unsupported ~some:(fun d ->
      Arrow_result.Date d)
  | `String s, Time ->
    Option.fold (Time_of_day.of_iso s) ~none:Arrow_result.Unsupported ~some:(fun t ->
      Arrow_result.Time t)
  | `String s, _ -> Text s
  | `List items, Nested vector ->
    List (Array.of_list (List.map (from_json (Ground.position vector)) items))
  | `Assoc parts, Record { fields; _ } ->
    let part (name, value) =
      match List.assoc_opt name fields with
      | Some typ -> name, from_json (Ground.cell typ) value
      | None -> name, Unsupported
    in
    Record (Array.of_list (List.map part parts))
  | _ -> Unsupported
;;

let parquet_cell (typ : Ground.t) = function
  | None -> "None"
  | Some json when Page.nested typ ->
    Page.literal typ (from_json typ (Yojson.Safe.from_string json))
  | Some text when Ground.levels typ <> None -> text
  | Some text ->
    (match Ground.scalar typ with
     | Bool -> Display.bool (text = "true")
     | Float -> Display.float (float_of_string text)
     | String | Path | Variant _ -> Display.quote text
     | Date -> Display.date_literal text
     | Time -> Display.time_literal text
     | Regex -> Display.regex_literal text
     | Int
     | Duration
     | Period
     | Tuple _
     | Record _
     | Table _
     | Enum _
     | Newtype _
     | Arrow _
     | Nested _
     | Parameter _ -> text)
;;

let script_rows schema path =
  let json (name, typ) =
    if Page.nested typ
    then (
      let column = "\"" ^ name ^ "\"" in
      Some (Printf.sprintf "to_json(%s) AS %s" column column))
    else None
  in
  let columns =
    match List.filter_map json schema with
    | [] -> "*"
    | nested -> "* REPLACE (" ^ String.concat ", " nested ^ ")"
  in
  let names, rows =
    Data_file.query
      ("SELECT " ^ columns ^ " FROM read_parquet(" ^ Data_file.literal path ^ ")")
  in
  let names = Array.to_list names in
  let types = List.map (fun n -> List.assoc n schema) names in
  csv
    ( names
    , Array.to_list
        (Array.map (fun row -> List.map2 parquet_cell types (Array.to_list row)) rows) )
;;

let on_script ?(root = Sys.getcwd ()) (target : Target.t) source =
  match
    let env, items =
      Elaborate.program
        (Elaborate.environment ~inputs ~directory:root ~strict:true ())
        (Frontend.read source)
    in
    let module B = (val Backend.of_target target) in
    let run program =
      Runtime.output
        (Runtime.resolve Project.standalone target.language)
        target.language
        (fst
           (B.script
              ~printing:(Rupam { digits = Display.default_digits })
              (Resolved root)
              program))
    in
    let printed program typ =
      let lines = String.split_on_char '\n' (run program) in
      typ, List.find_opt (fun line -> line <> "") (List.rev_map String.trim lines)
    in
    match List.rev items with
    | Program.Define (id, e) :: _ ->
      let span = e.span in
      let subject : Syntax.expr = { form = Name (Bare, id.name); span } in
      let _, show = Elaborate.item env { declaration = Evaluate subject; span } in
      let typ = Some (Ground.display e.typ) in
      (match show with
       | [ Show ({ node = Embedded (Transform (Table t)); _ } as visible) ] ->
         let path = Filename.temp_file "rupam-script-result-" ".parquet" in
         Fun.protect
           ~finally:(fun () -> Sys.remove path)
           (fun () ->
              ignore (run (items @ [ Write (visible, Location.from_cwd path) ]));
              typ, Some (script_rows t.schema path))
       | _ -> printed (items @ show) typ)
    | (Show e | Write (e, _)) :: _ -> printed items (Some (Ground.display e.typ))
    | Variant _ :: _ | [] -> printed items None
  with
  | typ, value ->
    { typ
    ; value
    ; diagnostic = None
    ; message = None
    ; refinements = None
    ; validations = None
    }
  | exception exn ->
    let d = Diagnostic.of_exn exn in
    { typ = None
    ; value = None
    ; diagnostic = Some (Diagnostic.name d.code)
    ; message = Some d.message
    ; refinements = None
    ; validations = None
    }
;;

let rec check ?session fixture =
  judge ?session ~run:(fun source -> evaluate source) fixture

and judge ?session ~run fixture =
  match fixture.source, fixture.expect with
  | None, _
  | Some _, { typ = None; value = None; diagnostic = None; refinements = None; _ } ->
    Unspecified
  | Some source, expect ->
    let outcome =
      match session with
      | None -> run source
      | Some session -> on_session session source
    in
    let ordering = if expect.value = None then Total else ordering source in
    let compare ?(equal = String.equal) what expected actual =
      match expected with
      | Some e when not (Option.fold ~none:false ~some:(equal e) actual) ->
        Some
          (Printf.sprintf
             "%s: expected %s, got %s"
             what
             e
             (match actual, outcome.diagnostic with
              | Some a, _ -> a
              | None, Some code ->
                "diagnostic "
                ^ code
                ^ Option.fold ~none:"" ~some:(( ^ ) ": ") outcome.message
              | None, None -> "nothing"))
      | _ -> None
    in
    (match
       List.filter_map
         Fun.id
         [ compare "type" expect.typ outcome.typ
         ; compare ~equal:(same ordering) "value" expect.value outcome.value
         ; compare "validations" expect.validations outcome.validations
         ; compare "diagnostic" expect.diagnostic outcome.diagnostic
         ; (match expect.message, outcome.message with
            | Some part, Some actual when contains actual part -> None
            | Some part, actual ->
              Some
                (Printf.sprintf
                   "message: expected one containing %s, got %s"
                   part
                   (Option.value actual ~default:"nothing"))
            | None, _ -> None)
         ; (match expect.refinements with
            | Some facts when session = None ->
              compare "refinements" (Some facts) (refinements source)
            | _ -> None)
         ; (match session, outcome.value with
            | Some session, Some _ ->
              (match List.rev (Frontend.read source) with
               | { declaration = Let (name, _, _); _ } :: _ ->
                 (match misfit session name with
                  | misfit -> misfit
                  | exception Diagnostic.Error _ -> None)
               | _ -> None)
            | _ -> None)
         ]
     with
     | [] -> Passed
     | problems -> Failed problems)
;;

let concurrently limit f xs =
  let items = Array.of_list xs in
  let results = Array.make (Array.length items) None in
  let next = Atomic.make 0 in
  let rec work () =
    let i = Atomic.fetch_and_add next 1 in
    if i < Array.length items
    then (
      results.(i)
      <- Some
           (Result.map_error
              (fun e -> e, Printexc.get_raw_backtrace ())
              (try Ok (f items.(i)) with
               | e -> Error e));
      work ())
  in
  List.iter Thread.join (List.init limit (fun _ -> Thread.create work ()));
  Array.to_list results
  |> List.map (function
    | Some (Ok r) -> r
    | Some (Error (e, trace)) -> Printexc.raise_with_backtrace e trace
    | None -> invalid_arg "concurrently: an item was not run")
;;

let on_compiled target fixture =
  match fixture.expect with
  | { value = Some _; diagnostic = None; _ } ->
    judge
      ~run:(on_script target)
      { fixture with
        expect = { fixture.expect with refinements = None; validations = None }
      }
  | _ -> Unspecified
;;

let load_library () =
  ignore (Elaborate.environment ~directory:"." ~strict:true () : Scope.env)
;;

let on_targets target fixtures =
  if Target.runs_sessions target
  then (
    let session = Session.create ~project:Project.standalone ~directory:"." in
    Session.set_target session target ~origin:"fixture";
    Fun.protect
      ~finally:(fun () -> Session.close session)
      (fun () ->
         List.map
           (fun fixture ->
              Session.Dev.reset session;
              fixture, check ~session fixture)
           fixtures))
  else (
    load_library ();
    concurrently 4 (fun fixture -> fixture, on_compiled target fixture) fixtures)
;;

let on_target target fixture = snd (List.hd (on_targets target [ fixture ]))

let quote text =
  let escape = function
    | '"' -> "\\\""
    | '\\' -> "\\\\"
    | '\n' -> "\\n"
    | c -> String.make 1 c
  in
  "\"" ^ String.concat "" (List.map escape (List.of_seq (String.to_seq text))) ^ "\""
;;

let observed outcome =
  let field name = Option.map (fun v -> name ^ " = " ^ quote v ^ "\n") in
  "[observed]\n"
  ^ String.concat
      ""
      (List.filter_map
         Fun.id
         [ field "type" outcome.typ
         ; field "value" outcome.value
         ; field "diagnostic" outcome.diagnostic
         ])
;;

let delimiter = String.make 3 '\''

let capture ~directory ~id source =
  let path = Filename.concat directory (id ^ ".toml") in
  let header =
    if Sys.file_exists path
    then (
      if (load path).source <> None then failwith (path ^ " already has a program");
      String.trim (In_channel.with_open_text path In_channel.input_all) ^ "\n")
    else "status = \"pending\"\n"
  in
  if Astring.String.is_infix ~affix:delimiter source
  then failwith ("a fixture program cannot contain " ^ delimiter);
  let source = if String.ends_with ~suffix:"\n" source then source else source ^ "\n" in
  let outcome = evaluate source in
  Out_channel.with_open_text path (fun channel ->
    output_string
      channel
      (String.concat
         ""
         [ header
         ; "\n[run]\nsource = "
         ; delimiter
         ; "\n"
         ; source
         ; delimiter
         ; "\n\n"
         ; observed outcome
         ]));
  outcome
;;
