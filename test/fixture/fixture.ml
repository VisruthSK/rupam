open Rupam
open Rupam_native

type status =
  | Active
  | Pending
  | Dialect of Target.t list

type outcome =
  { typ : string option
  ; value : string option
  ; diagnostic : string option
  ; message : string option
  ; refinements : string option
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
  { id = Option.get (get Toml.Lenses.(key "id" |-- string))
  ; status =
      (match get Toml.Lenses.(key "status" |-- string) with
       | Some "active" -> Active
       | Some "pending" -> Pending
       | Some "dialect" ->
         (match
            ( get Toml.Lenses.(key "dialects" |-- array |-- strings)
            , get Toml.Lenses.(key "reason" |-- string) )
          with
          | Some names, Some _ ->
            Dialect
              (List.map
                 (fun name ->
                    match List.assoc_opt name Target.targets with
                    | Some target -> target
                    | None -> failwith (file ^ ": unknown dialect " ^ name))
                 names)
          | _ -> failwith (file ^ ": a dialect fixture lists dialects and a reason"))
       | _ -> failwith (file ^ ": status must be active, pending or dialect"))
  ; source = get Toml.Lenses.(key "run" |-- table |-- key "source" |-- string)
  ; expect =
      { typ = expected "type"
      ; value = expected "value"
      ; diagnostic = expected "diagnostic"
      ; message = expected "message"
      ; refinements = expected "refinements"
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

let evaluate source =
  match
    let declarations = Frontend.parse (Lexing.from_string source) in
    let scope, items =
      Elaborate.program
        (Scope.empty ~inputs:Native.inputs ~directory:"." ~strict:true ())
        declarations
    in
    let env, shown = Reference.run [] items in
    match List.rev declarations, List.rev items with
    | { declaration = Let (name, Some _, _); _ } :: _, _ ->
      ( (match Scope.lookup scope name with
         | Some (Helper h) -> Some (Scope.signature h)
         | binding -> Option.bind binding Scope.describe)
      , None )
    | _, items ->
      (match items with
       | TransformIR.Define (id, e) :: _ ->
         let render v =
           match Reference.rows v with
           | Some (names, rows) ->
             String.concat "\n" (List.map (String.concat ",") (names :: rows))
           | None -> Reference.display v
         in
         Some (Types.display e.typ), Option.map render (List.assoc_opt id.stamp env)
       | (Show e | Write (e, _)) :: _ ->
         ( Some (Types.display e.typ)
         , Option.map
             (fun (_, v) -> Reference.display v)
             (List.nth_opt (List.rev shown) 0) )
       | Variant _ :: _ | [] -> None, None)
  with
  | typ, value -> { typ; value; diagnostic = None; message = None; refinements = None }
  | exception exn ->
    let d = Diagnostic.of_exn exn in
    { typ = None
    ; value = None
    ; diagnostic = Some (Diagnostic.name d.code)
    ; message = Some d.message
    ; refinements = None
    }
;;

let cell = function
  | Arrow_result.Missing -> "None"
  | Unsupported -> "?"
  | Bool b -> Display.bool b
  | Int i -> Int64.to_string i
  | Float f -> Display.float f
  | Text s -> Display.quote s
  | Date d -> Printf.sprintf {|d"%s"|} (Calendar.to_iso d)
;;

let rows session name =
  let result = Session.result session (Session.table session name) in
  let names = List.map fst (Session.table session name).schema in
  ( names
  , List.init (Session.total result) (fun row ->
      List.map (fun n -> cell (snd (Session.cell result ~row n))) names) )
;;

let fits typ (value : Arrow_result.value) =
  match value, Types.repr (Types.scalar typ) with
  | Missing, _ -> Types.is_optional typ
  | Bool _, Bool
  | Int _, Int
  | Float _, Float
  | Text _, (String | Variant _)
  | Date _, Date -> true
  | (Unsupported | Bool _ | Int _ | Float _ | Text _ | Date _), _ -> false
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
                   (cell value)
                   (Types.display typ)))
         (Seq.init (Session.total result) Fun.id))
    table.schema
;;

let advertised session name =
  List.find_map
    (function
      | TransformIR.Define (id, e) when id.name = name -> Some (Types.display e.typ)
      | Define _ | Variant _ | Show _ | Write _ -> None)
    (List.rev (Session.items session))
;;

let on_session session source =
  let last_value events =
    List.fold_left
      (fun last -> function
         | Session.Value (text, typ) -> Some (Types.display typ), Some text
         | _ -> last)
      (None, None)
      events
  in
  match
    let items = Frontend.read source in
    let events = Session.submit session items in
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
  | typ, value -> { typ; value; diagnostic = None; message = None; refinements = None }
  | exception exn ->
    let d = Diagnostic.of_exn exn in
    { typ = None
    ; value = None
    ; diagnostic = Some (Diagnostic.name d.code)
    ; message = Some d.message
    ; refinements = None
    }
;;

let unordered source =
  match
    Elaborate.program
      (Scope.empty ~inputs:Native.inputs ~directory:"." ~strict:true ())
      (Frontend.parse (Lexing.from_string source))
  with
  | _, items ->
    (match List.rev items with
     | ( Define (_, { node = Table t; _ })
       | Show { node = Table t; _ }
       | Write ({ node = Table t; _ }, _) )
       :: _ -> t.order = None
     | _ -> false)
  | exception _ -> false
;;

let refinements source =
  match
    Elaborate.program
      (Scope.empty ~inputs:Native.inputs ~directory:"." ~strict:true ())
      (Frontend.parse (Lexing.from_string source))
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

let rows_as_bag text =
  match String.split_on_char '\n' text with
  | header :: rows -> header :: List.sort compare rows
  | [] -> []
;;

let same ~unordered expected actual =
  if unordered then rows_as_bag expected = rows_as_bag actual else expected = actual
;;

let script_results = Atomic.make 0

let script_result () =
  Printf.sprintf "rupam-script-result-%d.parquet" (Atomic.fetch_and_add script_results 1)
;;

let parquet_cell typ = function
  | None -> "None"
  | Some text ->
    (match Types.repr (Types.scalar typ) with
     | Bool -> Display.bool (text = "true")
     | Float -> Display.float (float_of_string text)
     | String | Variant _ -> Display.quote text
     | Date -> Printf.sprintf {|d"%s"|} text
     | Int | Duration | Period | Tuple _ | Record _ | Table _ | Arrow _ | Nested _ | Var _
       -> text)
;;

let elaborated source =
  snd
    (Elaborate.program
       (Scope.empty ~inputs:Native.inputs ~directory:"." ~strict:true ())
       (Frontend.parse (Lexing.from_string source)))
;;

let on_script (target : Target.t) source =
  let script_result = script_result () in
  match
    let completed, schema, typ =
      match List.rev (elaborated source) with
      | TransformIR.Define (id, ({ node = Table t; _ } as e)) :: _ ->
        ( Printf.sprintf "%s\nwrite_parquet(%s, %S)\n" source id.name script_result
        , Some t.schema
        , Some (Types.display e.typ) )
      | Define (id, e) :: _ ->
        source ^ "\n" ^ id.name ^ "\n", None, Some (Types.display e.typ)
      | (Show e | Write (e, _)) :: _ -> source, None, Some (Types.display e.typ)
      | Variant _ :: _ | [] -> source, None, None
    in
    let module B = (val Backend.of_target target) in
    let printed =
      Runtime.output
        (Runtime.resolve Project.standalone target.language)
        target.language
        (fst (B.script (elaborated completed)))
    in
    match schema with
    | Some schema ->
      let names, rows =
        Data_file.query
          ("SELECT * FROM read_parquet(" ^ Data_file.literal script_result ^ ")")
      in
      Sys.remove script_result;
      let names = Array.to_list names in
      let types = List.map (fun n -> List.assoc n schema) names in
      ( typ
      , Some
          (csv
             ( names
             , Array.to_list
                 (Array.map
                    (fun row -> List.map2 parquet_cell types (Array.to_list row))
                    rows) )) )
    | None ->
      ( typ
      , List.find_opt
          (fun line -> line <> "")
          (List.rev_map String.trim (String.split_on_char '\n' printed)) )
  with
  | typ, value -> { typ; value; diagnostic = None; message = None; refinements = None }
  | exception exn ->
    let d = Diagnostic.of_exn exn in
    { typ = None
    ; value = None
    ; diagnostic = Some (Diagnostic.name d.code)
    ; message = Some d.message
    ; refinements = None
    }
;;

let rec check ?session fixture = judge ?session ~run:evaluate fixture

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
    let unordered = expect.value <> None && unordered source in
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
         ; compare ~equal:(same ~unordered) "value" expect.value outcome.value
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
      { fixture with expect = { fixture.expect with refinements = None } }
  | _ -> Unspecified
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
  else concurrently 4 (fun fixture -> fixture, on_compiled target fixture) fixtures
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
    else "id = " ^ quote id ^ "\nstatus = \"pending\"\n"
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
