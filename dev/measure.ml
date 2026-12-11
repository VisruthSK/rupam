open Rupam
open Rupam_native
open Bechamel

let parse source = Frontend.read source
let csv = "scaled.csv"

let elaborate ?(inputs = Scaled.inputs Scaled.base) items =
  snd (Elaborate.program (Scope.empty ~inputs ~directory:"." ~strict:true ()) items)
;;

let axis name sizes shape stage =
  Test.make_indexed ~name ~fmt:"%s %d" ~args:sizes (fun size -> stage (shape size))
;;

let checking name sizes shape =
  axis name sizes shape (fun s ->
    let items = parse (Scaled.source ~file:csv s) in
    let inputs = Scaled.inputs s in
    Staged.stage (fun () -> elaborate ~inputs items))
;;

let compiler () =
  let bindings n = { Scaled.base with bindings = n } in
  let lowered = { Scaled.base with bindings = 64 } in
  let items =
    elaborate ~inputs:(Scaled.inputs lowered) (parse (Scaled.source ~file:csv lowered))
  in
  let syntax = parse (Scaled.source ~file:csv lowered) in
  [ axis "parse bindings" [ 16; 64; 256 ] bindings (fun s ->
      let source = Scaled.source ~file:csv s in
      Staged.stage (fun () -> parse source))
  ; checking "check width" [ 16; 64; 256; 1024 ] (fun n -> { Scaled.base with width = n })
  ; checking "check bindings" [ 16; 64; 256 ] bindings
  ; checking "check depth" [ 16; 64; 256 ] (fun n -> { Scaled.base with depth = n })
  ; Test.make ~name:"format bindings 64" (Staged.stage (fun () -> Format.program syntax))
  ]
  @ List.map
      (fun target ->
         let module B = (val Backend.of_target target) in
         Test.make
           ~name:("lower " ^ Target.name target ^ " bindings 64")
           (Staged.stage (fun () -> B.script items)))
      Target.all
;;

let schema path =
  let items =
    elaborate
      ~inputs:Native.inputs
      (parse
         (Printf.sprintf
            "let data = read_parquet(%S)"
            (Filename.remove_extension path ^ ".parquet")))
  in
  List.find_map
    (function
      | TransformIR.Define (_, { node = Table table; _ }) -> Some table.schema
      | _ -> None)
    items
  |> Option.get
;;

let results path =
  let arrow = Arrow_result.open_ipc path in
  let fields = schema path in
  let names = Arrow_result.names arrow in
  let column name = Option.get (Array.find_index (String.equal name) names) in
  let total = Arrow_result.rows arrow in
  let page offset () =
    Page.plain ~digits:4 (Page.of_arrow arrow ~ordering:"" ~offset ~limit:40 fields)
  in
  [ Test.make ~name:"page first" (Staged.stage (page 0))
  ; Test.make ~name:"page last" (Staged.stage (page (max 0 (total - 40))))
  ; Test.make
      ~name:"summary total_amount"
      (Staged.stage (fun () -> Arrow_result.summary arrow ~column:(column "total_amount")))
  ; Test.make
      ~name:"frequencies pickup_location"
      (Staged.stage (fun () ->
         Arrow_result.frequencies arrow ~column:(column "pickup_location")))
  ]
;;

let estimate analysis instance raw =
  match Analyze.OLS.estimates (Analyze.one analysis instance raw) with
  | Some (value :: _) -> `Float value
  | _ -> `Null
;;

let run ~quota ~arrow =
  let tests = compiler () @ Option.fold ~none:[] ~some:results arrow in
  let instances = Toolkit.Instance.[ monotonic_clock; minor_allocated ] in
  let cfg = Benchmark.cfg ~limit:500 ~quota:(Time.second quota) () in
  let analysis = Analyze.ols ~r_square:true ~bootstrap:0 ~predictors:[| Measure.run |] in
  let measured =
    List.concat_map
      (fun test ->
         List.map
           (fun elt ->
              let raw = Benchmark.run cfg instances elt in
              let timing = Analyze.one analysis Toolkit.Instance.monotonic_clock raw in
              `Assoc
                [ "name", `String (Test.Elt.name elt)
                ; "nanoseconds", estimate analysis Toolkit.Instance.monotonic_clock raw
                ; "minor_words", estimate analysis Toolkit.Instance.minor_allocated raw
                ; ( "r_square"
                  , Option.fold
                      ~none:`Null
                      ~some:(fun r -> `Float r)
                      (Analyze.OLS.r_square timing) )
                ; "samples", `Int raw.stats.samples
                ])
           (Test.elements test))
      tests
  in
  `Assoc [ "stages", `List measured ]
;;
