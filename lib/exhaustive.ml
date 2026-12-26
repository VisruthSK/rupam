open Syntax
module T = Types
module C = Program
open Scope

let uncovered ?within env level subject (arms : Syntax.arm list) =
  let anywhere fields = List.map (fun t -> t, None) fields in
  let some = `Constructor { owner = None; tag = "Some" } in
  let declared owner tag =
    match lookup env tag with
    | Some (Shared_constructor _) -> `Constructor { owner = Some owner; tag }
    | _ -> `Constructor { owner = None; tag }
  in
  let heads (t, within) =
    match T.option_value t, T.repr t.T.base with
    | Some inner, _ -> [ `Constant Syntax.Absent, []; some, anywhere [ inner ] ]
    | None, Bool ->
      [ `Constant (Syntax.Bool true), []; `Constant (Syntax.Bool false), [] ]
    | None, Tuple fields -> [ `Product, anywhere fields ]
    | None, Newtype wrapped ->
      let within = if Option.is_some within then within else wrapped.within in
      [ ( `Constructor { owner = None; tag = wrapped.name }
        , [ T.single wrapped.holds, within ] )
      ]
    | None, Enum { name = Some name; levels; _ } ->
      List.map (fun (tag, _) -> declared name tag, []) levels
    | None, Enum { name = None; levels; _ } ->
      List.map (fun (tag, _) -> `Constant (Syntax.Text tag), []) levels
    | None, Variant (name, _) ->
      List.assoc name env.variants
      |> List.map (fun (tag, scheme) ->
        let fields, result =
          match T.instantiate level scheme with
          | { base = Arrow (fields, result); _ } -> fields, result
          | result -> [], result
        in
        T.unify t result;
        declared name tag, anywhere fields)
    | _ -> []
  in
  let rec catchall = function
    | Wildcard | Bind _ | Precord _ -> true
    | Pas (_, p) -> catchall p
    | Palt ps -> List.exists catchall ps
    | Tag _ | Ptuple _ | Pliteral _ | Prange _ -> false
  in
  let rec expand rows =
    List.concat_map
      (function
        | Pas (_, p) :: ps -> expand [ p :: ps ]
        | Palt alts :: ps -> expand (List.map (fun p -> p :: ps) alts)
        | row -> [ row ])
      rows
  in
  let covers (t, known) rows =
    let integral = T.scalar t = Int in
    let limit = Integer.to_float Integer.max in
    let bound side value =
      match Option.bind known side with
      | Some b -> Some b
      | None when integral -> Some { Interval.value; closed = true }
      | None -> None
    in
    let start =
      match bound Interval.low (-.limit) with
      | Some { value; closed } -> value, not closed
      | None -> neg_infinity, false
    in
    let finished reach closed =
      match bound Interval.high limit with
      | Some { value; closed = high_closed } ->
        let value, high_closed =
          if integral && high_closed then value +. 1., false else value, high_closed
        in
        reach > value || (reach = value && (closed || not high_closed))
      | None -> reach = infinity
    in
    let number = function
      | Syntax.Int s | Float s -> float_of_string s
      | _ -> nan
    in
    let interval = function
      | Prange { low; high } ->
        let low, low_closed =
          match low with
          | None -> neg_infinity, true
          | Some b when integral && not b.edge.closed -> number b.value +. 1., true
          | Some b -> number b.value, b.edge.closed
        in
        let high, closed =
          match high with
          | None -> infinity, false
          | Some b when integral && b.edge.closed -> number b.value +. 1., false
          | Some b -> number b.value, b.edge.closed
        in
        Some (low, low_closed, high, closed)
      | Pliteral ((Syntax.Int _ | Float _) as l) ->
        let x = number l in
        Some (if integral then x, true, x +. 1., false else x, true, x, true)
      | _ -> None
    in
    let reach, closed =
      List.filter_map
        (function
          | p :: rest when List.for_all catchall rest -> interval p
          | _ -> None)
        rows
      |> List.sort compare
      |> List.fold_left
           (fun (reach, closed) (low, low_closed, high, high_closed) ->
              if low < reach || (low = reach && (closed || low_closed))
              then
                if high > reach
                then high, high_closed
                else reach, closed || (high = reach && high_closed)
              else reach, closed)
           start
    in
    finished reach closed
  in
  let specialize head arity = function
    | p :: ps when catchall p -> Some (List.init arity (fun _ -> Wildcard) @ ps)
    | p :: ps ->
      (match head, p with
       | `Constructor n, Tag (m, vs) when n.tag = m.tag -> Some (vs @ ps)
       | `Constructor { tag = "Some"; _ }, Pliteral l when l <> Syntax.Absent ->
         Some (p :: ps)
       | `Constructor { tag = "Some"; _ }, (Prange _ | Ptuple _) -> Some (p :: ps)
       | `Constant l, Pliteral m when l = m -> Some ps
       | `Product, Ptuple vs -> Some (vs @ ps)
       | _ -> None)
    | [] -> None
  in
  let rebuild head arity witness =
    let args = List.filteri (fun i _ -> i < arity) witness
    and rest = List.filteri (fun i _ -> i >= arity) witness in
    (match head with
     | `Constructor n -> Tag (n, args)
     | `Constant l -> Pliteral l
     | `Product -> Ptuple args)
    :: rest
  in
  let rec missing types rows =
    let rows = expand rows in
    match types with
    | [] -> if rows = [] then Some [] else None
    | t :: rest ->
      let wildcard () =
        List.filter_map
          (function
            | p :: ps when catchall p -> Some ps
            | _ -> None)
          rows
        |> missing rest
        |> Option.map (List.cons Wildcard)
      in
      let all_catchall =
        List.for_all
          (function
            | p :: _ -> catchall p
            | [] -> false)
          rows
      in
      (match heads t with
       | [] when (not all_catchall) && covers t rows ->
         missing rest [ List.map (fun _ -> Wildcard) rest ]
       | [] -> wildcard ()
       | _ when all_catchall -> wildcard ()
       | cases ->
         List.find_map
           (fun (head, fields) ->
              let arity = List.length fields in
              missing (fields @ rest) (List.filter_map (specialize head arity) rows)
              |> Option.map (rebuild head arity))
           cases)
  in
  let unguarded = List.filter (fun (arm : Syntax.arm) -> arm.guard = None) arms in
  match
    missing
      [ subject, within ]
      (List.map (fun (arm : Syntax.arm) -> [ arm.pattern ]) unguarded)
  with
  | Some [ p ] -> Some p
  | _ -> None
;;
