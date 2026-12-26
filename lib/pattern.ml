open Syntax
module T = Types
module C = Draft
open Scope
open Terms

let check env level span view pattern =
  let presence_test t =
    expect span { (T.fresh_element level) with presence = T.known_presence true } t
  in
  let number value = expect_base span (T.fresh_base ~kind:Number level) value in
  let undeclared t =
    match T.repr (T.parts t).base with
    | Enum ({ name = None; _ } as enumeration) -> Some enumeration
    | _ -> None
  in
  let rec go t = function
    | Syntax.Wildcard -> C.Wildcard, []
    | Bind n ->
      let id = fresh_id env n in
      C.Bind id, [ n, id, t ]
    | Pas (n, p) ->
      let id = fresh_id env n in
      let p, vars = go t p in
      C.Named (id, p), (n, id, t) :: vars
    | Pliteral Absent | Tag ({ owner = None; tag = "None" }, []) ->
      presence_test t;
      C.Missing, []
    | Pliteral (Text text) when undeclared t <> None ->
      C.Level (level_of_text span (Option.get (undeclared t)) text), []
    | Pliteral l ->
      let c = constant span l in
      expect_base span (constant_base level c) (T.parts t).base;
      C.Equals c, []
    | Prange { low; high } ->
      let value = (T.parts t).base in
      number value;
      let bounds = Option.to_list low @ Option.to_list high in
      List.iter
        (fun (b : Syntax.bound) ->
           match b.value with
           | Syntax.Float _ -> expect_base span T.Float value
           | _ -> ())
        bounds;
      let bound =
        Option.map (fun (b : Syntax.bound) -> constant span b.value, b.edge.closed)
      in
      C.Between (bound low, bound high), []
    | Precord names ->
      let fields = List.map (fun n -> n, T.fresh level) names in
      expect span (T.single (Record { fields; rest = Some (T.fresh_base level) })) t;
      let ids = List.map (fun (n, ft) -> n, fresh_id env n, ft) fields in
      C.Fields (List.map (fun (n, id, _) -> n, id) ids), ids
    | Ptuple ps ->
      let ts = List.map (fun _ -> T.fresh level) ps in
      expect span (T.single (Tuple ts)) t;
      let ps, vars = List.split (List.map2 go ts ps) in
      C.Elements ps, List.concat vars
    | Palt [] -> C.Either [], []
    | Palt (first :: rest) ->
      let p, vars = go t first in
      let names vars = List.sort compare (List.map (fun (n, _, _) -> n) vars) in
      let others =
        List.map
          (fun alt ->
             let q, more = go t alt in
             if names more <> names vars
             then fail span Pattern_bindings "Every alternative must bind the same names";
             q)
          rest
      in
      C.Either (p :: others), vars
    | Tag ({ owner = None; tag = "Some" }, [ p ]) ->
      presence_test t;
      let p, vars = go (T.present t) p in
      C.Present p, vars
    | Tag (({ tag; _ } as named), ps) ->
      let inside fields typ =
        if List.length fields <> List.length ps
        then fail span Wrong_arguments (tag ^ " has a different number of fields");
        expect span typ t;
        let ps, vars = List.split (List.map2 go fields ps) in
        ps, List.concat vars
      in
      (match constructor env span named with
       | Some (Constructor { scheme; _ }) ->
         let fields, variant =
           match T.instantiate level scheme with
           | { base = Arrow (fields, variant); _ } -> fields, variant
           | variant -> [], variant
         in
         let ps, vars = inside fields variant in
         (match variant.base with
          | Enum _ -> C.Level tag, vars
          | _ -> C.Tag (tag, ps), vars)
       | Some (Wrapper wrapped) ->
         let ps, vars = inside [ T.single wrapped.holds ] (T.single (Newtype wrapped)) in
         C.Unwrapped (List.hd ps), vars
       | _ -> fail span Unknown_constructor ("Unknown constructor " ^ tag))
  in
  let p, vars = go view pattern in
  let names = List.map (fun (n, _, _) -> n) vars in
  if List.length names <> List.length (List.sort_uniq compare names)
  then fail span Pattern_bindings "A pattern binds a name twice";
  p, vars
;;
