module C = Draft
module T = Types
module Stamps = Map.Make (Int)

type nothing = |
type value = nothing Value.t
type known = value Stamps.t

type outcome =
  | Value of value
  | Fails of Diagnostic.t
  | Unknown

type parameter =
  { id : C.id
  ; by_item : bool
  }

type callee =
  { parameters : parameter list
  ; body : C.expr
  }

exception Not_constant
exception Exhausted

let step_limit = 100_000

let literal (typ : T.t) (value : value) : C.constant option =
  match value, T.repr (T.scalar typ) with
  | Int i, Int -> Some (Int i)
  | Int i, Var _ -> Some (Number i)
  | Float f, Float -> Some (Float f)
  | Text s, Path -> Some (Path s)
  | Text s, _ -> Some (Text s)
  | Bool b, _ -> Some (Bool b)
  | Date d, _ -> Some (Date d)
  | Time t, _ -> Some (Time t)
  | Regex r, _ -> Some (Regex r)
  | Picture p, _ -> Some (Picture p)
  | _ -> None
;;

let exact (row : Prelude.row) =
  match row with
  | Round_digits | Map_each | Retain | Accumulate -> false
  | Parse (Stored_value _, _) -> false
  | _ -> true
;;

let is_list : value -> bool = function
  | List _ -> true
  | _ -> false
;;

let level (typ : T.t) name : value option =
  Option.bind (T.enum_order typ) (fun (order : T.order) ->
    Option.map
      (fun position : value -> Level (position, name))
      (List.find_index (String.equal name) order.listing))
;;

let visited (e : C.expr) =
  match e.node with
  | Lambda _ | Embedded _ -> []
  | Let (_, value, _) -> [ value ]
  | Foreign (_, _, xs) -> xs
  | _ ->
    List.filter_map
      (fun (demand, x) ->
         match demand with
         | Core.Same_rows | Whole_group -> Some x
         | Selected _ | Matched _ -> None)
      (C.operands e)
;;

let within (outer : Syntax.span) (inner : Syntax.span) =
  let start, finish = outer
  and first, last = inner in
  String.equal start.pos_fname first.pos_fname
  && start.pos_cnum <= first.pos_cnum
  && last.pos_cnum <= finish.pos_cnum
;;

let is_vector (typ : T.t) = T.shape_now typ.shape = Some Vector

let doing (e : C.expr) =
  match e.node with
  | Binary (op, _, _) -> Syntax.binary_verb op
  | _ -> "combine"
;;

let evaluate ~callee named e =
  let steps = ref 0 in
  let spend n =
    if n > step_limit - !steps then raise Exhausted;
    steps := !steps + n
  in
  let failing (e : C.expr) (f : unit -> value) : value =
    try f () with
    | Value.Failed failure ->
      let code, message =
        Value.explain ~integral:(T.repr (T.scalar e.typ) = Int) failure
      in
      Diagnostic.fail ~span:e.span code message
    | Diagnostic.Error ({ span = None; _ } as d) ->
      raise (Diagnostic.Error { d with span = Some e.span })
  in
  let at_call ?(outside = fun _ -> true) (e : C.expr) (f : unit -> value) : value =
    try f () with
    | Diagnostic.Error ({ span = Some span; _ } as d) when outside span ->
      raise (Diagnostic.Error { d with span = Some e.span })
  in
  let bind known ids values =
    List.fold_left2
      (fun known (id : C.id) v -> Stamps.add id.stamp v known)
      known
      ids
      values
  in
  let promoted typ (v : value) : value =
    match v, T.repr (T.scalar typ) with
    | Int i, Float -> Float (Integer.to_float i)
    | v, _ -> v
  in
  let native = ref false in
  let within_native f =
    let outer = !native in
    native := true;
    Fun.protect ~finally:(fun () -> native := outer) f
  in
  let rec eval known (e : C.expr) : value =
    let here = eval known in
    let every (xs : C.expr list) : value list =
      let values =
        List.map
          (fun x ->
             match here x with
             | v -> Some v
             | exception Not_constant -> None)
          xs
      in
      if List.mem None values then raise Not_constant;
      List.map Option.get values
    in
    let unknown () =
      ignore (every (visited e));
      raise Not_constant
    in
    let operand (x : C.expr) items : Diagnostic.operand =
      let name =
        match x.node with
        | Variable id when Stamps.mem id.stamp named -> Some id.name
        | _ -> None
      in
      { name; length = List.length items; at = x.span }
    in
    let side_by_side xs =
      let vector (x : C.expr) =
        if not (is_vector x.typ)
        then None
        else (
          match here x with
          | List items -> Some (operand x items)
          | _ -> None
          | exception (Not_constant | Diagnostic.Error _) -> None)
      in
      Diagnostic.same_length e.span ~doing:"combine" (List.filter_map vector xs);
      unknown ()
    in
    let each ?by_item xs f : value =
      let by_item = Option.value by_item ~default:(List.map (Fun.const true) xs) in
      let values = every xs in
      if not (is_vector e.typ)
      then failing e (fun () -> f values)
      else (
        let columns =
          List.map2
            (fun ((x : C.expr), by_item) (v : value) ->
               match v with
               | List items when by_item && is_vector x.typ -> Some items, v
               | _ -> None, v)
            (List.combine xs by_item)
            values
        in
        let operands =
          List.concat
            (List.map2
               (fun x (items, _) -> List.map (operand x) (Option.to_list items))
               xs
               columns)
        in
        Diagnostic.same_length e.span ~doing:(doing e) operands;
        match operands with
        | [] -> raise Not_constant
        | { length; _ } :: _ ->
          spend (length * List.length xs);
          let rows =
            List.fold_right
              (fun (items, v) rows ->
                 match items with
                 | Some items -> List.map2 List.cons items rows
                 | None -> List.map (List.cons v) rows)
              columns
              (List.init length (fun _ -> []))
          in
          List (List.map (fun row -> failing e (fun () -> f row)) rows))
    in
    let split by_item xs f =
      if List.exists2 (fun by_item (x : C.expr) -> by_item && is_vector x.typ) by_item xs
      then each ~by_item xs f
      else f (every xs)
    in
    let scalars f values =
      if List.exists is_list values then raise Not_constant else f values
    in
    spend 1;
    match e.node with
    | Constant (Number i) when T.repr (T.scalar e.typ) = Float ->
      Float (Integer.to_float i)
    | Constant c -> Value.constant c
    | Absent -> Missing
    | Variable id ->
      (match Stamps.find_opt id.stamp known with
       | Some (Value.List _)
         when T.shape_now e.typ.shape = None && T.allows e.typ.shape Scalar ->
         raise Not_constant
       | Some v -> v
       | None -> raise Not_constant)
    | Nominal x -> here x
    | Use { instance = Some x; _ } ->
      at_call ~outside:(fun span -> not (within e.span span)) e (fun () -> here x)
    | Use { used; given; instance = None } ->
      (match callee used with
       | None ->
         ignore (every given);
         raise Not_constant
       | Some { parameters; body } ->
         let result values =
           let known = bind known (List.map (fun p -> p.id) parameters) values in
           promoted e.typ (at_call e (fun () -> eval known body))
         in
         split (List.map (fun p -> p.by_item) parameters) given result)
    | Apply ({ node = Lambda (ids, body); _ }, xs) when List.compare_lengths ids xs = 0 ->
      eval (bind known ids (every xs)) body
    | Let (id, v, body) ->
      (match here v with
       | v -> eval (Stamps.add id.stamp v known) body
       | exception Not_constant -> eval (Stamps.remove id.stamp known) body)
    | Tuple xs -> Tuple (every xs)
    | List xs -> List (every xs)
    | Record fields ->
      Record (List.combine (List.map fst fields) (every (List.map snd fields)))
    | Field (x, name) ->
      (match here x with
       | Record fields when List.mem_assoc name fields -> List.assoc name fields
       | _ -> raise Not_constant)
    | Construct (name, xs) ->
      (match level e.typ name, xs with
       | Some v, [] -> v
       | None, [] when T.enum_order e.typ <> None -> raise Not_constant
       | _ -> Variant (name, every xs))
    | Element (x, i) ->
      (match every (x :: Option.to_list i) with
       | [ List items ] -> failing e (fun () -> Value.item items (List.length items))
       | [ List items; Int i ] ->
         failing e (fun () -> Value.item items (Integer.to_int i))
       | _ -> raise Not_constant)
    | Slice (x, low, high) ->
      (match every (x :: (Option.to_list low @ Option.to_list high)) with
       | List items :: _ ->
         let bound none = Option.fold ~none ~some:(fun i -> position (here i)) in
         let first = bound 1 low
         and last = bound (List.length items) high in
         failing e (fun () -> Value.slice items first last)
       | _ -> raise Not_constant)
    | Sequence (low, high) ->
      (match every [ low; high ] with
       | [ Int low; Int high ] ->
         let low = Integer.to_int low in
         let length = max 0 (Integer.to_int high - low + 1) in
         spend length;
         List (List.init length (fun k : value -> Int (Integer.of_int (low + k))))
       | _ -> raise Not_constant)
    | Member (x, set) when not (is_vector e.typ) ->
      (match every [ x; set ] with
       | [ Missing; _ ] -> Missing
       | [ v; List items ] ->
         spend (List.length items);
         Bool (List.exists (Value.equal_values v) items)
       | _ -> raise Not_constant)
    | Match ({ node = Tuple xs; _ }, _)
      when List.exists (fun (x : C.expr) -> is_vector x.typ) xs -> side_by_side xs
    | If (c, yes, no) when is_vector c.typ -> side_by_side [ c; yes; no ]
    | Coalesce (x, instead) when is_vector e.typ -> side_by_side [ x; instead ]
    | Match (x, arms) when not (is_vector x.typ) ->
      let v = here x in
      let taken (arm : C.arm) =
        Option.bind (Value.matches [] arm.pattern v) (fun bound ->
          let known =
            List.fold_left (fun known (stamp, v) -> Stamps.add stamp v known) known bound
          in
          match arm.guard with
          | None -> Some (known, arm.body)
          | Some guard ->
            (match eval known guard with
             | Bool true -> Some (known, arm.body)
             | Bool false -> None
             | _ -> raise Not_constant))
      in
      (match List.find_map taken arms with
       | Some (known, body) -> eval known body
       | None -> failing e (fun () -> raise (Value.Failed Unmatched)))
    | Text pieces when not (is_vector e.typ) ->
      let shown =
        List.filter_map
          (function
            | C.Fixed _ -> None
            | Shown (x, format) -> Some (x, format))
          pieces
      in
      let values = every (List.map fst shown) in
      if
        List.exists (fun (_, format) -> format <> None) shown
        || List.exists is_list values
      then raise Not_constant;
      if List.mem Value.Missing values
      then Missing
      else (
        let rec joined (pieces : C.piece list) values =
          match pieces, values with
          | Fixed s :: pieces, _ -> s :: joined pieces values
          | Shown _ :: pieces, v :: values ->
            Value.shown
              ~other:(fun (v : nothing) ->
                match v with
                | _ -> .)
              v
            :: joined pieces values
          | _ -> []
        in
        Text (String.concat "" (joined pieces values)))
    | Builtin (((Map_each | Retain) as row), [ xs; f ]) ->
      (match here xs with
       | List items when row = Map_each ->
         List (List.map (fun v -> apply known f [ v ]) items)
       | List items ->
         List (List.filter (fun v -> apply known f [ v ] = Value.Bool true) items)
       | _ -> raise Not_constant)
    | Builtin (Accumulate, [ xs; first; f ]) ->
      (match every [ xs; first ] with
       | [ List items; first ] ->
         List.fold_left (fun total v -> apply known f [ total; v ]) first items
       | _ -> raise Not_constant)
    | Builtin (Sorted, [ x ]) -> builtin Prelude.Sorted [ here x ]
    | Builtin (Sequence, _) -> unknown ()
    | Builtin (((Present | Absent) as row), xs) when not (is_vector e.typ) ->
      builtin row (every xs)
    | Builtin (row, xs) when exact row -> each xs (scalars (builtin row))
    | Invoke (f, Some { parameters; meaning }, xs) when Function.exact f ->
      let result values =
        if List.mem Value.Missing values
        then Value.Missing
        else (
          let known = bind known (List.map fst parameters) values in
          let value =
            at_call e (fun () -> within_native (fun () -> eval known meaning))
          in
          promoted e.typ value)
      in
      split
        (List.map (fun (_, parameter) -> not (is_vector parameter)) parameters)
        xs
        result
    | Invoke (f, None, xs) when Function.exact f && Value.defines f ->
      each xs (scalars (Value.invoke f))
    | If (c, yes, no) when not (is_vector c.typ) ->
      (match here c with
       | Bool true -> here yes
       | Bool false -> here no
       | _ -> raise Not_constant)
    | Coalesce (x, instead) when not (is_vector e.typ) ->
      (match here x with
       | Missing -> here instead
       | v -> v)
    | Halt message ->
      (match here message with
       | Text message -> Diagnostic.fail ~span:e.span Assertion_failed message
       | _ -> raise Not_constant)
    | Require x when not (is_vector e.typ) ->
      (match here x with
       | Missing -> failing e (fun () -> raise (Value.Failed Missing_condition))
       | v -> v)
    | Unary (op, x) ->
      each [ x ] (scalars (fun values -> Value.unary op (List.hd values)))
    | Binary (((And | Or) as op), a, b) when not (is_vector e.typ) ->
      (match op, here a with
       | And, (Bool false as v) | Or, (Bool true as v) -> v
       | _, v ->
         let other = here b in
         if is_list v || is_list other then raise Not_constant;
         Value.binary op v other)
    | Binary (Power, _, _) -> unknown ()
    | Binary (op, a, b) ->
      each [ a; b ] (fun values ->
        match op, values with
        | (Equal | Not_equal), [ a; b ] -> Value.binary op a b
        | Mod, ([ Float _; _ ] | [ _; Float _ ]) when not !native -> raise Not_constant
        | _, [ a; b ] when not (is_list a || is_list b) -> Value.binary op a b
        | _ -> raise Not_constant)
    | Convert x -> each [ x ] (fun values -> converted e.typ (List.hd values))
    | _ -> unknown ()
  and apply known (f : C.expr) values =
    match (C.inlined f).node with
    | Lambda (ids, body) -> eval (bind known ids values) body
    | _ -> raise Not_constant
  and position = function
    | (Int i : value) -> Integer.to_int i
    | _ -> raise Not_constant
  and builtin row xs = Value.builtin ~call:(fun _ _ -> raise Not_constant) row xs
  and converted typ v =
    match v, T.repr (T.scalar typ) with
    | Missing, _ -> Missing
    | Int i, Float -> Float (Integer.to_float i)
    | Bool b, Float -> Float (if b then 1. else 0.)
    | Bool b, Int -> Int (if b then Integer.one else Integer.zero)
    | Float f, Int ->
      if Float.abs f > Integer.to_float Integer.max
      then raise (Value.Failed Outside_conversion)
      else Int (Integer.of_int (Float.to_int f))
    | Level (_, name), _ ->
      (match level typ name with
       | Some v -> v
       | None -> raise Not_constant)
    | ((Int _ | Float _) as v), (Int | Float | Var _) -> v
    | _ -> raise Not_constant
  in
  match eval named e with
  | v -> Value v
  | exception (Not_constant | Exhausted) -> Unknown
  | exception Diagnostic.Error d -> Fails d
;;
