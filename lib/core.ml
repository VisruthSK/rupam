open Sexplib0.Sexp_conv

type id =
  { name : string
  ; stamp : int
  }
[@@deriving sexp_of]

type shape =
  | Scalar
  | Columnar
[@@deriving sexp_of]

type policy =
  | Skip
  | Keep
  | Fail
[@@deriving sexp_of]

type decision =
  | Decided of policy
  | Pending of int

let sexp_of_decision = function
  | Decided p -> sexp_of_policy p
  | Pending stamp -> Sexplib0.Sexp.List [ Atom "Pending"; sexp_of_int stamp ]
;;

type constant =
  | Int of Integer.t
  | Float of float
  | Number of Integer.t
  | Text of string
  | Path of string
  | Bool of bool
  | Date of int
  | Time of int
  | Regex of Regex.t
  | Picture of Date_format.t
[@@deriving sexp_of]

type format =
  | Number_format of string
  | Date_picture of Date_format.t
[@@deriving sexp_of]

type direction =
  | Ascending
  | Descending
[@@deriving sexp_of]

type ties =
  | Average_ties
  | Min_ties
  | Max_ties
  | Dense_ties
[@@deriving sexp_of]

type 'g expression =
  { node : 'g form
  ; typ : Types.t
  ; span : Syntax.span
  }

and 'g form =
  | Constant of constant
  | Absent
  | Variable of id
  | Column of string
  | Builtin of Prelude.row * 'g expression list
  | Absolute_path of string
  | Reduce of Prelude.reduction * decision * 'g expression
  | Window of 'g windowed * ('g expression * direction) list
  | Count
  | Unary of Syntax.unary * 'g expression
  | Binary of Syntax.binary * 'g expression * 'g expression
  | Convert of 'g expression
  | Lift of (id * 'g expression) list * 'g expression
  | Each of (id * 'g expression) list * 'g expression
  | If of 'g expression * 'g expression * 'g expression
  | Coalesce of 'g expression * 'g expression
  | Require of 'g expression
  | Match of 'g expression * 'g branch list
  | Lambda of id list * 'g expression
  | Apply of 'g expression * 'g expression list
  | Call of 'g application
  | Construct of string * 'g expression list
  | Let of id * 'g expression * 'g expression
  | Tuple of 'g expression list
  | List of 'g expression list
  | Record of (string * 'g expression) list
  | Field of 'g expression * string
  | Member of 'g expression * 'g expression
  | Sequence of 'g expression * 'g expression
  | Element of 'g expression * 'g expression option
  | Slice of 'g expression * 'g expression option * 'g expression option
  | Foreign of string * string * 'g expression list
  | Text of 'g part list
  | Embedded of 'g

and 'g windowed =
  | Shift of
      { positions : int
      ; input : 'g expression
      ; default : 'g expression option
      }
  | Position
  | Rank
  | Ranking of
      { ties : ties
      ; input : 'g expression
      ; decision : decision
      }
  | Running of
      { average : bool
      ; input : 'g expression
      ; decision : decision
      }

and 'g application =
  { helper : id
  ; args : 'g expression list
  ; body : 'g expression option
  ; inline : 'g expression option
  }

and 'g branch =
  { pattern : pattern
  ; guard : 'g expression option
  ; body : 'g expression
  }

and pattern =
  | Wildcard
  | Bind of id
  | Equals of constant
  | Missing
  | Present of pattern
  | Between of (constant * bool) option * (constant * bool) option
  | Tag of string * pattern list
  | Elements of pattern list
  | Fields of (string * id) list
  | Either of pattern list
  | Named of id * pattern

and 'g part =
  | Fixed of string
  | Shown of 'g expression * format option
[@@deriving sexp_of]

let direction_name = function
  | Ascending -> "asc"
  | Descending -> "desc"
;;

let policy_name = function
  | Skip -> "skip"
  | Keep -> "keep"
  | Fail -> "error"
;;

let policies = List.map (fun p -> policy_name p, p) [ Skip; Keep; Fail ]

let decided = function
  | Decided p -> p
  | Pending _ -> invalid_arg "A reduction reached lowering with an undischarged policy"
;;

let shape e =
  match Types.shape_now e.typ.shape with
  | Some Column -> Columnar
  | Some (Scalar | Vector) | None -> Scalar
;;

let constant_text = function
  | Int i | Number i -> Integer.to_string i
  | Float f -> Display.float f
  | Text s | Path s -> s
  | Bool b -> Display.bool b
  | Date d -> Calendar.to_iso d
  | Time t -> Time_of_day.to_iso t
  | Regex r -> Regex.source r
  | Picture p -> Date_format.picture p
;;

let rec bounds_text = function
  | Between (low, high) ->
    List.exists
      (function
        | Some ((Text _ : constant), _) -> true
        | _ -> false)
      [ low; high ]
  | Present p | Named (_, p) -> bounds_text p
  | Tag (_, ps) | Elements ps | Either ps -> List.exists bounds_text ps
  | Wildcard | Bind _ | Equals _ | Missing | Fields _ -> false
;;

let rec pattern_ids = function
  | Wildcard | Equals _ | Missing | Between _ -> []
  | Bind id -> [ id ]
  | Named (id, p) -> id :: pattern_ids p
  | Present p -> pattern_ids p
  | Fields fields -> List.map snd fields
  | Tag (_, ps) | Elements ps | Either ps -> List.concat_map pattern_ids ps
;;

type 'g computed_domain =
  | Domain_range of 'g expression * 'g expression
  | Domain_items of 'g expression list

module type GRAMMAR = sig
  type t

  val exists : (t expression -> bool) -> t -> bool
  val map : (t expression -> t expression) -> t -> t
end

module type TRAVERSAL = sig
  type grammar
  type expr = grammar expression
  type node = grammar form
  type arm = grammar branch

  val exists : (expr -> bool) -> expr -> bool
  val columns : expr -> string list
  val reads_rows : expr -> bool
  val reduces : expr -> bool
  val inlined : expr -> expr
  val computed_domain : expr -> grammar computed_domain option
  val map : (expr -> expr) -> expr -> expr
  val map_arms : (expr -> expr) -> arm list -> arm list
  val children : expr -> expr list
  val rewrite : (expr -> expr) -> expr -> expr
  val iter : (expr -> unit) -> expr -> unit
  val binders : expr -> id list
  val rename : (id -> id) -> expr -> expr
  val substitute : id -> expr -> expr -> expr
  val unnamed : expr -> expr
  val integer_arithmetic : expr -> bool
  val called : id list -> expr -> id option
  val replace : (id * expr) list -> expr -> expr
  val mentions : id list -> expr -> bool
  val orders_text : expr -> bool
end

module Traversal (Grammar : GRAMMAR) = struct
  type expr = Grammar.t expression
  type node = Grammar.t form
  type arm = Grammar.t branch

  let rec exists f e =
    f e
    ||
    let any = List.exists (exists f) in
    match e.node with
    | Constant _ | Absent | Absolute_path _ | Variable _ | Column _ | Count -> false
    | Embedded g -> Grammar.exists (exists f) g
    | Builtin (_, xs) | Construct (_, xs) | Foreign (_, _, xs) | Tuple xs | List xs ->
      any xs
    | Reduce (_, _, x)
    | Unary (_, x)
    | Convert x
    | Require x
    | Lambda (_, x)
    | Field (x, _) -> exists f x
    | Binary (_, a, b) | Coalesce (a, b) | Let (_, a, b) | Member (a, b) | Sequence (a, b)
      -> any [ a; b ]
    | Element (x, i) -> any (x :: Option.to_list i)
    | Slice (x, a, b) -> any ((x :: Option.to_list a) @ Option.to_list b)
    | If (a, b, c) -> any [ a; b; c ]
    | Lift (bound, body) | Each (bound, body) -> any (body :: List.map snd bound)
    | Match (x, arms) ->
      any (x :: List.concat_map (fun (a : arm) -> a.body :: Option.to_list a.guard) arms)
    | Apply (g, xs) -> any (g :: xs)
    | Call c -> any (c.args @ Option.to_list c.body)
    | Window (window, order) ->
      any
        ((match window with
          | Shift { input; default; _ } -> input :: Option.to_list default
          | Ranking { input; _ } | Running { input; _ } -> [ input ]
          | Position | Rank -> [])
         @ List.map fst order)
    | Record fs -> any (List.map snd fs)
    | Text pieces ->
      any
        (List.filter_map
           (function
             | Shown (x, _) -> Some x
             | Fixed _ -> None)
           pieces)
  ;;

  let columns e =
    let found = ref [] in
    ignore
      (exists
         (fun e ->
            (match e.node with
             | Column n when not (List.mem n !found) -> found := n :: !found
             | _ -> ());
            false)
         e);
    List.rev !found
  ;;

  let reads_rows =
    exists (fun e ->
      match e.node with
      | Column _ | Count -> true
      | _ -> false)
  ;;

  let reduces =
    exists (fun e ->
      match e.node with
      | Reduce _ | Window _ | Count -> true
      | _ -> false)
  ;;

  let rec inlined e =
    match e.node with
    | Call { body = Some body; _ } -> inlined body
    | _ -> e
  ;;

  let map_arms f arms =
    List.map
      (fun (a : arm) -> { a with guard = Option.map f a.guard; body = f a.body })
      arms
  ;;

  let map f e =
    let node : node =
      match e.node with
      | ( Constant _
        | Absent
        | Absolute_path _
        | Variable _
        | Column _
        | Count
        | Embedded _ ) as node -> node
      | Builtin (r, xs) -> Builtin (r, List.map f xs)
      | Reduce (r, d, x) -> Reduce (r, d, f x)
      | Window (window, order) ->
        Window
          ( (match window with
             | Shift s ->
               Shift { s with input = f s.input; default = Option.map f s.default }
             | Ranking r -> Ranking { r with input = f r.input }
             | Running r -> Running { r with input = f r.input }
             | (Position | Rank) as w -> w)
          , List.map (fun (x, d) -> f x, d) order )
      | Unary (op, x) -> Unary (op, f x)
      | Binary (op, a, b) -> Binary (op, f a, f b)
      | Convert x -> Convert (f x)
      | Lift (bound, body) -> Lift (List.map (fun (id, x) -> id, f x) bound, f body)
      | Each (bound, body) -> Each (List.map (fun (id, x) -> id, f x) bound, f body)
      | If (a, b, c) -> If (f a, f b, f c)
      | Coalesce (a, b) -> Coalesce (f a, f b)
      | Require x -> Require (f x)
      | Match (x, arms) -> Match (f x, map_arms f arms)
      | Lambda (ids, body) -> Lambda (ids, f body)
      | Apply (g, xs) -> Apply (f g, List.map f xs)
      | Call c ->
        Call
          { c with
            args = List.map f c.args
          ; body = Option.map f c.body
          ; inline = Option.map f c.inline
          }
      | Construct (n, xs) -> Construct (n, List.map f xs)
      | Let (id, v, body) -> Let (id, f v, f body)
      | Tuple xs -> Tuple (List.map f xs)
      | List xs -> List (List.map f xs)
      | Record fs -> Record (List.map (fun (n, x) -> n, f x) fs)
      | Field (x, n) -> Field (f x, n)
      | Member (x, set) -> Member (f x, f set)
      | Sequence (a, b) -> Sequence (f a, f b)
      | Element (x, i) -> Element (f x, Option.map f i)
      | Slice (x, a, b) -> Slice (f x, Option.map f a, Option.map f b)
      | Foreign (m, g, xs) -> Foreign (m, g, List.map f xs)
      | Text pieces ->
        Text
          (List.map
             (function
               | Shown (x, s) -> Shown (f x, s)
               | p -> p)
             pieces)
    in
    { e with node }
  ;;

  let children e =
    let found = ref [] in
    ignore
      (map
         (fun x ->
            found := x :: !found;
            x)
         e);
    List.rev !found
  ;;

  let rec rewrite f e =
    let e = map (rewrite f) (f e) in
    match e.node with
    | Embedded g -> { e with node = Embedded (Grammar.map (rewrite f) g) }
    | _ -> e
  ;;

  let iter f e =
    ignore
      (rewrite
         (fun x ->
            f x;
            x)
         e)
  ;;

  let binders e =
    let found = ref [] in
    iter
      (fun x ->
         let bound =
           match x.node with
           | Lift (bound, _) | Each (bound, _) -> List.map fst bound
           | Let (id, _, _) -> [ id ]
           | Lambda (ids, _) -> ids
           | Match (_, arms) -> List.concat_map (fun a -> pattern_ids a.pattern) arms
           | _ -> []
         in
         List.iter
           (fun (id : id) ->
              if not (List.exists (fun (b : id) -> b.stamp = id.stamp) !found)
              then found := id :: !found)
           bound)
      e;
    List.rev !found
  ;;

  let rename f =
    let rec pattern = function
      | (Wildcard | Equals _ | Missing | Between _) as p -> p
      | Bind i -> Bind (f i)
      | Named (i, p) -> Named (f i, pattern p)
      | Present p -> Present (pattern p)
      | Fields fields -> Fields (List.map (fun (n, i) -> n, f i) fields)
      | Tag (t, ps) -> Tag (t, List.map pattern ps)
      | Elements ps -> Elements (List.map pattern ps)
      | Either ps -> Either (List.map pattern ps)
    in
    let bound = List.map (fun (i, x) -> f i, x) in
    rewrite (fun e ->
      let node =
        match e.node with
        | Variable v -> Variable (f v)
        | Lift (b, body) -> Lift (bound b, body)
        | Each (b, body) -> Each (bound b, body)
        | Let (i, v, body) -> Let (f i, v, body)
        | Lambda (ids, body) -> Lambda (List.map f ids, body)
        | Match (s, arms) ->
          Match (s, List.map (fun a -> { a with pattern = pattern a.pattern }) arms)
        | node -> node
      in
      { e with node })
  ;;

  let rec substitute (id : id) (value : expr) (e : expr) : expr =
    match e.node with
    | Variable v when v.stamp = id.stamp -> { e with node = value.node }
    | _ -> map (substitute id value) e
  ;;

  let rec computed_domain e =
    match e.node with
    | Sequence (first, last) -> Some (Domain_range (first, last))
    | List items -> Some (Domain_items items)
    | Call { body = Some body; _ } -> computed_domain body
    | Let (id, value, body) -> computed_domain (substitute id value body)
    | Convert values when Types.vector_element values.typ <> None ->
      computed_domain values
    | Each ([ (id, values) ], { node = Convert { node = Variable item; _ }; _ })
      when id = item -> computed_domain values
    | _ -> None
  ;;

  let rec integer_arithmetic e =
    exists
      (fun e ->
         match e.node with
         | Binary ((Add | Sub | Mul), _, _) -> Types.scalar e.typ = Int
         | Call { inline = Some body; _ } -> integer_arithmetic body
         | _ -> false)
      e
  ;;

  let called ids body =
    match body.node with
    | Call { helper; args; body = None; _ }
      when List.length ids = List.length args
           && List.for_all2
                (fun (id : id) arg ->
                   match arg.node with
                   | Variable v -> v.stamp = id.stamp
                   | _ -> false)
                ids
                args -> Some helper
    | _ -> None
  ;;

  let rec unnamed (e : expr) =
    match e.node with
    | Let (id, value, body) -> substitute id value (unnamed body)
    | _ -> e
  ;;

  let rec replace (bindings : (id * expr) list) (e : expr) : expr =
    match e.node with
    | Variable v ->
      (match List.find_opt (fun ((id : id), _) -> id.stamp = v.stamp) bindings with
       | Some (_, value) -> value
       | None -> e)
    | _ -> map (replace bindings) e
  ;;

  let mentions ids =
    exists (fun e ->
      match e.node with
      | Variable v -> List.exists (fun (id : id) -> id.stamp = v.stamp) ids
      | _ -> false)
  ;;

  let orders_text =
    exists (fun e ->
      match e.node with
      | Binary ((Less | Less_equal | Greater | Greater_equal), a, _) ->
        Types.repr (Types.scalar a.typ) = String
      | Reduce (Fold (Least | Greatest), _, x) -> Types.repr (Types.scalar x.typ) = String
      | Match (_, arms) -> List.exists (fun arm -> bounds_text arm.pattern) arms
      | _ -> false)
  ;;
end
