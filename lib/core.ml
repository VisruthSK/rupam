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

type 't decision =
  | Decided of policy
  | Pending : int -> Types.t decision

let sexp_of_decision (type t) _ : t decision -> Sexplib0.Sexp.t = function
  | Decided p -> sexp_of_policy p
  | Pending stamp -> List [ Atom "Pending"; sexp_of_int stamp ]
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

type agreement =
  | Equal_lengths
  | Unproved_lengths
[@@deriving sexp_of]

type _ phase =
  | Unsolved : Types.t phase
  | Solved : Ground.t phase

type ('t, 'g) expression =
  { node : ('t, 'g) form
  ; typ : 't
  ; span : Syntax.span
  ; phase : ('t phase[@sexp.opaque]) [@sexp_drop_if fun _ -> true]
  }

and ('t, 'g) form =
  | Constant of constant
  | Absent
  | Variable of id
  | Column of string
  | Builtin of Prelude.row * ('t, 'g) expression list
  | Invoke of Function.t * ('t, 'g) definition option * ('t, 'g) expression list
  | Absolute_path of string
  | Reduce of Prelude.reduction * 't decision * ('t, 'g) expression
  | Window of ('t, 'g) windowed * (('t, 'g) expression * direction) list
  | Count
  | Rowwise of
      { values : ('t, 'g) expression list
      ; body : ('t, 'g) expression
      }
  | Unary of Syntax.unary * ('t, 'g) expression
  | Binary of Syntax.binary * ('t, 'g) expression * ('t, 'g) expression
  | Convert of ('t, 'g) expression
  | Nominal of ('t, 'g) expression
  | Lift :
      (id * (Ground.t, 'g) expression) list * (Ground.t, 'g) expression
      -> (Ground.t, 'g) form
  | Each : 'g aligned * (Ground.t, 'g) expression -> (Ground.t, 'g) form
  | If of ('t, 'g) expression * ('t, 'g) expression * ('t, 'g) expression
  | Coalesce of ('t, 'g) expression * ('t, 'g) expression
  | Require of ('t, 'g) expression
  | Match of ('t, 'g) expression * ('t, 'g) branch list
  | Lambda of id list * ('t, 'g) expression
  | Apply of ('t, 'g) expression * ('t, 'g) expression list
  | Call : (Ground.t, 'g) call -> (Ground.t, 'g) form
  | Use : (Types.t, 'g) use -> (Types.t, 'g) form
  | Construct of string * ('t, 'g) expression list
  | Let of id * ('t, 'g) expression * ('t, 'g) expression
  | Tuple of ('t, 'g) expression list
  | List of ('t, 'g) expression list
  | Record of (string * ('t, 'g) expression) list
  | Field of ('t, 'g) expression * string
  | Member of ('t, 'g) expression * ('t, 'g) expression
  | Sequence of ('t, 'g) expression * ('t, 'g) expression
  | Element of ('t, 'g) expression * ('t, 'g) expression option
  | Slice of ('t, 'g) expression * ('t, 'g) expression option * ('t, 'g) expression option
  | Foreign of string * string * ('t, 'g) expression list
  | Text of ('t, 'g) part list
  | Embedded of 'g

and 'g aligned =
  { vectors : (id * (Ground.t, 'g) expression) list
  ; lengths : agreement
  }

and ('t, 'g) definition =
  { parameters : (id * 't) list
  ; meaning : ('t, 'g) expression
  }

and ('t, 'g) windowed =
  | Shift of
      { positions : int
      ; input : ('t, 'g) expression
      ; default : ('t, 'g) expression option
      }
  | Position
  | Rank
  | Ranking of
      { ties : ties
      ; input : ('t, 'g) expression
      ; decision : 't decision
      }
  | Running of
      { average : bool
      ; input : ('t, 'g) expression
      ; decision : 't decision
      }

and ('t, 'g) call =
  { helper : id
  ; args : ('t, 'g) expression list
  ; inline : ('t, 'g) expression
  }

and ('t, 'g) use =
  { used : id
  ; given : ('t, 'g) expression list
  ; instance : ('t, 'g) expression option
  }

and ('t, 'g) branch =
  { pattern : pattern
  ; guard : ('t, 'g) expression option
  ; body : ('t, 'g) expression
  }

and pattern =
  | Wildcard
  | Bind of id
  | Equals of constant
  | Missing
  | Present of pattern
  | Between of (constant * bool) option * (constant * bool) option
  | Tag of string * pattern list
  | Level of string
  | Unwrapped of pattern
  | Elements of pattern list
  | Fields of (string * id) list
  | Either of pattern list
  | Named of id * pattern

and ('t, 'g) part =
  | Fixed of string
  | Shown of ('t, 'g) expression * format option
[@@deriving sexp_of]

let row_value = ".value"

let parts (type t g) (node : (t, g) form) : (t, g) expression list =
  match node with
  | Constant _ | Absent | Absolute_path _ | Variable _ | Column _ | Count | Embedded _ ->
    []
  | Builtin (_, xs)
  | Invoke (_, _, xs)
  | Construct (_, xs)
  | Foreign (_, _, xs)
  | Tuple xs
  | List xs
  | Rowwise { values = xs; _ } -> xs
  | Reduce (_, _, x)
  | Unary (_, x)
  | Convert x
  | Nominal x
  | Require x
  | Lambda (_, x)
  | Field (x, _) -> [ x ]
  | Binary (_, a, b) | Coalesce (a, b) | Let (_, a, b) | Member (a, b) | Sequence (a, b)
    -> [ a; b ]
  | Element (x, i) -> x :: Option.to_list i
  | Slice (x, a, b) -> (x :: Option.to_list a) @ Option.to_list b
  | If (a, b, c) -> [ a; b; c ]
  | Lift (bound, body) -> body :: List.map snd bound
  | Each ({ vectors; _ }, body) -> body :: List.map snd vectors
  | Match (x, arms) ->
    x :: List.concat_map (fun (a : _ branch) -> a.body :: Option.to_list a.guard) arms
  | Apply (g, xs) -> g :: xs
  | Call { args; _ } -> args
  | Use { given; instance; _ } -> given @ Option.to_list instance
  | Window (window, order) ->
    (match window with
     | Shift { input; default; _ } -> input :: Option.to_list default
     | Ranking { input; _ } | Running { input; _ } -> [ input ]
     | Position | Rank -> [])
    @ List.map fst order
  | Record fs -> List.map snd fs
  | Text pieces ->
    List.filter_map
      (function
        | Shown (x, _) -> Some x
        | Fixed _ -> None)
      pieces
;;

let declared (parameters, result) =
  let ground = Ground.of_solved in
  List.map (fun t -> ground t) parameters, ground result
;;

let rec pattern_fits (typ : Ground.t) = function
  | Wildcard | Bind _ | Missing -> true
  | Named (_, p) | Present p -> pattern_fits typ p
  | Equals c -> constant_fits typ c
  | Between (low, high) ->
    List.for_all
      (Option.fold ~none:true ~some:(fun (c, _) -> constant_fits typ c))
      [ low; high ]
  | Either ps -> List.for_all (pattern_fits typ) ps
  | Elements ps ->
    (match Ground.payload typ with
     | Tuple ts -> List.length ts = List.length ps && List.for_all2 pattern_fits ts ps
     | Parameter _ -> true
     | _ -> false)
  | Tag _ ->
    (match Ground.payload typ with
     | Variant _ | Parameter _ -> true
     | _ -> false)
  | Level tag ->
    (match Ground.levels typ, Ground.payload typ with
     | Some levels, _ -> List.mem tag levels
     | None, Parameter _ -> true
     | None, _ -> false)
  | Unwrapped p ->
    (match Ground.payload typ with
     | Newtype { holds; _ } -> pattern_fits (Ground.single holds) p
     | Parameter _ -> true
     | _ -> false)
  | Fields fields ->
    (match Ground.payload typ with
     | Record { fields = known; rest } ->
       rest <> None || List.for_all (fun (name, _) -> List.mem_assoc name known) fields
     | Parameter _ -> true
     | _ -> false)

and constant_fits typ = function
  | Int _ | Float _ | Number _ -> Ground.holds Int typ || Ground.holds Float typ
  | Text _ -> Ground.holds String typ
  | Path _ -> Ground.holds Path typ
  | Bool _ -> Ground.holds Bool typ
  | Date _ -> Ground.holds Date typ
  | Time _ -> Ground.holds Time typ
  | Regex _ | Picture _ -> Ground.holds String typ
;;

let arithmetic_fits (op : Syntax.binary) (a : Ground.t) (b : Ground.t) typ =
  match op, Ground.payload a, Ground.payload b with
  | _, Parameter _, _ | _, _, Parameter _ -> true
  | (Div | Power), Float, Float -> Ground.holds Float typ
  | (Add | Sub), Date, (Duration | Period) -> Ground.holds Date typ
  | Sub, Date, Date -> Ground.holds Int typ
  | (Add | Sub), ((Duration | Period) as step), other ->
    step = other && Ground.holds step typ
  | (Add | Sub | Mul | Mod), left, right ->
    Ground.numeric left && left = right && Ground.holds left typ
  | _ -> false
;;

let window_fits typ order window =
  let agrees x = Ground.agree x.typ typ in
  List.for_all (fun (x, _) -> Ground.rows x.typ <> None) order
  &&
  match window with
  | Shift { input; default; _ } ->
    agrees input && Option.fold default ~none:true ~some:agrees
  | Position | Rank -> Ground.holds Int typ
  | Ranking { ties = Average_ties; _ } -> Ground.holds Float typ
  | Ranking { ties = Min_ties | Max_ties | Dense_ties; _ } -> Ground.holds Int typ
  | Running { average; input; _ } ->
    agrees input
    && Ground.(holds Int typ || holds Float typ)
    && ((not average) || Ground.holds Float typ)
;;

let conversion_fits (from : Ground.t) (onto : Ground.t) =
  match Ground.payload from, Ground.payload onto with
  | Parameter _, _ | _, Parameter _ -> true
  | (Int | Float | Bool), (Int | Float) -> true
  | Enum _, Enum _ -> Ground.agree from onto
  | a, b -> a = b
;;

let nominal_fits (from : Ground.t) (onto : Ground.t) =
  match Ground.payload from, Ground.payload onto with
  | Parameter _, _ | _, Parameter _ -> true
  | Newtype { holds; _ }, base | base, Newtype { holds; _ } -> holds = base
  | _ -> false
;;

let violation (type g) (typ : Ground.t) (node : (Ground.t, g) form) =
  let bool = Ground.holds Ground.Bool in
  let rule name kept = if kept then None else Some name in
  let typed =
    match node with
    | Constant (Int _) -> rule "an Int literal has type Int" (Ground.holds Int typ)
    | Constant (Float _) -> rule "a Float literal has type Float" (Ground.holds Float typ)
    | Constant (Text _) ->
      rule "a String literal has type String" (Ground.holds String typ)
    | Constant (Path _) -> rule "a path literal has type Path" (Ground.holds Path typ)
    | Absolute_path _ -> rule "an absolute path is a String" (Ground.holds String typ)
    | Constant (Bool _) -> rule "a Bool literal has type Bool" (bool typ)
    | Constant (Date _) -> rule "a date literal has type Date" (Ground.holds Date typ)
    | Constant (Time _) -> rule "a time literal has type Time" (Ground.holds Time typ)
    | Constant (Regex _) -> rule "a regex literal has type Regex" (Ground.holds Regex typ)
    | Constant (Picture _) ->
      rule "a date picture has type String" (Ground.holds String typ)
    | Constant (Number _) ->
      rule
        "an open number has a generic type"
        (match Ground.payload typ with
         | Parameter _ -> true
         | _ -> false)
    | Absent -> rule "None has an optional type" (not (Ground.never_optional typ))
    | Column _ -> rule "a column has rows" (Ground.rows typ <> None)
    | Count -> rule "a row count is an Int" (Ground.holds Int typ)
    | Unary (Not, x) -> rule "not takes and gives Bool" (bool x.typ && bool typ)
    | Unary (Negate, x) -> rule "negation keeps its type" (Ground.agree x.typ typ)
    | Binary ((And | Or), a, b) ->
      rule "and and or take and give Bool" (bool a.typ && bool b.typ && bool typ)
    | Binary
        ((Equal | Not_equal | Less | Less_equal | Greater | Greater_equal | Approx), a, b)
      ->
      rule
        "a comparison takes two values of one type and gives Bool"
        (Ground.agree a.typ b.typ && bool typ)
    | Binary (((Add | Sub | Mul | Div | Mod | Power) as op), a, b) ->
      rule
        "arithmetic takes two values its operator accepts and gives its type"
        (arithmetic_fits op a.typ b.typ typ)
    | Builtin (row, args) ->
      rule
        "a built-in function takes and gives its declared types"
        (Ground.fits
           (declared (Signature.row 0 row))
           (List.map (fun x -> x.typ) args)
           typ)
    | Invoke (f, definition, args) ->
      let types =
        match definition, Function.signature f with
        | Some { parameters; meaning }, _ -> Some (List.map snd parameters, meaning.typ)
        | None, signature -> Option.map declared signature
      in
      rule
        "a library function takes and gives its declared types"
        (Option.fold types ~none:false ~some:(fun types ->
           Ground.fits types (List.map (fun x -> x.typ) args) typ))
    | Reduce (Count, _, _) -> rule "a count is an Int" (Ground.holds Int typ)
    | Reduce (reduction, _, x) ->
      rule
        "a reduction takes and gives its declared types"
        (Ground.fits
           (declared (Signature.reduction 0 reduction))
           [ Ground.position x.typ ]
           typ)
    | Rowwise { values; body } ->
      rule
        "a row's values share one type and its function gives the result's type"
        (Ground.agree body.typ typ
         && List.for_all
              (fun (x : (Ground.t, g) expression) ->
                 Ground.agree x.typ (List.hd values).typ)
              values)
    | Window (window, order) ->
      rule "a window takes and gives its declared types" (window_fits typ order window)
    | Convert x ->
      rule
        "a conversion is between numbers, from Bool or between two orders of an enum"
        (conversion_fits x.typ typ)
    | Nominal x ->
      rule
        "a newtype is wrapped around or taken off a value of its base type"
        (nominal_fits x.typ typ)
    | Construct (tag, arguments) ->
      rule
        "a constructor gives its variant or enum"
        (match Ground.payload typ with
         | Variant _ | Parameter _ -> true
         | Enum { levels; _ } -> arguments = [] && List.mem_assoc tag levels
         | _ -> false)
    | Foreign (_, _, [ x ]) ->
      rule "a host function keeps its type" (Ground.agree x.typ typ)
    | Apply (f, args) ->
      rule
        "a function is applied to its parameter types and gives its result type"
        (match Ground.payload f.typ with
         | Arrow (parameters, result) ->
           Ground.agree_all parameters (List.map (fun x -> x.typ) args)
           && Ground.agree result typ
         | Parameter _ -> true
         | _ -> false)
    | If (c, a, b) ->
      rule
        "a condition is a present Bool and both branches have the result's type"
        (bool c.typ
         && (not (Ground.is_optional c.typ))
         && Ground.agree a.typ typ
         && Ground.agree b.typ typ)
    | Coalesce (a, b) ->
      rule
        "coalesce takes values of its own type"
        (Ground.agree a.typ typ && Ground.agree b.typ typ)
    | Require x -> rule "a required condition is Bool" (bool x.typ)
    | Match (subject, arms) ->
      rule
        "every arm has a pattern of the subject's type, a Bool guard and the result's \
         type"
        (List.for_all
           (fun (arm : _ branch) ->
              pattern_fits subject.typ arm.pattern
              && Ground.agree arm.body.typ typ
              && Option.fold arm.guard ~none:true ~some:(fun g -> bool g.typ))
           arms)
    | Let (_, _, body) | Sequence (_, body) | Lift (_, body) ->
      rule "a body has the result's type" (Ground.agree body.typ typ)
    | Each (_, body) ->
      rule
        "a body over a vector has the type of its elements"
        (Ground.agree body.typ (Ground.position typ))
    | Call { inline; _ } ->
      rule "an inlined call has the result's type" (Ground.agree inline.typ typ)
    | List xs ->
      rule
        "every item has the vector's type"
        (List.for_all (fun x -> Ground.agree x.typ { typ with shape = Some Scalar }) xs)
    | Tuple xs ->
      rule
        "a tuple has the types of its items"
        (match Ground.payload typ with
         | Tuple ts -> Ground.agree_all (List.map (fun x -> x.typ) xs) ts
         | _ -> false)
    | Record fields ->
      rule
        "a record has the names and types of its fields"
        (Ground.agree
           (Ground.single
              (Record (Ground.closed (List.map (fun (n, x) -> n, x.typ) fields))))
           typ)
    | Field (x, name) ->
      rule
        "a field has the type its record gives it"
        (match Ground.payload x.typ with
         | Record { fields; rest } | Table { fields; rest } ->
           (match List.assoc_opt name fields with
            | Some field -> Ground.agree field typ
            | None -> rest <> None)
         | Parameter _ -> true
         | _ -> false)
    | Slice (x, low, high) ->
      let position = Option.fold ~none:true ~some:(fun x -> Ground.holds Int x.typ) in
      rule
        "a slice keeps its type and has Int bounds"
        (Ground.agree x.typ typ && position low && position high)
    | Element (x, index) ->
      rule
        "an item has its vector's item type and an Int position"
        (Option.fold index ~none:true ~some:(fun x -> Ground.holds Int x.typ)
         && Ground.agree
              (Option.value (Ground.vector_element x.typ) ~default:Ground.anything)
              typ)
    | Lambda (ids, body) ->
      rule
        "a function has one type for each parameter and its body has the result's type"
        (match Ground.payload typ with
         | Arrow (parameters, result) ->
           List.length ids = List.length parameters && Ground.agree body.typ result
         | Parameter _ -> true
         | _ -> false)
    | Text _ -> rule "text has type String" (Ground.holds String typ)
    | Member (x, set) ->
      rule
        "membership compares values of one type and gives Bool"
        (bool typ
         && Ground.agree
              x.typ
              (Option.value (Ground.vector_element set.typ) ~default:Ground.anything))
    | Variable _ | Foreign _ | Embedded _ -> None
  in
  match typed with
  | Some _ -> typed
  | None ->
    let rec together shared = function
      | [] -> true
      | x :: rest ->
        (match shared, Ground.rows x.typ with
         | _, None -> together shared rest
         | None, found -> together found rest
         | Some rows, Some found -> Rows.same rows found && together shared rest)
    in
    rule
      "every column operand has the same rows"
      (together (Ground.rows typ) (parts node))
;;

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
let decided (Decided policy : Ground.t decision) = policy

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
  | Present p | Named (_, p) | Unwrapped p -> bounds_text p
  | Tag (_, ps) | Elements ps | Either ps -> List.exists bounds_text ps
  | Wildcard | Bind _ | Equals _ | Missing | Level _ | Fields _ -> false
;;

let rec pattern_ids = function
  | Wildcard | Equals _ | Missing | Level _ | Between _ -> []
  | Bind id -> [ id ]
  | Named (id, p) -> id :: pattern_ids p
  | Present p | Unwrapped p -> pattern_ids p
  | Fields fields -> List.map snd fields
  | Tag (_, ps) | Elements ps | Either ps -> List.concat_map pattern_ids ps
;;

type selection =
  | Holds
  | Fails
  | Is_missing
  | Is_present
  | Not_false
  | Not_true

type ('t, 'g) demand =
  | Same_rows
  | Selected of (('t, 'g) expression * selection) list
  | Matched of int
  | Whole_group

type access = Reads of string

type ('t, 'g) computed_domain =
  | Domain_range of ('t, 'g) expression * ('t, 'g) expression
  | Domain_items of ('t, 'g) expression list

module type GRAMMAR = sig
  type 't t

  val exists : (('t, 't t) expression -> bool) -> 't t -> bool
  val map : (('t, 't t) expression -> ('t, 't t) expression) -> 't t -> 't t
  val violation : Ground.t -> Ground.t t -> string option
  val rows : 't t -> Rows.change list
  val effects : 't t -> access list
end

module type TRAVERSAL = sig
  type 't grammar
  type 't tree = ('t, 't grammar) expression

  val draft : Syntax.span -> Types.t -> (Types.t, Types.t grammar) form -> Types.t tree

  val solved
    :  Syntax.span
    -> Ground.t
    -> (Ground.t, Ground.t grammar) form
    -> Ground.t tree

  val remake : ?span:Syntax.span -> ?typ:'t -> 't tree -> ('t, 't grammar) form -> 't tree
  val retype : 't -> 't tree -> 't tree
  val respan : Syntax.span -> 't tree -> 't tree
  val effects : 't tree -> access list
  val exists : ('t tree -> bool) -> 't tree -> bool
  val columns : 't tree -> string list
  val reads_rows : 't tree -> bool
  val is_column : string -> 't tree -> bool
  val reduces : 't tree -> bool
  val inlined : 't tree -> 't tree
  val map : ('t tree -> 't tree) -> 't tree -> 't tree

  val map_arms
    :  ('s tree -> 't tree)
    -> ('s, 's grammar) branch list
    -> ('t, 't grammar) branch list

  val children : 't tree -> 't tree list
  val rewrite : ('t tree -> 't tree) -> 't tree -> 't tree
  val iter : ('t tree -> unit) -> 't tree -> unit
  val binders : 't tree -> id list
  val rename : (id -> id) -> 't tree -> 't tree
  val substitute : id -> 't tree -> 't tree -> 't tree
  val replace : (id * 't tree) list -> 't tree -> 't tree
  val operands : 't tree -> (('t, 't grammar) demand * 't tree) list
  val mentions : id list -> 't tree -> bool
  val align : (id * Ground.t tree) list -> Ground.t grammar aligned
  val measure : Length.known -> Ground.t tree -> Length.t option
  val line_up : named:(id -> bool) -> Length.known -> Ground.t tree -> Ground.t tree
  val unnamed : Ground.t tree -> Ground.t tree

  val computed_domain
    :  vector:('t -> bool)
    -> 't tree
    -> ('t, 't grammar) computed_domain option

  val integer_arithmetic : Ground.t tree -> bool
  val orders_enums : Ground.t tree -> bool
  val called : id list -> Ground.t tree -> id option
  val orders_text : Ground.t tree -> bool
end

module Traversal (Grammar : GRAMMAR) = struct
  type 't tree = ('t, 't Grammar.t) expression

  let ill_typed (typ : Ground.t) (node : (Ground.t, Ground.t Grammar.t) form) =
    match node with
    | Embedded term ->
      if Ground.rows typ <> None && List.exists (( <> ) Rows.Kept) (Grammar.rows term)
      then Some "a term that gives a column keeps the rows it was given"
      else Grammar.violation typ term
    | _ -> violation typ node
  ;;

  let build (type t) (phase : t phase) span (typ : t) (node : (t, t Grammar.t) form)
    : t tree
    =
    (match phase with
     | Unsolved -> ()
     | Solved ->
       Option.iter
         (fun rule ->
            invalid_arg
              (Printf.sprintf "Ill-typed Core at %s: %s" (Ground.display typ) rule))
         (ill_typed typ node));
    { node; typ; span; phase }
  ;;

  let draft span typ node = build Unsolved span typ node
  let solved span typ node = build Solved span typ node

  let remake ?span ?typ e node =
    build
      e.phase
      (Option.value span ~default:e.span)
      (Option.value typ ~default:e.typ)
      node
  ;;

  let retype typ e = remake ~typ e e.node
  let respan span e = { e with span }
  let children_of (type t) (e : t tree) : t tree list = parts e.node

  let rec exists : 't. ('t tree -> bool) -> 't tree -> bool =
    fun f e ->
    f e
    ||
    match e.node with
    | Embedded g -> Grammar.exists (exists f) g
    | _ -> List.exists (exists f) (children_of e)
  ;;

  let effects (type t) (e : t tree) =
    let found = ref [] in
    ignore
      (exists
         (fun (e : t tree) ->
            (match e.node with
             | Embedded term -> found := List.rev_append (Grammar.effects term) !found
             | _ -> ());
            false)
         e);
    List.sort_uniq compare !found
  ;;

  let columns (type t) (e : t tree) =
    let found = ref [] in
    ignore
      (exists
         (fun (e : t tree) ->
            (match e.node with
             | Column n when not (List.mem n !found) -> found := n :: !found
             | _ -> ());
            false)
         e);
    List.rev !found
  ;;

  let rec is_column : type t. string -> t tree -> bool =
    fun name e ->
    match e.node with
    | Column column -> column = name
    | Nominal x -> is_column name x
    | _ -> false
  ;;

  let reads_rows (type t) (e : t tree) =
    exists
      (fun (e : t tree) ->
         match e.node with
         | Column _ | Count -> true
         | _ -> false)
      e
  ;;

  let reduces (type t) (e : t tree) =
    exists
      (fun (e : t tree) ->
         match e.node with
         | Reduce _ | Window _ | Count -> true
         | _ -> false)
      e
  ;;

  let rec inlined : type t. t tree -> t tree =
    fun e ->
    match e.node with
    | Use { instance = Some body; _ } -> inlined body
    | _ -> e
  ;;

  let map_arms f arms =
    List.map
      (fun { pattern; guard; body } ->
         { pattern; guard = Option.map f guard; body = f body })
      arms
  ;;

  let rec measure known (e : Ground.t tree) : Length.t option =
    let vector (x : Ground.t tree) = Ground.is_vector x.typ in
    let both f a b =
      match measure known a, measure known b with
      | Some a, Some b -> f a b
      | _ -> None
    in
    let same a b = if Length.equal a b then Some a else None in
    let without ids known =
      List.fold_left (fun known (id : id) -> Length.forget id.stamp known) known ids
    in
    let inside ids xs body =
      let given = List.map2 (fun (id : id) x -> id.stamp, x, measure known x) ids xs in
      let inner =
        List.fold_left
          (fun inner (stamp, _, found) ->
             match found with
             | Some found -> Length.add stamp found inner
             | None -> Length.forget stamp inner)
          known
          given
      in
      let hidden (stamp, x, found) =
        if found = None && vector x then Some stamp else None
      in
      let hidden = List.filter_map hidden given in
      Option.bind (measure inner body) (fun found ->
        if List.exists (Length.mentions found) hidden then None else Some found)
    in
    match e.node with
    | Constant (Int i | Number i) -> Some (Length.exactly (Integer.to_int i))
    | List xs -> Some (Length.exactly (List.length xs))
    | Variable id when id.stamp <> 0 ->
      (match Length.find known id.stamp with
       | None when vector e -> Some (Length.of_vector id.stamp)
       | found -> found)
    | Each ({ vectors; _ }, _) -> List.find_map (fun (_, x) -> measure known x) vectors
    | Builtin (Map_each, [ xs; _ ]) | Convert xs | Nominal xs | Require xs ->
      measure known xs
    | Let (id, value, body) -> inside [ id ] [ value ] body
    | Call { inline; _ } -> measure known inline
    | Invoke (_, Some { parameters; meaning }, xs) ->
      inside (List.map fst parameters) xs meaning
    | Apply ({ node = Lambda (ids, body); _ }, xs) when List.compare_lengths ids xs = 0 ->
      inside ids xs body
    | If (_, a, b) | Coalesce (a, b) -> both same a b
    | Match (_, { pattern; body; _ } :: arms) ->
      let arm pattern body =
        let ids = pattern_ids pattern in
        Option.bind
          (measure (without ids known) body)
          (fun found ->
             if List.exists (fun (id : id) -> Length.mentions found id.stamp) ids
             then None
             else Some found)
      in
      List.fold_left
        (fun found (other : _ branch) ->
           match found, arm other.pattern other.body with
           | Some a, Some b -> same a b
           | _ -> None)
        (arm pattern body)
        arms
    | Sequence (first, last) -> both Length.between first last
    | Slice (xs, first, last) ->
      let edge otherwise = Option.fold ~none:otherwise ~some:(measure known) in
      (match edge (Some (Length.exactly 1)) first, edge (measure known xs) last with
       | Some first, Some last -> Length.between first last
       | _ -> None)
    | Binary (Add, a, b) when Ground.scalar e.typ = Int ->
      both (fun a b -> Some (Length.sum a b)) a b
    | Binary (Sub, a, b) when Ground.scalar e.typ = Int ->
      both (fun a b -> Some (Length.difference a b)) a b
    | Builtin (Accumulate, [ xs; first; { node = Lambda ([ total; item ], body); _ } ]) ->
      let step =
        match body.node with
        | Binary (Add, { node = Variable v; _ }, step) when v.stamp = total.stamp ->
          measure (without [ total; item ] known) step
        | _ -> None
      in
      (match Option.bind step Length.number with
       | Some n when not (vector e) ->
         both (fun first xs -> Some (Length.sum first (Length.times n xs))) first xs
       | _ -> None)
    | _ -> None
  ;;

  let agreement known vectors =
    match List.map (fun (_, x) -> measure known x) vectors with
    | [] | [ _ ] -> Equal_lengths
    | Some first :: rest
      when List.for_all (Option.fold ~none:false ~some:(Length.equal first)) rest ->
      Equal_lengths
    | _ -> Unproved_lengths
  ;;

  let align vectors = { vectors; lengths = agreement Length.nothing vectors }

  let realign aligned vectors =
    if List.for_all2 (fun (_, x) (_, y) -> x == y) aligned.vectors vectors
    then { aligned with vectors }
    else align vectors
  ;;

  let map_form (type t) (f : t tree -> t tree) (e : t tree) : (t, t Grammar.t) form =
    let bound = List.map (fun (id, x) -> id, f x) in
    match e.node with
    | (Constant _ | Absent | Absolute_path _ | Variable _ | Column _ | Count | Embedded _)
      as node -> node
    | Builtin (r, xs) -> Builtin (r, List.map f xs)
    | Invoke (g, definition, xs) -> Invoke (g, definition, List.map f xs)
    | Reduce (r, d, x) -> Reduce (r, d, f x)
    | Rowwise { values; body } -> Rowwise { values = List.map f values; body = f body }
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
    | Nominal x -> Nominal (f x)
    | Lift (values, body) -> Lift (bound values, f body)
    | Each (aligned, body) -> Each (realign aligned (bound aligned.vectors), f body)
    | If (a, b, c) -> If (f a, f b, f c)
    | Coalesce (a, b) -> Coalesce (f a, f b)
    | Require x -> Require (f x)
    | Match (x, arms) -> Match (f x, map_arms f arms)
    | Lambda (ids, body) -> Lambda (ids, f body)
    | Apply (g, xs) -> Apply (f g, List.map f xs)
    | Call c -> Call { c with args = List.map f c.args; inline = f c.inline }
    | Use u ->
      Use { u with given = List.map f u.given; instance = Option.map f u.instance }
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
             | Fixed _ as p -> p)
           pieces)
  ;;

  let map f e =
    let changed = ref false in
    let visit x =
      let y = f x in
      if y != x then changed := true;
      y
    in
    let node = map_form visit e in
    if !changed then remake e node else e
  ;;

  let children e =
    let found = ref [] in
    ignore
      (map_form
         (fun x ->
            found := x :: !found;
            x)
         e);
    List.rev !found
  ;;

  let rec rewrite : 't. ('t tree -> 't tree) -> 't tree -> 't tree =
    fun f e ->
    let e = map (rewrite f) (f e) in
    match e.node with
    | Embedded g -> remake e (Embedded (Grammar.map (rewrite f) g))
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

  let binders (type t) (e : t tree) =
    let found = ref [] in
    iter
      (fun (x : t tree) ->
         let bound =
           match x.node with
           | Lift (bound, _) -> List.map fst bound
           | Each ({ vectors; _ }, _) -> List.map fst vectors
           | Let (id, _, _) -> [ id ]
           | Lambda (ids, _) -> ids
           | Match (_, arms) ->
             List.concat_map (fun (a : _ branch) -> pattern_ids a.pattern) arms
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

  let rename (type t) f (e : t tree) =
    let rec pattern = function
      | (Wildcard | Equals _ | Missing | Level _ | Between _) as p -> p
      | Bind i -> Bind (f i)
      | Named (i, p) -> Named (f i, pattern p)
      | Present p -> Present (pattern p)
      | Unwrapped p -> Unwrapped (pattern p)
      | Fields fields -> Fields (List.map (fun (n, i) -> n, f i) fields)
      | Tag (t, ps) -> Tag (t, List.map pattern ps)
      | Elements ps -> Elements (List.map pattern ps)
      | Either ps -> Either (List.map pattern ps)
    in
    let bound values = List.map (fun (i, x) -> f i, x) values in
    rewrite
      (fun (e : t tree) ->
         let node : (t, t Grammar.t) form =
           match e.node with
           | Variable v -> Variable (f v)
           | Lift (b, body) -> Lift (bound b, body)
           | Each (b, body) -> Each (realign b (bound b.vectors), body)
           | Let (i, v, body) -> Let (f i, v, body)
           | Lambda (ids, body) -> Lambda (List.map f ids, body)
           | Match (s, arms) ->
             Match
               ( s
               , List.map
                   (fun (a : _ branch) -> { a with pattern = pattern a.pattern })
                   arms )
           | node -> node
         in
         remake e node)
      e
  ;;

  let rec substitute : 't. id -> 't tree -> 't tree -> 't tree =
    fun id value e ->
    match e.node with
    | Variable v when v.stamp = id.stamp -> remake e value.node
    | Embedded g -> remake e (Embedded (Grammar.map (substitute id value) g))
    | _ -> map (substitute id value) e
  ;;

  let rec replace : 't. (id * 't tree) list -> 't tree -> 't tree =
    fun bindings e ->
    match e.node with
    | Variable v ->
      (match List.find_opt (fun ((id : id), _) -> id.stamp = v.stamp) bindings with
       | Some (_, value) -> value
       | None -> e)
    | Embedded g -> remake e (Embedded (Grammar.map (replace bindings) g))
    | _ -> map (replace bindings) e
  ;;

  let rec doing (body : Ground.t tree) =
    match body.node with
    | Binary (op, _, _) -> Syntax.binary_verb op
    | Lift (_, body) | Let (_, _, body) -> doing body
    | _ -> "combine"
  ;;

  module Visited = Hashtbl.Make (struct
      type t = Ground.t tree

      let equal = ( == )
      let hash (e : t) = Hashtbl.hash e.span
    end)

  let line_up ~named known e =
    let visited = Visited.create 16 in
    let rec line_up known (e : Ground.t tree) =
      match Visited.find_opt visited e with
      | Some lined -> lined
      | None ->
        let lined = line_up_node known e in
        Visited.add visited e lined;
        lined
    and line_up_node known e =
      match e.node with
      | Let (id, value, body) ->
        let value = line_up known value in
        let known =
          Option.fold (measure known value) ~none:known ~some:(fun found ->
            Length.add id.stamp found known)
        in
        remake e (Let (id, value, line_up known body))
      | Each ({ vectors; _ }, body) ->
        let vectors = List.map (fun (id, x) -> id, line_up known x) vectors in
        Diagnostic.same_length
          e.span
          ~doing:(doing body)
          (List.filter_map
             (fun (_, (x : Ground.t tree)) ->
                let name =
                  match x.node with
                  | Variable id when named id -> Some id.name
                  | _ -> None
                in
                Option.map
                  (fun length : Diagnostic.operand -> { name; length; at = x.span })
                  (Option.bind (measure known x) Length.number))
             vectors);
        remake
          e
          (Each ({ vectors; lengths = agreement known vectors }, line_up known body))
      | Embedded g -> remake e (Embedded (Grammar.map (line_up known) g))
      | _ -> map (line_up known) e
    in
    line_up known e
  ;;

  let operands (type t) (e : t tree) : ((t, t Grammar.t) demand * t tree) list =
    let all demand = List.map (fun x -> demand, x) in
    match e.node with
    | If (c, a, b) -> [ Same_rows, c; Selected [ c, Holds ], a; Selected [ c, Fails ], b ]
    | Coalesce (a, b) -> [ Same_rows, a; Selected [ a, Is_missing ], b ]
    | Binary (And, a, b) -> [ Same_rows, a; Selected [ a, Not_false ], b ]
    | Binary (Or, a, b) -> [ Same_rows, a; Selected [ a, Not_true ], b ]
    | Lift (bound, body) ->
      let values = List.map snd bound in
      all Same_rows values @ [ Selected (List.map (fun x -> x, Is_present) values), body ]
    | Match (subject, arms) ->
      let arm i (a : _ branch) = all (Matched i) (Option.to_list a.guard @ [ a.body ]) in
      (Same_rows, subject) :: List.concat (List.mapi arm arms)
    | Reduce _ | Window _ -> all Whole_group (children_of e)
    | Rowwise { values; _ } -> all Same_rows values
    | _ -> all Same_rows (children_of e)
  ;;

  let mentions (type t) ids (e : t tree) =
    exists
      (fun (e : t tree) ->
         match e.node with
         | Variable v -> List.exists (fun (id : id) -> id.stamp = v.stamp) ids
         | _ -> false)
      e
  ;;

  let rec unnamed (e : Ground.t tree) =
    match e.node with
    | Let (id, value, body) -> substitute id value (unnamed body)
    | _ -> e
  ;;

  let rec computed_domain
    : type t. vector:(t -> bool) -> t tree -> (t, t Grammar.t) computed_domain option
    =
    fun ~vector e ->
    match (inlined e).node with
    | Sequence (first, last) -> Some (Domain_range (first, last))
    | List items -> Some (Domain_items items)
    | Let (id, value, body) -> computed_domain ~vector (substitute id value body)
    | (Convert values | Nominal values) when vector values.typ ->
      computed_domain ~vector values
    | Each
        ( { vectors = [ (id, values) ]; _ }
        , { node = Convert { node = Variable item; _ }; _ } )
      when id = item -> computed_domain ~vector values
    | _ -> None
  ;;

  let rec integer_arithmetic (e : Ground.t tree) =
    exists
      (fun (e : Ground.t tree) ->
         match e.node with
         | Binary ((Add | Sub | Mul), _, _) -> Ground.scalar e.typ = Int
         | Call { inline; _ } -> integer_arithmetic inline
         | Rowwise { body; _ } -> integer_arithmetic body
         | _ -> false)
      e
  ;;

  let rec orders_enums (e : Ground.t tree) =
    let ranked (x : Ground.t tree) = Option.is_some (Ground.levels x.typ) in
    exists
      (fun (e : Ground.t tree) ->
         match e.node with
         | Binary ((Less | Less_equal | Greater | Greater_equal), x, _)
         | Reduce (Fold (Least | Greatest), _, x)
         | Builtin (Sorted, [ x ])
         | Window (Ranking { input = x; _ }, _) -> ranked x
         | Call { inline; _ } -> orders_enums inline
         | Rowwise { body; _ } -> orders_enums body
         | _ -> false)
      e
  ;;

  let called ids (body : Ground.t tree) =
    match body.node with
    | Call { helper; args; _ }
      when List.length ids = List.length args
           && List.for_all2
                (fun (id : id) (arg : Ground.t tree) ->
                   match arg.node with
                   | Variable v -> v.stamp = id.stamp
                   | _ -> false)
                ids
                args -> Some helper
    | _ -> None
  ;;

  let rec orders_text e =
    exists
      (fun (e : Ground.t tree) ->
         match e.node with
         | Rowwise { body; _ } -> orders_text body
         | Binary ((Less | Less_equal | Greater | Greater_equal), x, _)
         | Reduce (Fold (Least | Greatest), _, x) ->
           Ground.scalar x.typ = String && Ground.levels x.typ = None
         | Match (_, arms) ->
           List.exists (fun (arm : _ branch) -> bounds_text arm.pattern) arms
         | _ -> false)
      e
  ;;
end
