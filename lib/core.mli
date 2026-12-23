type id =
  { name : string
  ; stamp : int
  }

type shape =
  | Scalar
  | Columnar

type policy =
  | Skip
  | Keep
  | Fail

type decision =
  | Decided of policy
  | Pending of int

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

type format =
  | Number_format of string
  | Date_picture of Date_format.t

type direction =
  | Ascending
  | Descending

type ties =
  | Average_ties
  | Min_ties
  | Max_ties
  | Dense_ties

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

type 'g computed_domain =
  | Domain_range of 'g expression * 'g expression
  | Domain_items of 'g expression list

val direction_name : direction -> string
val policy_name : policy -> string
val policies : (string * policy) list
val decided : decision -> policy
val shape : 'g expression -> shape
val constant_text : constant -> string
val sexp_of_id : id -> Sexplib0.Sexp.t
val sexp_of_policy : policy -> Sexplib0.Sexp.t
val sexp_of_direction : direction -> Sexplib0.Sexp.t
val sexp_of_expression : ('g -> Sexplib0.Sexp.t) -> 'g expression -> Sexplib0.Sexp.t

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

module Traversal (Grammar : GRAMMAR) : TRAVERSAL with type grammar := Grammar.t
