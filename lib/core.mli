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

type 't decision =
  | Decided of policy
  | Pending : int -> Types.t decision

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

type agreement =
  | Equal_lengths
  | Unproved_lengths (** A session compares them when the loop runs. *)

type _ phase =
  | Unsolved : Types.t phase
  | Solved : Ground.t phase

type ('t, 'g) expression = private
  { node : ('t, 'g) form
  ; typ : 't
  ; span : Syntax.span
  ; phase : 't phase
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

(** Vectors that a loop reads side by side. Only {!TRAVERSAL.align} and
    {!TRAVERSAL.line_up} say that their lengths are equal. *)
and 'g aligned = private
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

val direction_name : direction -> string
val pattern_ids : pattern -> id list
val policy_name : policy -> string
val policies : (string * policy) list
val decided : Ground.t decision -> policy
val constant_text : constant -> string
val row_value : string
val sexp_of_id : id -> Sexplib0.Sexp.t
val sexp_of_policy : policy -> Sexplib0.Sexp.t
val sexp_of_direction : direction -> Sexplib0.Sexp.t

val sexp_of_expression
  :  ('t -> Sexplib0.Sexp.t)
  -> ('g -> Sexplib0.Sexp.t)
  -> ('t, 'g) expression
  -> Sexplib0.Sexp.t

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

  (** The length of a vector, or the value of an [Int], when it depends on no data but
      the lengths of vectors. *)
  val measure : Length.known -> Ground.t tree -> Length.t option

  (** Proves again which vectors have equal lengths, now that every name is bound. Fails
      for lengths that are known to differ. *)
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

module Traversal (Grammar : GRAMMAR) : TRAVERSAL with type 't grammar := 't Grammar.t
