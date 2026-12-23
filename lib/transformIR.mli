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

type column_id

type join_kind =
  | Inner
  | Left
  | Right
  | Full
  | Semi
  | Anti

type combination =
  | Difference
  | Sum

type relationship =
  | One_to_one
  | Many_to_one
  | One_to_many
  | Many_to_many

(** One condition of [validate], as written, and what its failures lead to. *)
type check =
  { condition : string
  ; policy : policy
  ; warn_above : float option
  ; stop_above : float option
  }
[@@deriving sexp_of]

type ties =
  | Average_ties
  | Min_ties
  | Max_ties
  | Dense_ties
[@@deriving sexp_of]

type expr =
  { node : node
  ; typ : Types.t
  ; span : Syntax.span
  }

and node =
  | Constant of constant
  | Absent
  | Variable of id
  | Column of string
  | Builtin of Prelude.row * expr list
  | Absolute_path of string
  | Reduce of Prelude.reduction * decision * expr
  | Window of window * (expr * direction) list
  | Count
  | Unary of Syntax.unary * expr
  | Binary of Syntax.binary * expr * expr
  | Convert of expr
  | Lift of (id * expr) list * expr
  | Each of (id * expr) list * expr
  | If of expr * expr * expr
  | Coalesce of expr * expr
  | Require of expr
  | Guarded of expr * expr
  | Match of expr * arm list
  | Lambda of id list * expr
  | Apply of expr * expr list
  | Call of call
  | Construct of string * expr list
  | Let of id * expr * expr
  | Tuple of expr list
  | List of expr list
  | Record of (string * expr) list
  | Field of expr * string
  | Member of expr * expr
  | Sequence of expr * expr
  | Element of expr * expr option
  | Slice of expr * expr option * expr option
  | Foreign of string * string * expr list
  | Text of piece list
  | Table of table
  | Lookup of table

and window =
  | Shift of
      { positions : int
      ; input : expr
      ; default : expr option
      }
  | Position
  | Rank
  | Ranking of
      { ties : ties
      ; input : expr
      ; decision : decision
      }
  | Running of
      { average : bool
      ; input : expr
      ; decision : decision
      }

and call =
  { helper : id
  ; args : expr list
  ; body : expr option
  ; inline : expr option
  }

and arm =
  { pattern : pattern
  ; guard : expr option
  ; body : expr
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

and piece =
  | Fixed of string
  | Shown of expr * format option

and table =
  { source : source
  ; stages_rev : stage list
  ; schema : (string * Types.t) list
  ; rest : Types.base option
  ; keys : string list list
  ; order : order option
  ; restricted : string list
  ; refinements : (string * Interval.t) list
  ; relations : (string * combination * string * Interval.t) list
  }

and order =
  { sorted : (column_id * direction) list
  ; whole : bool
  ; total : bool
  }

and source =
  | Read of file
  | Load of
      { contract : Contract.t
      ; table : Contract.table
      ; file : file
      }
  | Bound of id
  | Join of join
  | Bind_rows of table list
  | Rows of literal_column list

and domain =
  | Observed of string list
  | Supplied of
      { name : string
      ; holds : Types.t
      ; values : expr
      }

and grid =
  { among : string list
  ; within : string list
  ; domains : domain list
  ; present : bool
  }

and literal_column =
  { column : string
  ; holds : Types.t
  ; cells : expr list
  }

and file =
  { path : string
  ; location : string
  ; digest : string
  ; format : Input.format
  ; columns : (string * Types.t) list
  }

and join =
  { left : table
  ; right : table
  ; key : string
  ; kind : join_kind
  ; relationship : relationship option
  ; covered : bool
  }

and stage =
  { step : step
  ; at : Syntax.span
  }

(* What an absent pivot cell holds, and whether an observed cell can be missing. *)
and fill =
  { cell : expr
  ; beside_missing : bool
  }

and step =
  | Filter of expr
  | Mutate of
      { name : string
      ; value : expr
      ; by : string list
      }
  | Select of string list
  | Rename of (string * string) list
  | Summarize of
      { by : string list
      ; measures : (string * expr) list
      }
  | Arrange of (expr * direction) list
  | Take of int
  | Distinct of string list
  | Pivot_longer of
      { ids : string list
      ; columns : string list
      ; names_to : string
      ; values_to : string
      ; promotes : bool
      }
  | Pivot_wider of
      { ids : string list
      ; names_from : string
      ; values_from : string
      ; levels : string list
      ; fill : fill option
      ; discovered : bool
      }
  | Expand of grid
  | Complete of
      { grid : grid
      ; fill : (string * expr) list
      ; everywhere : bool
      }
  | Validate of (check * expr) list
  | Assert_key of string list
  | Assert_present of string list
  | Assert_total of string list
  | Assert_cutoff of
      { place : string
      ; count : int
      ; columns : string list
      }

type item =
  | Define of id * expr
  | Variant of string * (string * int) list
  | Show of expr
  | Write of expr * string

val direction_name : direction -> string
val join_name : join_kind -> string
val relationship_name : relationship -> string
val relationships : (string * relationship) list
val policy_name : policy -> string
val policies : (string * policy) list
val decided : decision -> policy
val shape : expr -> shape
val names : table -> string list
val grid_columns : grid -> string list
val grid_expressions : grid -> expr list
val stages : table -> stage list
val add_stage : Syntax.span -> step -> table -> table
val row : table -> Types.row
val exists : (expr -> bool) -> expr -> bool
val columns : expr -> string list
val reads_rows : expr -> bool
val reduces : expr -> bool
val inlined : expr -> expr

type computed_domain =
  | Domain_range of expr * expr
  | Domain_items of expr list

val computed_domain : expr -> computed_domain option
val sources : table -> string list
val files : table -> file list
val contracts : table -> string list
val loaded_by : table -> Contract.t list
val loaded : item list -> Contract.t list
val map : (expr -> expr) -> expr -> expr
val map_table : (expr -> expr) -> table -> table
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
val tabular : item list -> bool
val orders_text : item list -> bool
val inserts_structures : item list -> bool
val sexp_of_item : item -> Sexplib0.Sexp.t
val sexp_of_table : table -> Sexplib0.Sexp.t
val table_span : table -> Syntax.span

(** One column of a table, with each value once. *)
val distinct_values : table -> string -> table

val column_id : table -> string -> column_id option
val column_name : table -> column_id -> string
val constant_text : constant -> string
val project_order : table -> column_id list -> order option
val keep_order : table -> (column_id -> column_id option) -> order option
val unique : table -> string list -> bool
val sorted_by : table -> string list option

type totality =
  | Unordered
  | Total
  | Unproved of string list
  | Unprovable

val totality : ?by:string list -> table -> totality
