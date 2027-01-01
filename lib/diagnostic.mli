type span = Lexing.position * Lexing.position

type code =
  | Syntax_error
  | Incomplete_input
  | Bad_interpolation
  | Unknown_name
  | Ambiguous_name
  | Unknown_column
  | Unknown_table
  | Unknown_constructor
  | Unknown_type
  | Unknown_module
  | Unknown_setting
  | Unknown_option
  | Type_mismatch
  | Infinite_type
  | Wrong_arguments
  | Needs_constant
  | Not_a_function
  | Not_a_value
  | Not_a_table
  | Optional_condition
  | Invalid_policy
  | Refinement_required
  | Missing_policy_required
  | Missing_under_error
  | Parse_failure
  | Assertion_failed
  | Conversion_range
  | Empty_rows
  | Int_range
  | Arithmetic_overflow
  | Row_domain_mismatch
  | Length_mismatch
  | Shape_conflict
  | Column_required
  | Scalar_required
  | Duplicate_name
  | Invalid_selector
  | Unordered_slice
  | Not_a_key
  | Group_missing_without_by
  | Nonexhaustive_match
  | Pattern_bindings
  | Join_keys
  | Join_collision
  | Join_relationship
  | Pivot_shape
  | Duplicate_pivot_cell
  | Restricted_output
  | Unsupported_feature
  | Dialect_capability
  | Unreadable_input
  | Unsaved_analysis
  | Unsupported_column_type
  | Contract_failure
  | Validation_failed
  | Invalid_config
  | Missing_target
  | Stale_lock
  | Pending_schema
  | Host_failure
  | R_range
  | Internal_error

val all : code list

type t =
  { code : code
  ; span : span option
  ; message : string
  ; related : (span * string) list
  }

exception Error of t

val fail : ?span:span -> ?related:(span * string) list -> code -> string -> 'a
val needs_constant : span -> what:string -> written:string -> 'a

type operand =
  { name : string option
  ; length : int
  ; at : span
  }

(** Fails when the vectors do not all have the same number of items. *)
val same_length : span -> doing:string -> operand list -> unit

val of_exn : exn -> t
val locate : span -> (unit -> 'a) -> 'a
val name : code -> string
val of_name : string -> code option
val explanation : code -> string
val location : t -> string
val render : t -> string
