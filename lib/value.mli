(** The value of a scalar expression, and the primitives on it. The reference evaluator
    and the constants of the checker share these rules. *)

type 'other t =
  | Int of Integer.t
  | Float of float
  | Bool of bool
  | Text of string
  | Date of int
  | Time of int
  | Regex of Regex.t
  | Picture of Date_format.t
  | Duration of int
  | Period of int
  | Missing
  | Tuple of 'other t list
  | List of 'other t list
  | Record of (string * 'other t) list
  | Variant of string * 'other t list
  | Level of int * string
  | Wrapped of string * 'other t
  | Other of 'other

type failure =
  | Not_finite
  | Outside_int
  | Outside of Fact.domain
  | Outside_power
  | Zero_step
  | Unparsed of Prelude.parsed

exception Failed of failure

val constant : Core.constant -> 'other t
val written : other:('other -> string) -> (float -> string) -> 'other t -> string
val shown : other:('other -> string) -> 'other t -> string
val bare : 'other t -> 'other t
val integer : 'other t -> Integer.t
val number : 'other t -> float
val text : 'other t -> string
val truth : 'other t -> bool
val checked : (unit -> 'other t) -> 'other t
val compare_values : 'other t -> 'other t -> int
val equal_values : 'other t -> 'other t -> bool
val binary : Syntax.binary -> 'other t -> 'other t -> 'other t

val builtin
  :  call:('other t -> 'other t list -> 'other t)
  -> Prelude.row
  -> 'other t list
  -> 'other t
