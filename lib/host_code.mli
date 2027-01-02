type name =
  { from : string option
  ; name : string
  }

type operator =
  | Greater
  | Greater_equal
  | Less
  | Subtract

type t =
  | Argument of int
  | Matching of matching
  | Chosen of choice
  | Text of string
  | Whole of int
  | Truth of bool
  | Name of name
  | Call of name * argument list
  | Method of t * string * argument list
  | Attribute of t * string
  | Operation of operator * t * t
  | Applied of string * t * t

and argument =
  | Positional of t
  | Named of string * t

and matching =
  { argument : int
  ; before : string
  ; after : string
  ; refusal : string
  }

and choice =
  { by : int
  ; called : string
  ; cases : (string * t) list
  }

val arg : int -> t
val name : from:string -> string -> t
val call : ?from:string -> string -> t list -> t
val call_with : ?from:string -> string -> argument list -> t
val meth : t -> string -> t list -> t
val within : string -> t -> t option
val holes : t -> int list
val regex : matching -> string -> string
