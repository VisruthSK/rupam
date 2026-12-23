module Stamps : Map.S with type key = int

type parameter =
  { name : string
  ; id : TransformIR.id
  }

type helper =
  { id : TransformIR.id
  ; parameters : parameter list
  ; scheme : Types.scheme
  ; body : TransformIR.expr
  ; requirements : Requirement.t list
  ; requires : (TransformIR.id * Interval.t) list
  ; constants : (TransformIR.id * Prelude.row) list
  ; obligations : Fact.obligation list
  ; empty : Types.presence_var
  ; shared : bool
  }

(* The result of a reduction that library.rp defines: [present] when one present
   value is enough for it to have one. *)
type defined =
  { base : Types.base
  ; present : bool
  }

type template =
  { params : string list
  ; tables : string list
  ; body : Syntax.expr
  ; closure : env
  }

and binding =
  | Value of
      { id : TransformIR.id
      ; scheme : Types.scheme
      }
  | Table_value of
      { id : TransformIR.id
      ; table : TransformIR.table
      }
  | Helper of helper
  | Table_function of template
  | Constructor of
      { scheme : Types.scheme
      ; arity : int
      }
  | Inline of TransformIR.expr
  | Contract of Contract.t
  | Module of string

and env =
  { names : (string * binding) list
  ; library : (string * helper) list
  ; defined : (string * defined) list
  ; inputs : inputs
  ; types : (string * Types.scheme) list
  ; refined : (string * Interval.t) list
  ; aliases : (string * (string list * Syntax.annotation)) list
  ; known : Interval.t Stamps.t
  ; constants : TransformIR.constant Stamps.t
  ; variants : (string * (string * Types.scheme) list) list
  ; missing : TransformIR.policy option
  ; group_missing : TransformIR.policy option
  ; directory : string
  ; strict : bool
  ; supply : int ref
  ; elaborated : int ref
  ; binding : string option
  ; pending_rev : TransformIR.item list
  }

and inputs =
  { columns : string -> Input.column list
  ; digest : string -> string
  ; contract : string -> Contract.t
  ; absent : string -> string list option
  ; levels : env -> TransformIR.table -> string -> string list
  }

(** Rejects a pivot whose columns depend on data that has not been read. *)
val undiscovered : env -> TransformIR.table -> string -> string list

val offline : inputs

val empty
  :  ?inputs:inputs
  -> library:(string * helper) list
  -> defined:(string * defined) list
  -> directory:string
  -> strict:bool
  -> unit
  -> env

val fresh_id : env -> string -> TransformIR.id
val fail : Diagnostic.span -> Diagnostic.code -> string -> 'a
val bind : env -> string -> binding -> env
val lookup : env -> string -> binding option
val helper : env -> TransformIR.id -> helper option
val constant_role : helper -> parameter -> Prelude.row option
val signature : helper -> string
val parameter_types : helper -> Types.t list
val bindings : env -> (string * binding * string) list
val describe : binding -> string option
val origin : env -> TransformIR.table -> string
