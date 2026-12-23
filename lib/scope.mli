module Stamps : Map.S with type key = int

type parameter =
  { name : string
  ; id : Program.id
  }

type helper =
  { id : Program.id
  ; parameters : parameter list
  ; scheme : Types.scheme
  ; body : Program.expr
  ; requirements : Requirement.t list
  ; requires : (Program.id * Interval.t) list
  ; constants : (Program.id * Prelude.row) list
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
      { id : Program.id
      ; scheme : Types.scheme
      }
  | Table_value of
      { id : Program.id
      ; table : Program.table
      }
  | Helper of helper
  | Table_function of template
  | Constructor of
      { scheme : Types.scheme
      ; arity : int
      }
  | Inline of Program.expr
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
  ; constants : Program.constant Stamps.t
  ; variants : (string * (string * Types.scheme) list) list
  ; missing : Program.policy option
  ; group_missing : Program.policy option
  ; directory : string
  ; strict : bool
  ; supply : int ref
  ; elaborated : int ref
  ; binding : string option
  ; pending_rev : Program.item list
  }

and inputs =
  { columns : string -> Input.column list
  ; digest : string -> string
  ; contract : string -> Contract.t
  ; absent : string -> string list option
  ; levels : env -> Program.table -> string -> string list
  }

(** Rejects a pivot whose columns depend on data that has not been read. *)
val undiscovered : env -> Program.table -> string -> string list

val offline : inputs

val empty
  :  ?inputs:inputs
  -> library:(string * helper) list
  -> defined:(string * defined) list
  -> directory:string
  -> strict:bool
  -> unit
  -> env

val fresh_id : env -> string -> Program.id
val fail : Diagnostic.span -> Diagnostic.code -> string -> 'a
val bind : env -> string -> binding -> env
val lookup : env -> string -> binding option
val helper : env -> Program.id -> helper option
val constant_role : helper -> parameter -> Prelude.row option
val signature : helper -> string
val parameter_types : helper -> Types.t list
val bindings : env -> (string * binding * string) list
val describe : binding -> string option
val origin : env -> Program.table -> string
