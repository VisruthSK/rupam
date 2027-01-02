module Stamps : module type of Map.Make (Int)

type pack_columns =
  | Any_columns
  | Named_columns

type pack =
  { name : string
  ; columns : pack_columns
  }

type parameter =
  { name : string
  ; id : Draft.id
  }

type helper =
  { id : Draft.id
  ; parameters : parameter list
  ; scheme : Types.scheme
  ; body : Draft.expr
  ; requirements : Requirement.t list
  ; requires : (Draft.id * Interval.t) list
  ; constants : (Draft.id * Prelude.row) list
  ; obligations : Types.t Fact.obligation list
  ; empty : Types.presence_var
  ; shared : bool
  }

type defined =
  { base : Types.base
  ; of_one_value : bool
  ; counts_truth : bool
  }

type template =
  { params : string list
  ; pack : pack option
  ; keys : string list
  ; tables : string list
  ; gives_table : bool
  ; body : Syntax.expr
  ; closure : env
  }

and binding =
  | Value of
      { id : Draft.id
      ; scheme : Types.scheme
      }
  | Table_value of
      { id : Draft.id
      ; table : Draft.table
      }
  | Helper of helper
  | Table_function of template
  | Constructor of
      { scheme : Types.scheme
      ; arity : int
      }
  | Shared_constructor of string list
  | Wrapper of Types.newtype
  | Inline of
      { value : Draft.expr
      ; rows : Rows.t
      }
  | Contract of Contract.t
  | Module of string

and env =
  { names : (string * binding) list
  ; library : (string * binding) list
  ; defined : (string * defined) list
  ; inputs : inputs
  ; types : (string * Types.scheme) list
  ; refined : (string * Interval.t) list
  ; aliases : (string * (string list * Syntax.annotation)) list
  ; known : Interval.t Stamps.t
  ; constants : Constant.known
  ; variants : (string * (string * Types.scheme) list) list
  ; missing : Draft.policy option
  ; group_missing : Draft.policy option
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
  -> library:(string * binding) list
  -> defined:(string * defined) list
  -> directory:string
  -> strict:bool
  -> unit
  -> env

val alias : string -> string
val unaliased : string -> string
val fresh_id : env -> string -> Draft.id
val fail : Diagnostic.span -> Diagnostic.code -> string -> 'a
val bind : env -> string -> binding -> env
val lookup : env -> string -> binding option
val helper : env -> Draft.id -> helper option
val evaluate : env -> Draft.expr -> Constant.outcome
val constant_role : helper -> parameter -> Prelude.row option
val signature : helper -> string
val library_helper : env -> string -> helper option
val parameter_types : helper -> Types.t list
val bindings : env -> (string * binding * string) list
val describe : binding -> string option
val origin : env -> ('t, 'e) Draft.relation -> string
