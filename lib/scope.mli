type parameter =
  { name : string
  ; id : TransformIR.id
  }

type requirement_kind =
  | Policy
  | Order
  | Group

type requirement =
  { stamp : int
  ; kind : requirement_kind
  ; reduced : Types.t
  ; depends : TransformIR.id list
  ; origin : Syntax.span
  ; reduction : Prelude.reduction
  ; via : (string * Syntax.span) option
  }

type helper =
  { id : TransformIR.id
  ; parameters : parameter list
  ; scheme : Types.scheme
  ; body : TransformIR.expr
  ; requirements : requirement list
  ; empty : Types.presence_var
  ; shared : bool
  }

type template =
  { params : string list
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
  ; inputs : inputs
  ; types : (string * Types.scheme) list
  ; variants : (string * (string * Types.scheme) list) list
  ; missing : TransformIR.policy option
  ; group_missing : TransformIR.policy option
  ; directory : string
  ; strict : bool
  ; supply : int ref
  ; elaborated : int ref
  }

and inputs =
  { columns : string -> Input.column list
  ; digest : string -> string
  ; contract : string -> Contract.t
  }

val offline : inputs
val empty : ?inputs:inputs -> directory:string -> strict:bool -> unit -> env
val fresh_id : env -> string -> TransformIR.id
val fail : Diagnostic.span -> Diagnostic.code -> string -> 'a
val bind : env -> string -> binding -> env
val lookup : env -> string -> binding option
val helper : env -> TransformIR.id -> helper option
val signature : helper -> string
val parameter_types : helper -> Types.t list
val bindings : env -> (string * binding * string) list
val table_parameters : template -> string list
val describe : binding -> string option
val origin : env -> TransformIR.table -> string
