type status = Rupam_case.Case.status =
  | Active
  | Pending
  | Dialect of Rupam.Target.t list

type outcome =
  { typ : string option
  ; value : string option
  ; diagnostic : string option
  ; message : string option
  ; refinements : string option
  ; validations : string option
  }

type t =
  { id : string
  ; status : status
  ; source : string option
  ; expect : outcome
  }

type result =
  | Passed
  | Failed of string list
  | Unspecified

val all : string -> t list
val consistent : Rupam.Program.item list -> unit
val evaluate : ?root:string -> string -> outcome
val on_session : Rupam_native.Session.t -> string -> outcome
val on_script : ?root:string -> Rupam.Target.t -> string -> outcome
val on_target : Rupam.Target.t -> t -> result
val on_targets : Rupam.Target.t -> t list -> (t * result) list
val emit : directory:string -> Rupam.Target.t -> t -> unit
val on_recorded : directory:string -> Rupam.Target.t -> t -> result
val check : ?session:Rupam_native.Session.t -> t -> result
val cell : Rupam.Ground.t -> Rupam_native.Arrow_result.value -> string
val capture : directory:string -> id:string -> string -> outcome

(** Reads inputs as the tools do, and finds a pivot's columns on the reference. *)
val inputs : Rupam.Scope.inputs
