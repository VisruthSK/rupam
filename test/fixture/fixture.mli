type status =
  | Active
  | Pending
  | Dialect of Rupam.Target.t list

type outcome =
  { typ : string option
  ; value : string option
  ; diagnostic : string option
  ; message : string option
  ; refinements : string option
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
val evaluate : string -> outcome
val on_session : Rupam_native.Session.t -> string -> outcome
val on_script : Rupam.Target.t -> string -> outcome
val on_target : Rupam.Target.t -> t -> result
val on_targets : Rupam.Target.t -> t list -> (t * result) list
val check : ?session:Rupam_native.Session.t -> t -> result
val cell : Rupam_native.Arrow_result.value -> string
val rows : Rupam_native.Session.t -> string -> string list * string list list
val capture : directory:string -> id:string -> string -> outcome
