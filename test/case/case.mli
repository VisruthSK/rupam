type status =
  | Active
  | Pending
  | Dialect of Rupam.Target.t list

type section = private
  { chapter : string
  ; heading : string option
  }

type t =
  { id : string
  ; status : status
  ; title : string
  ; section : section
  ; program : string
  ; expected : string
  }

val of_document : file:string -> Toml.Types.table -> t
val load : string -> t
val all : string -> t list
val number : t -> int
