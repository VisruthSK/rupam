type status =
  | Active
  | Pending
  | Dialect of Rupam.Target.t list

type section = private
  { chapter : string
  ; heading : string option
  }

type description =
  { title : string
  ; section : section
  ; program : string
  ; expected : string
  }

type t =
  { id : string
  ; status : status
  ; reason : string option
  ; description : description option
  }

val of_document : file:string -> Toml.Types.table -> t
val load : string -> t
val all : string -> t list
val cell : string -> string
