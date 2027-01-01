type column =
  { name : string
  ; typ : Ground.t
  ; cells : string option array
  }

type ordering =
  | Unordered
  | Ordered of (string * Program.direction) list

type t =
  { columns : column list
  ; offset : int
  ; total : int
  ; ordering : ordering
  ; width : int
  }

type part =
  | Plain
  | Heading
  | Types
  | Missing
  | Index
  | Note

val of_arrow
  :  ?columns:string list
  -> Arrow_result.t
  -> ordering:ordering
  -> offset:int
  -> limit:int
  -> (string * Ground.t) list
  -> t

val lines : ?limit:int -> digits:int -> t -> (part * string) list list
val plain : digits:int -> t -> string list
val nested : Ground.t -> bool
val literal : Ground.t -> Arrow_result.value -> string
val format_cell : digits:int -> Ground.t -> string option -> string option
val summary : t -> string
