type part =
  | Tables
  | Operations
  | Programs
  | Errors

type standing =
  | Passing
  | Pending
  | Failing

type item = private
  { part : part
  ; name : string
  ; cases : (Case.t * Case.description) list
  }

val chapter : string
val parts : part list
val heading : part -> string
val suite : Case.t list -> item list
val standing : failed:(string -> bool) -> item -> standing
val count : failed:(string -> bool) -> standing -> item list -> int
