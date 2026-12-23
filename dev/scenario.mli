type t =
  | First_result
  | Viewer_sort
  | Script

val all : (string * t) list
val run : t -> target:Rupam.Target.t -> string -> unit
val work : target:Rupam.Target.t -> data:string -> scaled:string -> Yojson.Safe.t
