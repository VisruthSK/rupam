type stage =
  | Check_width
  | Check_bindings
  | Results

val stages : (string * stage) list
val repeat : stage -> arrow:string option -> unit
val run : quota:float -> arrow:string option -> Yojson.Safe.t
