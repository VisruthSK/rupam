type cells = (string * string list) list

(** How far each column of a program's result may be from the reference's, from the
    values that its reductions read. A column that is not listed is exact. *)
val limits
  :  table:(Generated.program -> cells option)
  -> Generated.program
  -> (string * float) list
