type answer = float option

val present : Columns.cell list -> float list
val agree : bound:(float list -> float) -> Columns.cell list -> answer -> answer -> bool
