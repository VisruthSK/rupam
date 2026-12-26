type answer = string

val agree : bound:(float list -> float) -> Columns.cell list -> answer -> answer -> bool
