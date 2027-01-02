val fields : edge:'a -> is_open:'a -> (string * 'a) list
val named : string list -> bool
val written : Syntax.interval -> Syntax.expr -> Syntax.expr
