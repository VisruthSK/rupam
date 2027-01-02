module P = Python_syntax
module R = R_syntax

let rec expr ~span (e : P.expr) : R.expr =
  let go = expr ~span in
  let unavailable () =
    Diagnostic.fail
      ~span
      Dialect_capability
      "r-tidypolars cannot compute this value inside a match. Compute it in Rupam with \
       str_to_upper, arithmetic or if, or choose r-dplyr or python-polars"
  in
  let operator : P.operator -> R.operator = function
    | Add -> Add
    | Subtract -> Subtract
    | Multiply -> Multiply
    | Divide -> Divide
    | Modulo -> Modulo
    | Power -> Power
    | Less -> Less
    | Less_equal -> Less_equal
    | Greater -> Greater
    | Greater_equal -> Greater_equal
    | Equal -> Equal
    | Not_equal -> Not_equal
    | Both -> Both
    | Either -> Either
    | And | Or | Is | Is_not | In -> unavailable ()
  in
  let argument : P.argument -> R.argument list = function
    | Positional (List items) -> List.map (fun x -> R.Positional (go x)) items
    | Positional x -> [ Positional (go x) ]
    | Keyword (name, x) -> [ Named (name, go x) ]
  in
  match e with
  | Located (_, e) -> go e
  | Int s | Float s -> Number s
  | Str s -> String s
  | Bool b -> Logical b
  | Null -> Na
  | Name "pl" -> Namespaced ("polars", "pl")
  | Name name -> Name name
  | Attribute (x, name) -> Dollar (go x, name)
  | Call (f, arguments) -> Call (go f, List.concat_map argument arguments)
  | Binary (op, a, b) -> Binary (operator op, go a, go b)
  | Unary (Negate, x) -> Negate (go x)
  | Unary (Invert, x) -> Not (go x)
  | Unary (Not, _)
  | List _
  | Dict _
  | Tuple _
  | Subscript _
  | Slice _
  | Walrus _
  | Lambda _
  | If _
  | Chain _ -> unavailable ()
;;
