type name =
  { from : string option
  ; name : string
  }

type operator =
  | Greater
  | Greater_equal
  | Less
  | Subtract
  | Divide

type t =
  | Argument of int
  | Matching of matching
  | Text of string
  | Whole of int
  | Null
  | Name of name
  | Call of name * argument list
  | Method of t * string * argument list
  | Attribute of t * string
  | Operation of operator * t * t
  | Not of t
  | Opposite of t
  | Applied of string * t * t

and argument =
  | Positional of t
  | Named of string * t

and matching =
  { argument : int
  ; before : string
  ; after : string
  ; refusal : string
  }

let arg i = Argument i
let name ~from name = Name { from = Some from; name }
let call_with ?from name args = Call ({ from; name }, args)
let positional = List.map (fun x -> Positional x)
let call ?from name args = call_with ?from name (positional args)
let meth x name args = Method (x, name, positional args)

let within wrapper = function
  | Call ({ from = None; name }, [ Positional code ]) when name = wrapper -> Some code
  | _ -> None
;;

let rec holes = function
  | Argument i | Matching { argument = i; _ } -> [ i ]
  | Text _ | Whole _ | Null | Name _ -> []
  | Call (_, args) -> List.concat_map given args
  | Method (x, _, args) -> holes x @ List.concat_map given args
  | Attribute (x, _) | Not x | Opposite x -> holes x
  | Operation (_, a, b) | Applied (_, a, b) -> holes a @ holes b

and given = function
  | Positional x | Named (_, x) -> holes x
;;

let supplied count =
  List.filter (fun argument -> List.for_all (fun hole -> hole < count) (given argument))
;;

let regex { before; after; _ } text =
  let quoted c =
    if String.contains "\\^$.|?*+()[]{}" c
    then Printf.sprintf "\\%c" c
    else String.make 1 c
  in
  before ^ String.concat "" (List.map quoted (List.of_seq (String.to_seq text))) ^ after
;;
