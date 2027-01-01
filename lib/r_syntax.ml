type operator =
  | Add
  | Subtract
  | Multiply
  | Divide
  | Power
  | Modulo
  | Integer_divide
  | Range
  | Less
  | Less_equal
  | Greater
  | Greater_equal
  | Equal
  | Not_equal
  | Both
  | Either
  | Both_scalar
  | Either_scalar
  | In_set
  | Pipe
  | Tilde

type expr =
  | Number of string
  | String of string
  | Logical of bool
  | Null
  | Na
  | Na_real
  | Na_character
  | Not_a_number
  | Name of string
  | Column of string
  | Namespaced of string * string
  | Call of expr * argument list
  | Binary of operator * expr * expr
  | Not of expr
  | Negate of expr
  | Element of expr * expr
  | Index of expr * expr
  | Dollar of expr * string
  | Function of string list * expr
  | If of expr * expr * expr
  | Block of (string * expr) list * expr
  | Located of Syntax.span * expr

and argument =
  | Positional of expr
  | Named of string * expr

type statement =
  | Assign of string * expr
  | Expression of expr
  | Verbatim of string

let call f args = Call (Name f, List.map (fun a -> Positional a) args)
let qualified package f args = Call (Namespaced (package, f), args)
let string s = String s

let strings = function
  | [ x ] -> String x
  | xs -> call "c" (List.map string xs)
;;

let number f =
  (* R's decimal parser can overflow near the finite limit on Apple silicon. *)
  if Float.abs f > Float.max_float /. 2.
  then Printf.sprintf "%h" f
  else
    List.find
      (fun s -> float_of_string s = f)
      [ Printf.sprintf "%.15g" f; Printf.sprintf "%.16g" f; Printf.sprintf "%.17g" f ]
;;

let pipe a b = Binary (Pipe, a, b)

let rec unlocated = function
  | Located (_, e) -> unlocated e
  | e -> e
;;

let symbol = function
  | Add -> "+"
  | Subtract -> "-"
  | Multiply -> "*"
  | Divide -> "/"
  | Power -> "^"
  | Modulo -> "%%"
  | Integer_divide -> "%/%"
  | Range -> ":"
  | Less -> "<"
  | Less_equal -> "<="
  | Greater -> ">"
  | Greater_equal -> ">="
  | Equal -> "=="
  | Not_equal -> "!="
  | Both -> "&"
  | Either -> "|"
  | Both_scalar -> "&&"
  | Either_scalar -> "||"
  | In_set -> "%in%"
  | Pipe -> "|>"
  | Tilde -> "~"
;;

let binding = function
  | Power -> 14
  | Range -> 12
  | Modulo | Integer_divide | In_set | Pipe -> 11
  | Multiply | Divide -> 10
  | Add | Subtract -> 9
  | Less | Less_equal | Greater | Greater_equal | Equal | Not_equal -> 8
  | Both | Both_scalar -> 6
  | Either | Either_scalar -> 5
  | Tilde -> 4
;;

let rec precedence = function
  | Binary (op, _, _) -> binding op
  | Negate _ -> 13
  | Not _ -> 7
  | Function _ | If _ -> 1
  | Located (_, e) -> precedence e
  | _ -> 16
;;

let quote = Display.host_literal

let reserved =
  [ "if"
  ; "else"
  ; "repeat"
  ; "while"
  ; "function"
  ; "for"
  ; "in"
  ; "next"
  ; "break"
  ; "TRUE"
  ; "FALSE"
  ; "NULL"
  ; "Inf"
  ; "NaN"
  ; "NA"
  ; "NA_integer_"
  ; "NA_real_"
  ; "NA_complex_"
  ; "NA_character_"
  ; "..."
  ]
;;

let digit c = c >= '0' && c <= '9'

let identifier name =
  let length = String.length name in
  let dotted_digit = length >= 2 && name.[0] = '.' && digit name.[1] in
  let dots =
    length >= 3
    && String.sub name 0 2 = ".."
    && String.for_all digit (String.sub name 2 (length - 2))
  in
  let plain =
    name <> ""
    && String.for_all
         (fun c ->
            (c >= 'a' && c <= 'z')
            || (c >= 'A' && c <= 'Z')
            || digit c
            || c = '_'
            || c = '.')
         name
    && (not (digit name.[0]))
    && name.[0] <> '_'
    && (not dotted_digit)
    && (not dots)
    && not (List.mem name reserved)
  in
  if plain
  then name
  else (
    let bytes text =
      String.concat
        ""
        (List.map
           (fun c -> Printf.sprintf "\\x%02x" (Char.code c))
           (List.of_seq (String.to_seq text)))
    in
    let escaped =
      Unicode.rewritten (fun u ->
        match Unicode.text u with
        | "\\" -> "\\\\"
        | "`" -> "\\`"
        | text -> if Unicode.hidden u then bytes text else text)
    in
    "`" ^ escaped name ^ "`")
;;

let rec stages = function
  | Binary (Pipe, a, b) -> stages a @ [ b ]
  | Located (span, Binary (Pipe, a, b)) -> stages a @ [ Located (span, b) ]
  | e -> [ e ]
;;

let rec expr d indent level e =
  let p = precedence e in
  let wrap = p < level in
  if wrap then Document.text d "(";
  (match e with
   | Number s -> Document.text d s
   | String s -> Document.text d (quote s)
   | Logical b -> Document.text d (if b then "TRUE" else "FALSE")
   | Null -> Document.text d "NULL"
   | Na -> Document.text d "NA"
   | Na_real -> Document.text d "NA_real_"
   | Na_character -> Document.text d "NA_character_"
   | Not_a_number -> Document.text d "NaN"
   | Name n | Column n -> Document.text d (identifier n)
   | Namespaced (package, n) -> Document.text d (package ^ "::" ^ identifier n)
   | Located (span, e) ->
     Document.mark d span;
     expr d indent level e
   | Binary (Pipe, _, _) ->
     (match stages e with
      | first :: rest ->
        expr d indent 12 first;
        List.iter
          (fun stage ->
             Document.text d " |>";
             Document.newline d (indent + 2);
             expr d (indent + 2) 12 stage)
          rest
      | [] -> ())
   | Binary (op, a, b) ->
     let left, right =
       match op with
       | Power -> p + 1, p
       | Less | Less_equal | Greater | Greater_equal | Equal | Not_equal -> p + 1, p + 1
       | _ -> p, p + 1
     in
     expr d indent left a;
     Document.text d (if op = Range then ":" else " " ^ symbol op ^ " ");
     expr d indent right b
   | Not e ->
     let operand =
       match unlocated e with
       | Not _ -> p + 1
       | _ -> p
     in
     Document.text d "!";
     expr d indent operand e
   | Negate e ->
     Document.text d "-";
     expr d indent p e
   | Call (f, arguments) ->
     expr d indent 16 f;
     call_arguments d indent arguments
   | Dollar (e, n) ->
     expr d indent 16 e;
     Document.text d ("$" ^ identifier n)
   | Element (e, i) ->
     expr d indent 16 e;
     Document.text d "[[";
     expr d indent 0 i;
     Document.text d "]]"
   | Index (e, i) ->
     expr d indent 16 e;
     Document.text d "[";
     expr d indent 0 i;
     Document.text d "]"
   | Function (params, body) ->
     Document.text d ("function(" ^ String.concat ", " params ^ ") ");
     expr d indent 0 body
   | If (test, yes, no) ->
     Document.text d "if (";
     expr d indent 0 test;
     Document.text d ") ";
     expr d indent 2 yes;
     Document.text d " else ";
     expr d indent 1 no
   | Block (bindings, body) ->
     Document.text d "local({ ";
     List.iter
       (fun (n, e) ->
          Document.text d (identifier n ^ " <- ");
          expr d indent 0 e;
          Document.text d "; ")
       bindings;
     expr d indent 0 body;
     Document.text d " })");
  if wrap then Document.text d ")"

and call_arguments d indent arguments =
  let flat d =
    Document.text d "(";
    Document.separated d ", " (argument d indent) arguments;
    Document.text d ")"
  in
  if arguments = [] || Document.fits d flat
  then flat d
  else (
    Document.text d "(";
    List.iteri
      (fun i a ->
         if i > 0 then Document.text d ",";
         Document.newline d (indent + 2);
         argument d (indent + 2) a)
      arguments;
    Document.newline d indent;
    Document.text d ")")

and argument d indent = function
  | Positional e -> expr d indent 0 e
  | Named (n, e) ->
    Document.text d (identifier n ^ " = ");
    expr d indent 0 e
;;

let statement d = function
  | Assign (n, e) ->
    Document.text d (identifier n ^ " <- ");
    expr d 0 0 e
  | Expression e -> expr d 0 0 e
  | Verbatim s -> Document.text d (String.trim s)
;;

let program statements =
  let d = Document.create () in
  List.iter
    (fun s ->
       statement d s;
       Document.text d "\n")
    statements;
  Document.contents d
;;

let rec expression_names e =
  let within = List.concat_map expression_names in
  match e with
  | Number _
  | String _
  | Logical _
  | Null
  | Na
  | Na_real
  | Na_character
  | Not_a_number
  | Column _
  | Namespaced _ -> []
  | Name name -> [ name ]
  | Call (f, arguments) ->
    expression_names f
    @ List.concat_map
        (function
          | Positional e | Named (_, e) -> expression_names e)
        arguments
  | Binary (_, a, b) | Element (a, b) | Index (a, b) -> within [ a; b ]
  | Not e | Negate e | Dollar (e, _) | Function (_, e) | Located (_, e) ->
    expression_names e
  | If (c, a, b) -> within [ c; a; b ]
  | Block (bindings, e) -> within (List.map snd bindings @ [ e ])
;;

let used_names =
  List.concat_map (function
    | Assign (_, e) | Expression e -> expression_names e
    | Verbatim text -> Preamble.words text)
;;

let render e =
  let d = Document.create () in
  expr d 0 0 e;
  fst (Document.contents d)
;;
