open Syntax

type arguments = (Syntax.argument option * Syntax.expr) list

let joined text =
  let capitalized = ref true in
  let kept = Buffer.create (String.length text) in
  String.iter
    (fun c ->
       match c with
       | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '\128' .. '\255' ->
         Buffer.add_char kept (if !capitalized then Char.uppercase_ascii c else c);
         capitalized := false
       | _ -> capitalized := true)
    text;
  Buffer.contents kept
;;

let capitalized ~otherwise text =
  match joined text with
  | "" | "None" | "Some" -> otherwise ^ joined text
  | name when name.[0] >= 'A' && name.[0] <= 'Z' -> name
  | name -> otherwise ^ name
;;

let stored = function
  | Text s -> Some (capitalized ~otherwise:"Level" s, Display.quote s)
  | Int i -> Some ("Level" ^ i, i)
  | Bool b -> Some ((if b then "Yes" else "No"), Display.bool b)
  | _ -> None
;;

let level (x : expr) =
  match x.form with
  | Literal (Text s) when capitalized ~otherwise:"Level" s = s -> Some s
  | Literal l ->
    Option.map (fun (name, value) -> Identifier.quote name ^ " = " ^ value) (stored l)
  | Unary (Negate, { form = Literal (Int i); _ }) ->
    Some (Printf.sprintf "LevelMinus%s = -%s" i i)
  | _ -> None
;;

let once levels =
  List.fold_left (fun kept l -> if List.mem l kept then kept else kept @ [ l ]) [] levels
;;

let label = function
  | Some (Configures (Plain name)) -> Some name
  | _ -> None
;;

let value args =
  List.find_map (fun (given, x) -> if given = None then Some x else None) args
;;

let type_name args =
  match value args with
  | Some { form = Name (_, name); _ } -> capitalized ~otherwise:"Level" name
  | _ -> "Level"
;;

let line args levels =
  let ordered =
    List.exists
      (fun (given, (x : expr)) ->
         label given = Some "ordered" && x.form = Literal (Bool true))
      args
  in
  Printf.sprintf
    "type %s = %s%s"
    (type_name args)
    (String.concat " " (List.map (fun l -> "| " ^ l) (once levels)))
    (if ordered then " deriving (comparable)" else "")
;;

let advice ~called args =
  let levels =
    List.find_map
      (fun (given, (x : expr)) ->
         match label given, x.form with
         | Some "levels", List levels -> Some (List.filter_map level levels)
         | _ -> None)
      args
  in
  match levels with
  | Some (_ :: _ as levels) ->
    Printf.sprintf
      "`%s` cannot take a list of levels, because they belong to a declared type. \
       Declare it with `%s`, then call `%s(..., %s)`"
      called
      (line args levels)
      called
      (type_name args)
  | _ ->
    Printf.sprintf
      "`%s` needs the enum to convert to. Declare one, as in `type Size = | Small | \
       Large`, then call `%s(x, Size)`"
      called
      called
;;
