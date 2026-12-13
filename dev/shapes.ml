open Rupam

let columns : Input.column list =
  [ { name = "x"; typ = Supported Types.Int; nullable = false }
  ; { name = "y"; typ = Supported Types.Float; nullable = true }
  ; { name = "g"; typ = Supported Types.String; nullable = false }
  ]
;;

let inputs : Scope.inputs =
  { Scope.offline with columns = (fun _ -> columns); digest = (fun _ -> "scaling") }
;;

let lines = String.concat "\n"
let numbered n f = List.init n (fun i -> f (i + 1))
let read = {|t := read_csv("input.csv")|}

let all =
  [ ( "independent values"
    , fun n -> lines (numbered n (fun i -> Printf.sprintf "v%d := %d + 1" i i)) )
  ; ( "independent tables"
    , fun n ->
        lines
          (read
           :: numbered n (fun i -> Printf.sprintf "a%d := t |> mutate(v := x + %d)" i i))
    )
  ; ( "chained tables"
    , fun n ->
        lines
          (read
           :: numbered n (fun i ->
             Printf.sprintf
               "a%d := %s |> filter(x > %d)"
               i
               (if i = 1 then "t" else Printf.sprintf "a%d" (i - 1))
               (-i))) )
  ; ( "pipeline stages"
    , fun n ->
        lines
          [ read
          ; "p := t |> "
            ^ String.concat
                " |> "
                (numbered n (fun i -> Printf.sprintf "filter(x > %d)" (-i)))
          ] )
  ; ( "columns from one mutate"
    , fun n ->
        lines
          [ read
          ; "w := t |> mutate("
            ^ String.concat
                ", "
                (numbered n (fun i -> Printf.sprintf "c%d := x + %d" i i))
            ^ ")"
          ] )
  ; ( "chained mutates"
    , fun n ->
        lines
          [ read
          ; "m := t |> "
            ^ String.concat
                " |> "
                (numbered n (fun i ->
                   Printf.sprintf
                     "mutate(c%d := %s + 1)"
                     i
                     (if i = 1 then "x" else Printf.sprintf "c%d" (i - 1))))
          ] )
  ; ( "nesting"
    , fun n ->
        lines
          [ read
          ; "d := t |> mutate(v := "
            ^ String.concat "" (List.init n (fun _ -> "abs("))
            ^ "x"
            ^ String.make n ')'
            ^ ")"
          ] )
  ; ( "independent helpers"
    , fun n ->
        lines
          ((read :: numbered n (fun i -> Printf.sprintf "h%d(v) := v * %d + 1" i i))
           @ numbered n (fun i -> Printf.sprintf "u%d := t |> mutate(v := h%d(x))" i i))
    )
  ]
;;
