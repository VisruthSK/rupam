open Rupam_native

type case =
  { name : string
  ; requests : string list
  ; expected : string
  }

let table = "as_polars_lf(data.frame(x = c(1, 2)))"
let column call = Printf.sprintf "cat(as.data.frame(mutate(%s, z = %s))$z)" table call

let cases =
  [ { name = "a helper calling a helper outside a table verb"
    ; requests =
        [ "a_inner <- function(x) x * 2"
        ; "a_outer <- function(x) a_inner(x) + 1"
        ; "cat(a_outer(3))"
        ]
    ; expected = "7"
    }
  ; { name = "a helper calling a helper inside a table verb"
    ; requests =
        [ "b_inner <- function(x) x * 2"
        ; "b_outer <- function(x) b_inner(x) + 1"
        ; column "b_outer(x)"
        ]
    ; expected = "3 5"
    }
  ; { name = "helpers defined together inside a table verb"
    ; requests =
        [ "c_inner <- function(x) x * 2\nc_outer <- function(x) c_inner(x) + 1"
        ; column "c_outer(x)"
        ]
    ; expected = "3 5"
    }
  ; { name = "a function redefined after a helper that calls it"
    ; requests =
        [ "d_inner <- function(x) x * 2"
        ; "d_outer <- function(x) d_inner(x) + 1"
        ; "d_inner <- function(x) x * 100"
        ; "cat(d_outer(3), d_inner(3))"
        ]
    ; expected = "7 300"
    }
  ; { name = "a function redefined after a helper, inside a table verb"
    ; requests =
        [ "e_inner <- function(x) x * 2"
        ; "e_outer <- function(x) e_inner(x) + 1"
        ; "e_inner <- function(x) x * 100"
        ; column "e_outer(x) + e_inner(x)"
        ]
    ; expected = "103 205"
    }
  ; { name = "a function defined after the helper that calls it"
    ; requests =
        [ "f_outer <- function(x) f_inner(x) + 1"
        ; "f_inner <- function(x) x * 2"
        ; "cat(f_outer(3))"
        ]
    ; expected = "7"
    }
  ; { name = "a function replaced by a value"
    ; requests = [ "g <- function(x) x * 2"; "g <- 5"; "cat(g, is.function(g))" ]
    ; expected = "5 FALSE"
    }
  ; { name = "a function replaced by a value, inside a table verb"
    ; requests = [ "g <- function(x) x * 2"; "g <- 5"; column "x + g" ]
    ; expected = "6 7"
    }
  ; { name = "a function replaced by a value, then by a function"
    ; requests =
        [ "h <- function(x) x * 2"
        ; "h <- 5"
        ; "h <- function(x) x * h_scale"
        ; "h_scale <- 3"
        ; column "h(x)"
        ]
    ; expected = "3 6"
    }
  ; { name = "a helper passed as a value"
    ; requests =
        [ "i <- function(x) x * 2"; "cat(vapply(c(1, 2), i, 0), do.call(i, list(4)))" ]
    ; expected = "2 4 8"
    }
  ; { name = "a helper passed to across"
    ; requests =
        [ "j <- function(x) x * 2"
        ; Printf.sprintf "cat(as.data.frame(mutate(%s, across(x, j)))$x)" table
        ]
    ; expected = "2 4"
    }
  ]
;;

let outcome worker case =
  let rec last = function
    | [] -> ""
    | [ request ] -> fst (Worker.evaluate worker request)
    | request :: rest ->
      ignore (Worker.evaluate worker request);
      last rest
  in
  match last case.requests with
  | output -> String.trim output
  | exception Rupam.Diagnostic.Error { message; _ } -> "error: " ^ message
;;

let () =
  let worker = Worker.start (Runtime.resolve Project.standalone R) R in
  let failed =
    Fun.protect
      ~finally:(fun () -> Worker.stop worker)
      (fun () ->
         ignore
           (Worker.evaluate
              worker
              "suppressPackageStartupMessages({ library(dplyr); library(polars); \
               library(tidypolars) })");
         List.filter
           (fun case ->
              let actual = outcome worker case in
              let agrees = actual = case.expected in
              Printf.printf
                "%s: %s\n"
                case.name
                (if agrees
                 then "ok"
                 else Printf.sprintf "expected %S, got %S" case.expected actual);
              not agrees)
           cases)
  in
  if failed <> [] then exit 1
;;
