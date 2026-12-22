type t =
  { check : TransformIR.check
  ; passed : int
  ; failed : int
  ; unknown : int
  }

let ratio a b = if b = 0 then None else Some (float_of_int a /. float_of_int b)

let fraction r =
  match r.check.policy with
  | Skip | Fail -> ratio r.failed (r.passed + r.failed)
  | Keep -> if r.unknown > 0 then None else ratio r.failed (r.passed + r.failed)
;;

(* The fraction, when it is above a threshold. *)
let above threshold r =
  match fraction r, threshold with
  | Some share, Some limit when share > limit -> Some (share, limit)
  | _ -> None
;;

let warns r = above r.check.warn_above r <> None

let failing r (share, limit) =
  Printf.sprintf
    "%s failed %d of %s (%.2f), above %g"
    r.check.condition
    r.failed
    (Display.count (r.passed + r.failed) "row")
    share
    limit
;;

let summary r =
  match above r.check.warn_above r with
  | Some breach ->
    "warning: "
    ^ failing r breach
    ^ if r.unknown > 0 then Printf.sprintf "; %d unknown" r.unknown else ""
  | None ->
    Printf.sprintf
      "%s: %d passed, %d failed, %d unknown%s"
      r.check.condition
      r.passed
      r.failed
      r.unknown
      (if fraction r = None then ", so no failure fraction" else "")
;;

let enforce r =
  if r.check.policy = Fail && r.unknown > 0
  then
    Diagnostic.fail
      Missing_under_error
      (Printf.sprintf
         "%s is missing in %s and missing = error"
         r.check.condition
         (Display.count r.unknown "row"));
  Option.iter
    (fun breach -> Diagnostic.fail Validation_failed (failing r breach))
    (above r.check.stop_above r)
;;

let to_json (c : TransformIR.check) =
  let limit = function
    | None -> `Null
    | Some x -> `Float x
  in
  Yojson.Basic.to_string
    (`List
        [ `String c.condition
        ; `String (TransformIR.policy_name c.policy)
        ; limit c.warn_above
        ; limit c.stop_above
        ])
;;

let of_json text : TransformIR.check =
  let limit = Yojson.Basic.Util.(to_option to_number) in
  match Yojson.Basic.from_string text with
  | `List [ `String condition; `String policy; warn; stop ]
    when List.mem_assoc policy TransformIR.policies ->
    { condition
    ; policy = List.assoc policy TransformIR.policies
    ; warn_above = limit warn
    ; stop_above = limit stop
    }
  | _ -> invalid_arg "A validation report names no check"
;;
