open Ppx_yojson_conv_lib.Yojson_conv.Primitives

type request =
  { revision : int
  ; script : string option [@yojson.option]
  }
[@@deriving yojson_of]

type validation =
  { check : string
  ; passed : float
  ; failed : float
  ; unknown : float
  }
[@@deriving of_yojson]

type reply =
  { revision : int
  ; output : string option [@yojson.option]
  ; error : string option [@yojson.option]
  ; code : string option [@yojson.option]
  ; validations : validation list [@default []]
  }
[@@deriving of_yojson]

type purpose =
  | Setup
  | Ordinary

type t =
  { pid : int
  ; requests : out_channel
  ; replies : in_channel
  ; mutable revision : int
  ; mutable pending : (purpose * int) option
  ; lifecycle : Mutex.t
  ; mutable stopped : bool
  ; program : string option
  }

let python =
  {|
import contextlib
import io
import json
import sys

sys.stdin.reconfigure(encoding="utf-8")
session = {}
for line in sys.stdin:
    request = json.loads(line)
    output = io.StringIO()
    reports = session.get("rp_reports", [])
    reports.clear()
    try:
        if "script" in request:
            with contextlib.redirect_stdout(output):
                exec(request["script"], session)
        else:
            session.clear()
        reply = {"output": output.getvalue()}
    except Exception as exc:
        reply = {"error": str(exc)}
        if getattr(exc, "code", None):
            reply["code"] = exc.code
    told = {id(state): (state, found) for state, found in session.get("rp_reports", [])}
    if told:
        reply["validations"] = [each for _, found in told.values() for each in found]
        for state, _ in told.values():
            state["told"] = "output" in reply
    try:
        print(json.dumps(dict(reply, revision=request["revision"])), flush=True)
    except OSError:
        break
|}
;;

let r =
  {|
for (locale in c("C.UTF-8", ".UTF-8", "UTF-8")) {
  if (l10n_info()[["UTF-8"]]) break
  suppressWarnings(Sys.setlocale("LC_CTYPE", locale))
}
session <- new.env(parent = globalenv())
functions <- new.env(parent = emptyenv())
scoped <- function(script) {
  code <- parse(text = script)
  called <- intersect(all.names(code, unique = TRUE), ls(functions, all.names = TRUE))
  scope <- list2env(mget(called, envir = functions), new.env(parent = session))
  tryCatch(
    capture.output(eval(code, envir = scope)),
    finally = for (name in ls(scope, all.names = TRUE)) {
      value <- get(name, envir = scope)
      assign(name, value, envir = session)
      if (is.function(value)) {
        assign(name, value, envir = functions)
      } else if (exists(name, envir = functions, inherits = FALSE)) {
        rm(list = name, envir = functions)
      }
    }
  )
}
input <- file("stdin", "r")
repeat {
  line <- readLines(input, n = 1L, warn = FALSE)
  if (!length(line)) break
  request <- jsonlite::fromJSON(line)
  reports <- get0("rp_reports", envir = session, inherits = FALSE)
  if (!is.null(reports)) reports$found <- list()
  reply <- tryCatch({
    output <- if (is.null(request$script)) {
      session <- new.env(parent = globalenv())
      functions <- new.env(parent = emptyenv())
      character()
    } else {
      scoped(request$script)
    }
    list(output = paste(c(output, ""), collapse = "\n"))
  }, error = function(e) {
    cause <- e
    while (!is.null(cause) && !is.character(cause$code)) cause <- cause$parent
    c(list(error = conditionMessage(e)), if (!is.null(cause)) list(code = cause$code))
  })
  reports <- get0("rp_reports", envir = session, inherits = FALSE)
  told <- list()
  for (each in if (!is.null(reports)) reports$found) {
    if (!any(vapply(told, function(seen) identical(seen$state, each$state), NA))) {
      told <- c(told, list(each))
    }
  }
  if (length(told)) {
    reply$validations <- unlist(lapply(told, `[[`, "found"), recursive = FALSE)
    if (is.null(reply$error)) for (each in told) each$state$told <- TRUE
  }
  reply$revision <- request$revision
  delivered <- tryCatch({
    cat(jsonlite::toJSON(reply, auto_unbox = TRUE), "\n", sep = "")
    flush(stdout())
    TRUE
  }, error = function(e) FALSE)
  if (!delivered) break
}
|}
;;

let host_stderr = Unix.dup ~cloexec:true Unix.stderr

let start (runtime : Runtime.t) (language : Target.language) =
  Work.record Workers_started;
  let argv, program =
    match language with
    | Python -> Array.append runtime.command [| "-u"; "-c"; python |], None
    | R ->
      let file = Filename.temp_file "rupam-worker" ".R" in
      Out_channel.with_open_bin file (fun oc -> output_string oc (runtime.prelude ^ r));
      Array.append runtime.command [| file |], Some file
  in
  let input, requests = Unix.pipe ~cloexec:true () in
  let replies, output = Unix.pipe ~cloexec:true () in
  let pid =
    try Unix.create_process argv.(0) argv input output host_stderr with
    | Unix.Unix_error (Unix.ENOENT, _, _) ->
      List.iter Unix.close [ input; requests; replies; output ];
      Option.iter Sys.remove program;
      Rupam.Diagnostic.fail
        Host_failure
        (Printf.sprintf
           "%s is not available: %s was not found. Install it or choose another target \
            with --target"
           (Rupam.Target.language_name language)
           argv.(0))
    | exn ->
      List.iter Unix.close [ input; requests; replies; output ];
      Option.iter Sys.remove program;
      raise exn
  in
  Unix.close input;
  Unix.close output;
  { pid
  ; requests = Unix.out_channel_of_descr requests
  ; replies = Unix.in_channel_of_descr replies
  ; revision = 0
  ; pending = None
  ; lifecycle = Mutex.create ()
  ; program
  ; stopped = false
  }
;;

let stop w =
  Mutex.lock w.lifecycle;
  let stop = not w.stopped in
  w.stopped <- true;
  Mutex.unlock w.lifecycle;
  if stop
  then (
    close_out_noerr w.requests;
    close_in_noerr w.replies;
    ignore (Unix.waitpid [] w.pid);
    Option.iter
      (fun file ->
         try Sys.remove file with
         | Sys_error _ -> ())
      w.program)
;;

let running w =
  Mutex.lock w.lifecycle;
  let running = not w.stopped in
  Mutex.unlock w.lifecycle;
  running
;;

let cancel w =
  Mutex.lock w.lifecycle;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock w.lifecycle)
    (fun () ->
       if not w.stopped
       then (
         try Unix.kill w.pid Sys.sigkill with
         | Unix.Unix_error (Unix.ESRCH, _, _) -> ()))
;;

let host_error message =
  let lines = String.split_on_char '\n' message |> List.map String.trim in
  match List.rev (List.filter (String.starts_with ~prefix:"! ") lines) with
  | last :: _ -> String.sub last 2 (String.length last - 2)
  | [] ->
    (match List.filter (fun l -> l <> "") lines with
     | first :: _ -> first
     | [] -> message)
;;

let request w script =
  Work.record Worker_requests;
  w.revision <- w.revision + 1;
  try
    Yojson.Safe.to_channel
      w.requests
      (yojson_of_request { revision = w.revision; script });
    output_char w.requests '\n';
    flush w.requests;
    w.revision
  with
  | exn ->
    stop w;
    raise exn
;;

let receive w revision =
  let reply =
    try reply_of_yojson (Yojson.Safe.from_string (input_line w.replies)) with
    | exn ->
      stop w;
      raise exn
  in
  if reply.revision <> revision then invalid_arg "Stale backend response";
  let found =
    List.map
      (fun v : Validation.t ->
         { check = Validation.of_json v.check
         ; passed = int_of_float v.passed
         ; failed = int_of_float v.failed
         ; unknown = int_of_float v.unknown
         })
      reply.validations
  in
  List.iter Validation.enforce found;
  match reply.error, reply.output with
  | Some message, _ ->
    Diagnostic.fail
      (match Option.bind reply.code Diagnostic.of_name with
       | Some code -> code
       | None -> Host_failure)
      (host_error message)
  | None, output -> Option.value output ~default:"", found
;;

let submit w script =
  (match w.pending with
   | None -> ()
   | Some (purpose, revision) ->
     w.pending <- None;
     (try ignore (receive w revision) with
      | exn ->
        if purpose = Setup then stop w;
        raise exn));
  request w script
;;

let queue w purpose script = w.pending <- Some (purpose, submit w script)
let set_up w script = queue w Setup (Some script)
let send w script = queue w Ordinary (Some script)
let clear w = queue w Ordinary None
let evaluate w script = receive w (submit w (Some script))
