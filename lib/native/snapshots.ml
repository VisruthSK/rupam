type key =
  { path : string
  ; missing : string list
  }

type entry =
  { identity : Unix.LargeFile.stats
  ; snapshot : Input.snapshot
  }

type t =
  { entries : (key, entry) Hashtbl.t
  ; lock : Mutex.t
  }

let capacity = 256
let create () = { entries = Hashtbl.create 16; lock = Mutex.create () }

let identity path =
  match Unix.LargeFile.stat path with
  | stats -> Some { stats with st_atime = 0. }
  | exception Unix.Unix_error _ -> None
;;

let locked t f = Mutex.protect t.lock f

let recall t key =
  let current = identity key.path in
  locked t (fun () ->
    match Hashtbl.find_opt t.entries key with
    | Some entry when current = Some entry.identity -> Some entry.snapshot
    | Some _ | None -> None)
;;

let remember t key identity snapshot =
  locked t (fun () ->
    if Hashtbl.length t.entries >= capacity then Hashtbl.reset t.entries;
    Hashtbl.replace t.entries key { identity; snapshot })
;;

let ingest t key =
  let before = identity key.path in
  let snapshot = Data_file.read ~missing:key.missing key.path in
  match before with
  | Some identity_before when identity key.path = before ->
    remember t key identity_before snapshot;
    snapshot
  | Some _ | None -> snapshot
;;

let reader t unknown : Scope.inputs =
  { read =
      (fun ~missing path ->
        let key = { path; missing } in
        match recall t key with
        | Some snapshot -> snapshot
        | None -> unknown key)
  ; contract = Data_dict.import
  }
;;

let inputs t = reader t (ingest t)

let established t =
  reader t (fun key ->
    Diagnostic.fail Unreadable_input (key.path ^ " has not been read in this session"))
;;

let changed t ~missing path ~digest =
  let current = identity path in
  locked t (fun () ->
    match Hashtbl.find_opt t.entries { path; missing } with
    | Some entry ->
      current <> Some entry.identity || not (String.equal entry.snapshot.digest digest)
    | None -> false)
;;

let forget t = locked t (fun () -> Hashtbl.reset t.entries)
