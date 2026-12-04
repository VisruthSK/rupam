(*---------------------------------------------------------------------------
  Copyright (c) 2026 The Raven authors. All rights reserved.
  SPDX-License-Identifier: ISC
  ---------------------------------------------------------------------------*)

exception
  Error of
    { line : int
    ; column : int
    ; msg : string
    }

type t

val make
  :  ?batch:int
  -> ?chunk:int
  -> ?line:int
  -> sep:char
  -> quote:char
  -> (Bytes.t -> int -> int -> int)
  -> t

type batch

val reuse : t -> line:int -> (Bytes.t -> int -> int -> int) -> unit
val next : t -> batch option
val rows : batch -> int
val fields : batch -> int -> int
val bytes : batch -> Bytes.t
val start : batch -> int -> int -> int
val stop : batch -> int -> int -> int
val quoted : batch -> int -> int -> bool
val pos : batch -> int -> int -> int
val len : batch -> int -> int -> int
val text : batch -> int -> int -> string
val line : batch -> int -> int
