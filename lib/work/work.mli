val record : Work_event.t -> unit
val add : Work_event.t -> int -> unit
val counts : unit -> (Work_event.t * int) list
val reset : unit -> unit
