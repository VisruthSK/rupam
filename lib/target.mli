type language =
  | R
  | Python

type dialect =
  | Tidypolars
  | Dplyr
  | Polars

type t = private
  { language : language
  ; dialect : dialect
  }

val all : t list
val runs_sessions : t -> bool
val sessions : t list
val r_tidypolars : t
val r_dplyr : t
val python_polars : t
val make : language -> dialect -> t option
val language_name : language -> string
val dialect_name : dialect -> string
val name : t -> string
val languages : (string * language) list
val dialects : (string * dialect) list
val targets : (string * t) list
val default : language -> t
val language_of : dialect -> language
val yojson_of_t : t -> Yojson.Safe.t
val t_of_yojson : Yojson.Safe.t -> t
