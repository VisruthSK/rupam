type shape =
  | Scalar
  | Vector
  | Column

type span = Lexing.position * Lexing.position

type use =
  { at : span
  ; allowed : shape list
  }

type index

(** What a comparison does with two vectors. *)
type comparison =
  | Whole (** One answer for the two vectors. *)
  | Item_by_item of Syntax.binary (** It takes at most one vector. *)

exception Mismatch
exception Both_vectors of Syntax.binary
exception Shapes of use * use

type order =
  { enum : string
  ; listing : string list
  ; ordered : bool
  ; reordered : span option
  }

exception Orders of order * order

val stamp : unit -> int
val every : shape list
val root : index -> index

type width =
  | Exact
  | Binary64

val fresh_width : int -> index
val known_width : width -> index
val width_now : index -> width option
val set_width : index -> width -> unit
val fresh_order : int -> index
val known_order : order -> index
val order_now : index -> order option
val follow : index -> index list -> unit
val default_order : index -> order -> unit
val fresh_shape : ?allowed:shape list -> int -> index
val known_shape : shape -> index
val fresh_presence : int -> index
val known_presence : bool -> index
val shape_now : index -> shape option
val presence_now : index -> bool option
val allows : index -> shape -> bool
val shapes : index -> shape list
val restrict : ?at:span -> shape list -> index -> unit
val set_presence : index -> bool -> unit
val merge : index -> index -> unit
val join : index -> index list -> unit
val at_most : index -> index -> unit
val select : index -> by:index -> column:index -> other:index -> unit

(** The shape and presence of a comparison, decided once the shapes of its sides are
    known. [items] is the presence of a comparison made item by item. *)
val relate
  :  comparison
  -> into:index
  -> presence:index
  -> items:index
  -> index
  -> index
  -> unit

(** Whether a comparison that these shapes reach could still be of two whole vectors. *)
val compares_whole : index list -> bool

val lower_level : int -> index -> unit
val above : int -> index -> bool
val default : shapes:index list -> presences:index list -> unit
val reachable : int -> index list -> index list
val simplify_presences : int -> kept:index list -> unit
val copy : int -> index list -> (index -> index) option
val possibly_missing : visible:index list -> index -> bool
