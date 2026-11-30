type t
(** Abstract type representing an interactable element.*)

val create : int -> int -> int -> int -> string -> string -> t
(** [create x y w h id desc] creates a new interactable object with:
    - position [(x, y)],
    - dimensions [(w, h)],
    - unique identifier [id],
    - description [desc].*)

val get_description : t -> string
(** [get_description i] returns the descrpition of [i].*)

val set_description : t -> string -> unit
(** [set_description i desc] sets the descrpition of [i] to [desc].*)

val get_coords : t -> int * int
(** [get_coords i] returns coordinates [(x, y)] of the top-left corner of [i].*)

val get_dimensions : t -> int * int
(** [get_dimensions i] returns the width and height as [(width, height)] of [i].*)

val get_id : t -> string
(** [get_id i] returns the uid of [i].*)
