type t
(** Abstract tupe to represent a room.*)

val empty : t
(** [empty name] creates a room with name [name] and all other fields empty
    since this signifies an empty room.*)

val look_left : t -> t
(** [look_left room] rotates the room's view to the left so the user is looking
    at wall that is left *)

val look_right : t -> t
(** [look_right room] rotates the room's view to the right.*)

val get_wall : ?direction:int -> t -> Wall.t
(** [set_wall room wall] gets the wall that with the corrisponding [direction]
    with the one passed in. By defalt [direction] is the one they are facing*)

val set_wall : ?direction:int -> t -> Wall.t -> t
(** [set_wall room wall] sets the wall that with the corrisponding [direction]
    with the one passed in. By defalt [direction] is the one they are facing*)

val get_direction : t -> int
(** [get_direction room ] gets the current direction the player is facing*)

val set_direction : t -> int -> t
(** [set_direction room direction] sets the current direction the player is
    facing*)
