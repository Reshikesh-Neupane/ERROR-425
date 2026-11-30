type t
(* Abstract tupe to represent a wall.*)

val empty : t
(** [empty name] creates a wall with name [name] and all other fields empty
    since this signifies an empty wall.*)

val add_tool : t -> Tool.t -> t
(** [add_tool wall tool] adds [tool] to [wall]. *)

val remove_tool : t -> string -> t
(** [remove_tool wall tool_name] removes the tool with name [tool_name] from
    [wall].*)

val get_tool : t -> string -> Tool.t option
(** [get_tool wall tool_name] returns the tool with name [tool_name] in [wall].
    If it does not exist, then it returns None.*)

val add_puzzle : t -> Puzzle.t -> t
(** [add_puzzle room puzzle] adds [puzzle] to [wall].*)

val get_puzzle : t -> string -> Puzzle.t option
(** [get_puzzle wall puzzle_name] returns with puzzle named [puzzle_name] in
    [wall]. If it does not exist, then it returns None. *)

val add_interactable : t -> Interactable.t -> t
(** [add_interactable wall interactble] adds an interactible to the [wall]. *)

val get_interactable : t -> string -> Interactable.t option
(** [get_interatable wall str] returns the interactable with id [str], if it
    exists. *)

val add_connection : t -> string -> t
(** [add_connection wall id] adds connection from [wall] to room with [id].*)

val get_connections : t -> string list
(** [get_connections wall] returns a list of room IDs connected to the wall.*)
