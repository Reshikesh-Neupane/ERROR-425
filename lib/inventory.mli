type t
(** Abstract type to represent an inventory.*)

val empty : t
(** [empty] returns an empty inventory*)

val add_tool : t -> Tool.t -> t
(** [add_tool inventory tool] adds tool [tool] to inventory [inventory].*)

val get_tool : t -> string -> Tool.t option
(** [get_tool inventory name] returns [Some tool] from [inventory] with the name
    [name], or [None] if it doesn't exist.*)

val to_string : t -> string
(** [to_string inventory] returns a list as a string (comma separated)
    representing an inventory containing all the tools in the string.*)

val to_list : t -> Tool.t list
(** [to_list inventory] returns a list representing the inventory.*)

val of_list : Tool.t list -> t
(** [of_list inventory] returns an inventory representing the list*)
