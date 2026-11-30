type t
(** Abstract type representing a tool.*)

val create : string -> Interactable.t -> t
(** [make name description] creates a new tool with name [name] and description
    [description].*)

val get_name : t -> string
(** [get_name t] returns the value in the name field of tool [t].*)

val get_interactable : t -> Interactable.t
(** [get_interactable t] returns the interactable in the field of tool [t].*)

val is_in_inventory : t -> bool
(** [is_in_inventory t] returns a [True] or [False] representing whether a tool
    is in the inventory.*)
