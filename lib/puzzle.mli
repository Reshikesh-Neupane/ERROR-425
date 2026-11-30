type t
(** Abstract type to represent a puzzle.*)

val create : string -> Interactable.t -> string -> t
(** [create name description solution] creates a puzzle named [name], with
    description [description], and solution [solution]. Initially solved is set
    to false by default.*)

val get_name : t -> string
(** [get_name puzzle] returns the value stored in the [name] field in puzzle
    [puzzle] *)

val get_description : t -> string
(** [get_description puzzle] returns the value stored in the [description] field
    in puzzle [puzzle] *)

(* val get_puzzle_description : t -> string *)
(** [get_puzzle_description puzzle] returns the value stored in the
    [puzzle_description] field in puzzle [puzzle] *)

val is_solved : t -> bool
(** [is_solved puzzle] returns [true] if [puzzle] has been solved, [false] if
    [puzzle] has not been solved.*)

val try_solve : string -> t -> string -> bool
(** [try_solve input puzzle] tries to solve [puzzle] using [input]. If [input]
    matches the solution, the puzzle is considered solved so the puzzle's solved
    field is set to true. [true] is returned if solve succeeds, and [false] is
    returned if solve fails.*)
