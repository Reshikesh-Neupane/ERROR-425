type t = {
  name : string;
  solution : string;
  interactable : Interactable.t;
  mutable solved : bool;
}

let create name interactable solution =
  { name; solution; interactable; solved = false }

let get_name puzzle = puzzle.name
let get_description puzzle = Interactable.get_description puzzle.interactable
let is_solved puzzle = puzzle.solved

let try_solve input puzzle new_desc =
  if input = puzzle.solution then (
    puzzle.solved <- true;
    Interactable.set_description puzzle.interactable new_desc;
    true)
  else false
