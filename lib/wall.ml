type t = {
  tools : Tool.t list;
  puzzles : Puzzle.t list;
  connections : string list;
  interactables : Interactable.t list;
}

let empty = { tools = []; puzzles = []; connections = []; interactables = [] }
let add_tool wall tool = { wall with tools = tool :: wall.tools }

let rec remove_tool wall tool_name =
  match wall.tools with
  | [] -> wall
  | h :: t ->
      if Tool.get_name h = tool_name then { wall with tools = t }
      else
        let updated = remove_tool { wall with tools = t } tool_name in
        { updated with tools = h :: updated.tools }

let rec get_tool wall tool_name =
  match wall.tools with
  | [] -> None
  | h :: t ->
      if Tool.get_name h = tool_name then Some h
      else get_tool { wall with tools = t } tool_name

let add_puzzle wall puzzle = { wall with puzzles = puzzle :: wall.puzzles }

let rec get_puzzle wall puzzle_name =
  match wall.puzzles with
  | [] -> None
  | h :: t ->
      if Puzzle.get_name h = puzzle_name then Some h
      else get_puzzle { wall with puzzles = t } puzzle_name

let add_interactable wall interactable =
  { wall with interactables = interactable :: wall.interactables }

let rec get_interactable wall str =
  match wall.interactables with
  | [] -> None
  | h :: t ->
      if Interactable.get_id h = str then Some h
      else get_interactable { wall with interactables = t } str

let add_connection wall id = { wall with connections = id :: wall.connections }
let get_connections wall = wall.connections
