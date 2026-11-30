type t = {
  walls : Wall.t list;
  direction : int;
}

let empty = { walls = List.init 4 (fun _ -> Wall.empty); direction = 0 }

let get_wall ?direction room =
  match direction with
  | Some x -> List.nth room.walls x
  | None -> List.nth room.walls room.direction

let set_wall ?direction room wall =
  let index =
    match direction with
    | Some i -> i
    | None -> room.direction
  in

  let rec set_helper int lst =
    match lst with
    | [] -> []
    | _ :: t when int = 0 -> wall :: t
    | h :: t -> h :: set_helper (int - 1) t
  in

  let updated = set_helper index room.walls in
  { room with walls = updated }

let get_direction room = room.direction
let set_direction room direction = { room with direction }

let look_left room =
  {
    room with
    direction = (if room.direction = 0 then 3 else room.direction - 1);
  }

let look_right room =
  {
    room with
    direction = (if room.direction = 3 then 0 else room.direction + 1);
  }
