type t = Tool.t list

let empty = []
let add_tool inventory tool = tool :: inventory

let get_tool inventory name =
  let rec find = function
    | [] -> None
    | h :: t -> if Tool.get_name h = name then Some h else find t
  in
  find inventory

let to_string inventory =
  inventory |> List.map Tool.get_name |> String.concat ", "

let to_list (inventory : t) : 'a list = inventory
let of_list (lst : Tool.t list) : t = lst
