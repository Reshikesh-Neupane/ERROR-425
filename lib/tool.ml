type t = {
  name : string;
  interactable : Interactable.t;
  in_inventory : bool;
}

let create name interactable = { name; interactable; in_inventory = false }
let get_name t = t.name
let get_interactable t = t.interactable
let is_in_inventory t = t.in_inventory
