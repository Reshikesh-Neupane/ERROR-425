type t = {
  coords : int * int;
  dimensions : int * int;
  id : string;
  mutable description : string;
}

let create x y w h id desc =
  { coords = (x, y); dimensions = (w, h); id; description = desc }

let get_description i = i.description
let set_description t new_desc = t.description <- new_desc
let get_coords i = i.coords
let get_dimensions i = i.dimensions
let get_id i = i.id
