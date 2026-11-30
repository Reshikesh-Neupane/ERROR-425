open Final_project
open Bogue
open Main
module W = Widget
module L = Layout
module T = Trigger
module I = Image

let master_list = ref []

let rec remove_waterbucket filled = function
  | [] -> []
  | h :: t ->
      if
        Tool.get_name h
        = if filled then "filled water bucket" else "water bucket"
      then
        let interactable = Tool.get_interactable h in
        let x, y = Interactable.get_coords interactable in
        let w, h = Interactable.get_dimensions interactable in
        Tool.create
          (if filled then "water bucket" else "filled water bucket")
          (Interactable.create x y w h
             (if filled then "water bucket" else "filled water bucket")
             (if filled then "It is a water bucket."
              else "It is a filled water bucket."))
        :: t
      else h :: remove_waterbucket filled t

let initialize_vault_room vault_room =
  let north_wall = Room.get_wall ~direction:0 !vault_room in
  let north_wall =
    Wall.add_puzzle north_wall
      (Puzzle.create "switch"
         (Interactable.create 200 20 87 120 "switch"
            "You try to flip the switch but it's too high up. After 3 hops, \
             you decided to look for another way to flip the switch.")
         "bamboo stick")
  in
  let north_wall =
    Wall.add_interactable north_wall
      (Interactable.create 500 400 250 230 "vault"
         "There is a big vault in the middle of the wall. You try open it but \
          it is closed shut.")
  in
  let east_wall = Room.get_wall ~direction:1 !vault_room in
  let east_wall =
    Wall.add_puzzle east_wall
      (Puzzle.create "closet"
         (Interactable.create 900 250 480 360 "closet"
            "You approch the closet and try to open it. It is shut tightly and \
             it seems like it won't budge. There is, however, a key hole on \
             the knob.")
         "closet key")
  in
  let south_wall = Room.get_wall ~direction:2 !vault_room in

  let south_wall =
    Wall.add_interactable south_wall
      (Interactable.create 150 350 207 330 "lamp"
         "You go near the light, its fluorescent light bathing the room in a \
          pale yellow hue. You see moths swarming around the light.")
  in
  let west_wall = Room.get_wall ~direction:3 !vault_room in
  let west_wall =
    Wall.add_interactable west_wall
      (Interactable.create 1100 350 185 310 "fish_bowl"
         "There are fishes swimming around in the bowl. At the very bottom of \
          the bowl you see a shiny object. As you reach you hand in to grab \
          it, the fish start to swim around you hand. You obtained the 'west \
          key'.")
  in
  vault_room := Room.set_wall ~direction:0 !vault_room north_wall;
  vault_room := Room.set_wall ~direction:1 !vault_room east_wall;
  vault_room := Room.set_wall ~direction:2 !vault_room south_wall;
  vault_room := Room.set_wall ~direction:3 !vault_room west_wall

(**Buttons positon have not yet defined for this function*)
let initialize_candles_room candles_room =
  let north_wall = Room.get_wall ~direction:0 !candles_room in
  let north_wall =
    Wall.add_interactable north_wall
      (Interactable.create 200 300 130 310 "drawer_two"
         "There is a lamp stand near the door. You open the drawer but there \
          isn't anything there.")
  in
  let north_wall =
    Wall.add_interactable north_wall
      (Interactable.create 1050 450 360 150 "couch"
         "You walk towards the couch and try to find anything in between the \
          cushions. Nothing of note.")
  in

  let east_wall = Room.get_wall ~direction:1 !candles_room in
  let east_wall =
    Wall.add_interactable east_wall
      (Interactable.create 200 250 290 350 "drawer_one"
         "Another drawer with two compartments. Completely empty inside.")
  in
  let south_wall = Room.get_wall ~direction:2 !candles_room in
  let south_wall =
    Wall.add_interactable south_wall
      (Interactable.create 1100 350 185 310 "fish_bowl"
         "A fish bowl with two lively oranda goldfish. Who is even feeding \
          them?")
  in

  candles_room := Room.set_wall ~direction:0 !candles_room north_wall;
  candles_room := Room.set_wall ~direction:1 !candles_room east_wall;
  candles_room := Room.set_wall ~direction:2 !candles_room south_wall

let initialize_painting_room painting_room =
  let east_wall = Room.get_wall ~direction:1 !painting_room in
  let east_wall =
    Wall.add_interactable east_wall
      (Interactable.create 200 300 130 310 "drawer_two"
         "A normal drawer. You open the drawer, but there's nothing in it.A \
          bunch of candles atop the drawer. Seriously, who is lighting these? \
          Why are they not running out?")
  in

  painting_room := Room.set_wall ~direction:1 !painting_room east_wall

let initialize_loop_room1 loop_room1 =
  let south_wall = Room.get_wall ~direction:2 !loop_room1 in
  let south_wall =
    Wall.add_interactable south_wall
      (Interactable.create 1000 280 185 370 "statue"
         "A creepy statue. It's pointing straight through you. Weird fashion \
          statement too, gonna be honest. There is a plaque at the bottom that \
          says, 'the statue knows best'")
  in
  let west_wall = Room.get_wall ~direction:3 !loop_room1 in
  let west_wall =
    Wall.add_interactable west_wall
      (Interactable.create 200 300 130 310 "drawer"
         "A normal drawer. You open the drawer, but there's nothing in it.\n\
          A bunch of candles atop the drawer. Seriously, who is lighting \
          these? Why are they not running out?")
  in

  loop_room1 := Room.set_wall ~direction:2 !loop_room1 south_wall;
  loop_room1 := Room.set_wall ~direction:3 !loop_room1 west_wall

let initialize_loop_room2 loop_room2 =
  let north_wall = Room.get_wall ~direction:0 !loop_room2 in
  let north_wall =
    Wall.add_interactable north_wall
      (Interactable.create 200 300 130 310 "drawer_two"
         "A normal drawer. You open the drawer, but there's nothing in it.\n\
          A bunch of candles atop the drawer. Seriously, who is lighting \
          these? Why are they not running out?")
  in

  let west_wall = Room.get_wall ~direction:3 !loop_room2 in
  let west_wall =
    Wall.add_puzzle west_wall
      (Puzzle.create "ventG"
         (Interactable.create 200 450 340 110 "ventG"
            "You walk up to a vent on the wall there are screws at each \
             corrner preventing you taking it out. You can see something \
             behind it. ")
         "screw driver")
  in
  let south_wall = Room.get_wall ~direction:2 !loop_room2 in
  let south_wall =
    Wall.add_puzzle south_wall
      (Puzzle.create "vent"
         (Interactable.create 200 450 340 110 "vent"
            "You walk up to a vent on the wall; there are screws at each \
             corrner preventing you taking it out. You can see a path behind \
             it. It looks like it is big enough to fit you")
         "screw driver")
  in

  loop_room2 := Room.set_wall ~direction:0 !loop_room2 north_wall;
  loop_room2 := Room.set_wall ~direction:2 !loop_room2 south_wall;
  loop_room2 := Room.set_wall ~direction:3 !loop_room2 west_wall

let initialize_riddle_room riddle_room =
  let east_wall = Room.get_wall ~direction:1 !riddle_room in
  let east_wall =
    Wall.add_interactable east_wall
      (Interactable.create 200 300 125 310 "drawer_four"
         "A normal drawer. You open the drawer, but there's nothing in it.\n\
          A bunch of candles atop the drawer. Seriously, who is lighting \
          these? Why are they not running out?")
  in

  let south_wall = Room.get_wall ~direction:2 !riddle_room in
  let south_wall =
    Wall.add_interactable south_wall
      (Interactable.create 500 200 450 310 "riddle"
         "A whiteboard with some sort of equation written on the wall. What \
          could it possibly mean?")
  in
  riddle_room := Room.set_wall ~direction:1 !riddle_room east_wall;
  riddle_room := Room.set_wall ~direction:2 !riddle_room south_wall

(* let initialize_solution_room solution_room = let north_wall = Room.get_wall
   ~direction:0 !solution_room in let north_wall = Wall.add_interactable
   north_wall (Interactable.create 150 170 520 520 "drawer" "Another regular
   looking drawer. You open it up, and find a key, and \ a piece of paper.") in
   solution_room := Room.set_wall ~direction:0 !solution_room north_wall *)

let initialize_circuit_room circuit_room =
  let north_wall = Room.get_wall ~direction:0 !circuit_room in
  let north_wall =
    Wall.add_interactable north_wall
      (Interactable.create 50 150 520 520 "cabinet"
         "A cupboard beside the door. You open it and find nothing except a \
          ton of cobwebs.")
  in
  let east_wall = Room.get_wall ~direction:1 !circuit_room in
  let east_wall =
    Wall.add_puzzle east_wall
      (Puzzle.create "circuit pliers"
         (Interactable.create 950 100 360 360 "circuit pliers"
            "A circuit board that seems operational. Two wires are sticking out")
         "pliers")
  in
  let east_wall =
    Wall.add_puzzle east_wall
      (Puzzle.create "circuit bucket"
         (Interactable.create 950 100 360 360 "circuit bucket"
            "The wires in the circuit board have been cut off, but an \
             emergency backup system is still keeping things functional.")
         "filled water bucket")
  in
  let east_wall =
    Wall.add_interactable east_wall
      (Interactable.create 650 350 202 212 "trapdoor"
         "A door on the wall. Its power is likely controlled by that circuit \
          board.")
  in
  let south_wall = Room.get_wall ~direction:1 !circuit_room in
  let south_wall =
    Wall.add_puzzle south_wall
      (Puzzle.create "sink_noglue"
         (Interactable.create 815 275 500 500 "sink_noglue"
            "A sink with a broken faucet. The knob of the faucet is missing.")
         "glue")
  in
  let south_wall =
    Wall.add_puzzle south_wall
      (Puzzle.create "sink_glue"
         (Interactable.create 815 275 500 500 "sink_glue"
            "You've put glue on the broken faucet. The glue doesn't seem to \
             dry out anytime soon.")
         "faucet knob")
  in
  let south_wall =
    Wall.add_tool south_wall
      (Tool.create "water_bucket"
         (Interactable.create 150 500 107 156 "water_bucket"
            "A bucket. Could be filled up with water if the sink right over \
             there was working."))
  in
  let west_wall = Room.get_wall ~direction:3 !circuit_room in
  let west_wall =
    Wall.add_interactable west_wall
      (Interactable.create 100 250 510 340 "bookshelf"
         "A shelf full of dusty old books. You pick up a book and a cockroach \
          scurries off from under your hand. Yeah fuck that, you were never \
          that interested in the hobbit anyway.")
  in
  circuit_room := Room.set_wall ~direction:0 !circuit_room north_wall;
  circuit_room := Room.set_wall ~direction:1 !circuit_room east_wall;
  circuit_room := Room.set_wall ~direction:2 !circuit_room south_wall;
  circuit_room := Room.set_wall ~direction:3 !circuit_room west_wall

let initialize_main main =
  let room = !main in
  let north_wall = Room.get_wall ~direction:0 room in
  let north_wall =
    Wall.add_tool north_wall
      (Tool.create "bamboo"
         (Interactable.create 50 450 410 230 "bamboo"
            "You open up the first level of the drawers: you didnt find \
             anything. You open up the the second level and found a packet of \
             something. Upon closer inspection, you see bambo writien accross \
             the top with a picture of it near the center. "))
  in
  let north_wall =
    Wall.add_puzzle north_wall
      (Puzzle.create "green_lock"
         (Interactable.create 150 450 175 175 "green_lock"
            "A pot with some rich soil in it. Maybe something could be grown \
             in it.")
         "110")
  in
  let north_wall =
    Wall.add_puzzle north_wall
      (Puzzle.create "blue_lock"
         (Interactable.create 150 450 175 175 "blue_lock"
            "A pot with some rich soil in it. Maybe something could be grown \
             in it.")
         "324")
  in
  let north_wall =
    Wall.add_puzzle north_wall
      (Puzzle.create "red_lock"
         (Interactable.create 150 450 175 175 "red_lock"
            "A pot with some rich soil in it. Maybe something could be grown \
             in it.")
         "586")
  in
  let north_wall =
    Wall.add_interactable north_wall
      (Interactable.create 950 230 290 255 "window"
         "As you approch the window, you can see a handful of trees in the \
          terraria and a couple of birds flying around. You try to open the \
          windo but it is locked.")
  in

  let north_wall =
    Wall.add_interactable north_wall
      (Interactable.create 620 170 140 80 "error"
         "A sign board that says ERROR 423. You might wanna look it up once \
          you are out of this predicament.")
  in

  let east_wall = Room.get_wall ~direction:1 room in
  let east_wall =
    Wall.add_interactable east_wall
      (Interactable.create 1050 75 150 150 "clock"
         "A rusty clock on the wall. Hands point to 4:23. Seems to have \
          stopped working ages ago. Atleast a broken clock is right twice a \
          day.")
  in
  let south_wall = Room.get_wall ~direction:2 room in
  let south_wall =
    Wall.add_puzzle south_wall
      (Puzzle.create "pot"
         (Interactable.create 150 450 175 175 "pot"
            "A pot with some rich soil in it. Maybe something could be grown \
             in it.")
         "bamboo")
  in
  let south_wall =
    Wall.add_puzzle south_wall
      (Puzzle.create "sleeper"
         (Interactable.create 150 450 175 175 "sleeper"
            "A pot with some rich soil in it. Maybe something could be grown \
             in it.")
         "sleeper")
  in
  let south_wall =
    Wall.add_puzzle south_wall
      (Puzzle.create "filled water bucket"
         (Interactable.create 150 450 175 175 " filled water bucket"
            "A pot with some rich soil in it. Maybe something could be grown \
             in it.")
         "filled water bucket")
  in
  let south_wall =
    Wall.add_interactable south_wall
      (Interactable.create 910 250 512 512 "bed"
         "An uninviting bed with a mattress that seems hard as a rock. \
          Unfortunately, beggars can't be choosers. You could sleep here, but \
          you dont feel tired enough")
  in
  let west_wall = Room.get_wall ~direction:3 room in
  let west_wall =
    Wall.add_puzzle west_wall
      (Puzzle.create "west_door"
         (Interactable.create 600 250 175 350 "west_door"
            "You try to open the door but it is not budging. As you look up \
             and down the door, you see that the doorknob has a key hole. ")
         "west key")
  in
  main := Room.set_wall ~direction:0 !main north_wall;
  main := Room.set_wall ~direction:1 !main east_wall;
  main := Room.set_wall ~direction:2 !main south_wall;
  main := Room.set_wall ~direction:3 !main west_wall

let initialize_all () =
  let main_room = ref Room.empty in
  master_list := [ ("Main", main_room) ];
  let candles_room = ref Room.empty in
  master_list := ("candles_room", candles_room) :: !master_list;
  let painting_room = ref Room.empty in
  master_list := ("painting_room", painting_room) :: !master_list;
  let loop_room_1 = ref Room.empty in
  master_list := ("loop_room_1", loop_room_1) :: !master_list;
  let loop_room_2 = ref Room.empty in
  master_list := ("loop_room_2", loop_room_2) :: !master_list;
  let solution_room = ref Room.empty in
  master_list := ("Soultion", solution_room) :: !master_list;
  let riddle_room = ref Room.empty in
  master_list := ("Riddle", riddle_room) :: !master_list;
  let circuit_room = ref Room.empty in
  master_list := ("Circuit", circuit_room) :: !master_list;
  let vault_room = ref Room.empty in
  master_list := ("vault_room", vault_room) :: !master_list;
  initialize_main main_room;
  initialize_candles_room candles_room;
  initialize_circuit_room circuit_room;
  initialize_vault_room vault_room;
  initialize_painting_room painting_room;
  initialize_loop_room1 loop_room_1;
  initialize_loop_room2 loop_room_2;
  initialize_riddle_room riddle_room

let _ = initialize_all ()

(* creates the button with the text. Can change the text anytime with
   Widget.set_text :D *)
let text_dims_x, text_dims_y, text_dims_w, text_dims_h = (525, 580, 450, 150)
(* let items_per_row = 4 *)

let ( text_dims_x_displacement,
      text_dims_y_displacement,
      text_dims_w_displacement,
      text_dims_h_displacement ) =
  (30, 30, -50, -50)

let number_of_itemps_per_row = 7
let inventory_tool_w, inventory_tool_h = (125, 125)
let inventory_tool_base_x, inventory_tool_base_y = (150, 150)

let inventory_tool_x_increase_factor, inventory_tool_y_increase_factor =
  (175, 175)

let background_x, background_y = (1420, 720)

let text =
  W.text_display
    "You looked around to get yourself familiar with your surrounding and \
     found your phone near by. You check to see if you could get service to \
     call for help but you couldn't find any bar. 'Phone' has been added to \
     your inventory. There also seem to be other items in your inventory as \
     well, you should probably check it out before continuing "

let room = ref ""
let item_selected = ref ""

(**This will take in a layout and run it with the correct specs that will close
   everything when you exit any of the windows. Just call at the end when the
   layout is all ready to be ran*)
let prep_board board =
  let board =
    [
      Window.create board ~on_close:(fun x ->
          room := "EXITED";
          Window.destroy x);
    ]
  in
  run (Main.of_windows board)

(** helper function that sets position and dimensions of a button. first is
    [x],[y],[w],[h]*)
let button_dimension button setx sety setwidth setheight =
  L.setx button setx;
  L.sety button sety;
  L.set_width button setwidth;
  L.set_height button setheight

let loader name f =
  let str = "assets/button_images/" ^ name ^ ".png" in

  L.resident
    (W.button
       ~bg_on:(Style.Image (Image.create str))
       ~bg_off:(Style.Image (Image.create str))
       ~bg_over:(Some (Style.Image (Image.create str)))
       ~action:f "")

let loader_interactable ?f wall name =
  let str = "assets/button_images/" ^ name ^ ".png" in
  match Wall.get_interactable wall name with
  | Some i ->
      let (x, y), (w, h) =
        (Interactable.get_coords i, Interactable.get_dimensions i)
      in
      let temp =
        L.resident
          (W.button
             ~bg_on:(Style.Image (Image.create str))
             ~bg_off:(Style.Image (Image.create str))
             ~bg_over:(Some (Style.Image (Image.create str)))
             ~action:
               (match f with
               | Some f -> f
               | None ->
                   fun _ ->
                     if !item_selected = "" then
                       W.set_text text (Interactable.get_description i)
                     else
                       W.set_text text
                         ("You are not quite sure how to use " ^ !item_selected
                        ^ " on the item you clicked on "))
             "")
      in
      button_dimension temp x y w h;
      temp
  | None -> failwith "Could not find the interactable"

(**Changed the room we are currently in to the room with value. It also closes
   the window. THis is the function you will pass on the button. You just have
   to partially appliy it by giveing it a [going] value. When using, it will
   look like W.button ~action(transtion "MainN") *)
let transition going value =
  if value then room := going;
  T.push_quit ()

(**This used what I defined above to, This is mostly the same, it just now takes
   in a string that represents where you are going. This applies to both left
   and right*)
let make_left f =
  let left = loader "left_arrow" (transition f) in
  button_dimension left 0 300 120 120;
  left

(** helper function that sets position and action of right button *)
let make_right f =
  let right = loader "right_arrow" (transition f) in
  button_dimension right 1320 300 120 120;
  right

(** helper function that sets position and action of hint button *)
let make_hint f =
  let hint =
    L.resident
      (W.button "HINT"
         ~action:(fun _ -> W.set_text text f)
         ~bg_on:(Style.color_bg (Draw.opaque (10, 154, 232)))
         ~bg_off:(Style.color_bg (Draw.opaque (10, 154, 232)))
         ~bg_over:(Some (Style.color_bg (Draw.opaque (10, 154, 232)))))
  in
  button_dimension hint 10 10 50 50;
  hint

let inventory =
  ref
    (Inventory.add_tool Inventory.empty
       (Tool.create "cell phone"
          (Interactable.create inventory_tool_base_x inventory_tool_base_y
             inventory_tool_w inventory_tool_h "cell phone"
             "It is your phone, you cannot seem to pick up any service.")))

let in_inventory = ref false

let is_in_inventory str =
  match Inventory.get_tool !inventory str with
  | Some _ -> true
  | None -> false

let get_puzzle wall str =
  match Wall.get_puzzle wall str with
  | Some x -> x
  | None -> failwith ("count not find " ^ str)

(* If an item is not selected it will be the empty but when they select an item,
   it will become the ID of the selected tool *)

(** helper function that sets position and action of inventory button *)
let make_inventory =
  let inventory =
    L.resident
      (W.button "Inventory"
         ~action:(fun _ ->
           in_inventory := true;
           T.push_quit ())
         ~bg_on:(Style.color_bg (Draw.opaque (10, 154, 232)))
         ~bg_off:(Style.color_bg (Draw.opaque (10, 154, 232)))
         ~bg_over:(Some (Style.color_bg (Draw.opaque (10, 154, 232)))))
  in
  button_dimension inventory 1350 10 80 50;
  inventory

let text_box =
  let temp =
    L.resident
      (W.button ""
         ~bg_on:(Style.color_bg (Draw.opaque (255, 255, 255)))
         ~bg_off:(Style.color_bg (Draw.opaque (255, 255, 255)))
         ~bg_over:(Some (Style.color_bg (Draw.opaque (255, 255, 255))))
         ~action:(fun _ ->
           W.set_text text
             "What are you clicking, this is just an ordinary text box"))
  in
  button_dimension temp text_dims_x text_dims_y text_dims_w text_dims_h;
  temp

(** helper function that sets position for the text. *)
let make_text text =
  let layout_text_box = L.resident text in
  button_dimension layout_text_box
    (text_dims_x + text_dims_x_displacement)
    (text_dims_y + text_dims_y_displacement)
    (text_dims_w + text_dims_w_displacement)
    (text_dims_h + text_dims_h_displacement);
  layout_text_box

(** helper function to create image background. takes in width height and a
    string which says where the image is located.*)
let make_image_background w h location =
  let image_background = W.image ~w ~h location in
  L.flat ~name:"image" [ L.resident image_background ]

(**All functions have been changed so that they are no longer recurisve and no
   longer require the [and] keyword. *)

let make_compass direction =
  let button =
    loader ("compass_" ^ direction) (fun _ ->
        W.set_text text
          ("It is a compass. It says that you are currently facing "
          ^
          match direction with
          | "S" -> "South"
          | "N" -> "North"
          | "W" -> "West"
          | "E" -> "East"
          | _ -> failwith "MAKE_COMPASSS"))
  in
  button_dimension button 550 50 360 62;
  button

(* let make_button_image x y w h str = "" *)

(**This function creates all the constances between each room, like the text,
   hints, arrow and the such. [first parameter] is the path to the image which
   is set into the background. [second parameter] is which direction you are
   facing. [third parameter] is the text that is displaded when you click the
   hint button. [fourth parameter, fifth parameter] are the room that you go
   when you click left and right respectfully*)
let prepare_everything path_to_background direction hint going_left going_right
    others =
  L.superpose ~scale_content:false
    ([ make_image_background background_x background_y path_to_background ]
    @ others
    @ [
        make_inventory;
        make_compass direction;
        make_hint hint;
        make_left going_left;
        make_right going_right;
        text_box;
        make_text text;
      ])

let rec layout_of_tools = function
  | [] -> []
  | h :: t ->
      let temp =
        L.resident
          (W.button
             ~bg_on:(Style.color_bg (Draw.opaque (255, 255, 255)))
             ~bg_off:(Style.color_bg (Draw.opaque (255, 255, 255)))
             ~bg_over:(Some (Style.color_bg (Draw.opaque (255, 255, 255))))
             ~action:(fun x ->
               if x then
                 W.set_text text
                   (Interactable.get_description (Tool.get_interactable h)
                   ^ " Click 'Select' to confirm that you want to use this item"
                   );
               item_selected := Tool.get_name h)
             (Tool.get_name h))
      in
      let interactable = Tool.get_interactable h in
      let x, y = Interactable.get_coords interactable in
      let w, h = Interactable.get_dimensions interactable in
      button_dimension temp x y w h;
      temp :: layout_of_tools t

let add_tool str description =
  let current_inventory = !inventory in
  inventory :=
    Inventory.add_tool current_inventory
      (Tool.create str
         (let lst_size = List.length (Inventory.to_list current_inventory) in
          let collum = lst_size mod number_of_itemps_per_row in
          let row = lst_size / number_of_itemps_per_row in
          Interactable.create
            (inventory_tool_base_x + (inventory_tool_x_increase_factor * collum))
            (inventory_tool_base_y + (inventory_tool_y_increase_factor * row))
            inventory_tool_w inventory_tool_h str description))

let display_inventory () =
  let background =
    make_image_background background_x background_y
      "assets/background_images/dark_room.png"
  in
  let return =
    L.resident
      (W.button "return"
         ~action:(fun _ ->
           in_inventory := false;
           item_selected := "";
           W.set_text text
             "You decided to not use an item and instead look back at the room \
              you were at";
           T.push_quit ())
         ~bg_on:(Style.color_bg (Draw.opaque (10, 154, 232)))
         ~bg_off:(Style.color_bg (Draw.opaque (10, 154, 232)))
         ~bg_over:(Some (Style.color_bg (Draw.opaque (10, 154, 232)))))
  in
  let select =
    L.resident
      (W.button "select"
         ~action:(fun _ ->
           if !item_selected = "" then
             W.set_text text
               "You havent selected anything, please click on an item and then \
                click 'select'. Other hit return"
           else (
             in_inventory := false;
             W.set_text text
               ("You currently have selected " ^ !item_selected
              ^ ". Where would you like to use it?");
             T.push_quit ()))
         ~bg_on:(Style.color_bg (Draw.opaque (10, 154, 232)))
         ~bg_off:(Style.color_bg (Draw.opaque (10, 154, 232)))
         ~bg_over:(Some (Style.color_bg (Draw.opaque (10, 154, 232)))))
  in
  let global =
    L.superpose
      ([ background; return; select; text_box; make_text text ]
      @ layout_of_tools (Inventory.to_list !inventory))
  in
  button_dimension return 300 500 100 100;
  button_dimension select 1100 500 100 100;
  W.set_text text
    "You open your inventory to see what item you have and could use";
  prep_board global

let room_nine_wall_west () =
  let global =
    prepare_everything "assets/background_images/room_three_wall_west.jpg" "W"
      "There is nothing remarkable about this wall." "SolutionS" "SolutionN" []
  in
  prep_board global

let room_nine_wall_south () =
  let door = loader "door1" (transition "LoopS") in

  let global =
    prepare_everything "assets/background_images/room_three_wall_south.jpg" "S"
      "There is nothing remarkable about this wall." "SolutionE" "SolutionW"
      [ door ]
  in
  button_dimension door 700 250 175 350;

  prep_board global

let room_nine_wall_east () =
  let global =
    prepare_everything "assets/background_images/room_three_wall_east.jpg" "E"
      "There is nothing remarkable about this wall." "SolutionN" "SolutionS" []
  in
  prep_board global

let room_nine_wall_north () =
  let cabinet =
    loader "cabinet" (fun _ ->
        if !item_selected = "" then (
          if is_in_inventory "closet key" then
            W.set_text text
              "You open up the cabinet and there isn't anything there of note."
          else
            W.set_text text
              "You open up the cabinet and found a key and a piece of paper. \
               'closet key' and 'red paper 2'";
          add_tool "closet key"
            "It is a key. There is a small tag saying closet key";
          add_tool "red paper"
            "It is a red piece of paper that has the number '86' on it.")
        else
          W.set_text text
            ("You dont what how to use the " ^ !item_selected
           ^ " on the cabinet"))
  in
  let global =
    prepare_everything "assets/background_images/room_three_wall_north.jpg" "N"
      "The cabinet in front of you may have some value" "SolutionW" "SolutionE"
      [ cabinet ]
  in
  button_dimension cabinet 150 170 520 520;
  prep_board global

let room_eight_wall_west () =
  let global =
    prepare_everything "assets/background_images/room_eight_wall_west.jpg" "W"
      "There is nothing remarkable about this wall." "RiddleS" "RiddleN" []
  in
  prep_board global

let room_eight_wall_south () =
  let board =
    loader "blackboard" (fun _ ->
        W.set_text text
          {|A black board that has some cryptic riddle in it. You wonder what
           the images represent. There is also a plaque below the board that 
           says "Mark only those that you see within two doors."|})
  in
  let text_temp_box =
    L.resident
      (W.button
         ~bg_off:(Style.color_bg (Draw.opaque (Draw.find_color "green")))
         ~bg_on:(Style.color_bg (Draw.opaque (Draw.find_color "green")))
         ~bg_over:
           (Some (Style.color_bg (Draw.opaque (Draw.find_color "green"))))
         "")
  in

  let global =
    L.superpose ~scale_content:false
      [
        make_image_background background_x background_y
          "assets/background_images/room_eight_wall_south.jpg";
        make_inventory;
        make_compass "S";
        make_hint "hint";
        make_left "RiddleE";
        make_right "RiddleW";
        text_temp_box;
        make_text text;
        board;
      ]
  in
  button_dimension board 500 200 450 310;
  button_dimension text_temp_box 525 580 450 150;
  prep_board global

let room_eight_wall_east () =
  let wall = Room.get_wall ~direction:1 !(List.assoc "Riddle" !master_list) in

  let drawer = loader_interactable wall "drawer_four" in

  let global =
    prepare_everything "assets/background_images/room_eight_wall_east.jpg" "E"
      "There seems to be quite a lot of candles and drawers in the area for no \
       real reason. Yet, you note that there are 2 candles and 1 drawer."
      "RiddleN" "RiddleS" [ drawer ]
  in

  prep_board global

let room_eight_wall_north () =
  let door =
    loader "door1" (fun _ ->
        W.set_text text
          "the door is locked, there doesn't seem to be a hole to insert a key")
  in

  let vent = loader "vent" (transition "Loop2N") in

  let global =
    prepare_everything "assets/background_images/room_eight_wall_north.jpg" "N"
      "There is nothing remarkable about this wall." "RiddleW" "RiddleE"
      [ door; vent ]
  in

  button_dimension door 700 220 175 350;

  button_dimension vent 150 500 340 110;

  prep_board global

let room_seven_wall_west () =
  let wall =
    Room.get_wall ~direction:3 !(List.assoc "loop_room_2" !master_list)
  in
  let vent_puzzle = get_puzzle wall "ventG" in
  let x = Puzzle.is_solved vent_puzzle in
  let y = is_in_inventory "glue" in
  let vent =
    loader
      (if y then "vent" else "vent_glue")
      (fun _ ->
        if !item_selected = "" then
          if x then
            if y then W.set_text text "There isn't anything more to this vent."
            else (
              W.set_text text
                "You took out the item that was in the vent. A fairly new \
                 bottle of Elmer's glue. 'glue' has been acquired.";
              add_tool "glue"
                "Elmer's glitter glue. Could be handy in glueing things \
                 together. ";
              T.push_quit ())
          else W.set_text text (Puzzle.get_description vent_puzzle)
        else if Puzzle.is_solved vent_puzzle then
          W.set_text text "There isn't anything more you can do here."
        else if Puzzle.try_solve !item_selected vent_puzzle "thing" then (
          W.set_text text
            "You turn the screw driver at each bolt and eventually unlock the \
             vent. It looks like you can now go through it.";
          item_selected := "";
          T.push_quit ())
        else (
          W.set_text text
            ("You couldn't decided what to do with the " ^ !item_selected
           ^ " on the vent.");
          item_selected := ""))
  in

  let global =
    prepare_everything "assets/background_images/room_six_wall_grey.jpg" "W"
      (if x then "There is nothing remarkable about this wall."
       else
         "There is an item behind that vent. Maybe one of the tools available \
          around could help you open the vent.")
      "Loop2S" "Loop2N" [ vent ]
  in

  button_dimension vent 200 450 340 110;

  prep_board global

let room_seven_wall_south () =
  let wall =
    Room.get_wall ~direction:2 !(List.assoc "loop_room_2" !master_list)
  in
  let door =
    loader "door1" (fun _ ->
        W.set_text text
          "The door is locked, there doesn't seem to be a hole to insert a key.")
  in
  let vent_puzzle = get_puzzle wall "vent" in
  let x = Puzzle.is_solved vent_puzzle in

  let vent =
    loader "vent" (fun _ ->
        if !item_selected = "" then
          if x then (
            room := "RiddleS";
            T.push_quit ())
          else W.set_text text (Puzzle.get_description vent_puzzle)
        else if Puzzle.try_solve !item_selected vent_puzzle "thing" then (
          W.set_text text
            "You turn the screw driver at each bolt and eventually unlock the \
             vent. It looks like you can now go through it.";
          item_selected := "";
          T.push_quit ())
        else (
          W.set_text text
            ("You couldn't decided what to do with the " ^ !item_selected
           ^ " on the vent ");
          item_selected := ""))
  in

  let global =
    prepare_everything "assets/background_images/room_six_wall_red.jpg" "S"
      (if x then "There is nothing remarkable about this wall."
       else
         "The door doesn't seem to have a key, maybe the vent and door lead to \
          the same location. You would just have to unlock it.")
      "Loop2E" "Loop2W" [ door; vent ]
  in
  button_dimension door 900 250 175 350;

  button_dimension vent 200 450 340 110;

  prep_board global

let room_seven_wall_east () =
  let door =
    loader "door1" (fun _ ->
        W.set_text text "The door behind you closes shut.";
        room := "CandlesN";
        T.push_quit ())
  in

  let global =
    prepare_everything "assets/background_images/room_six_wall_grey.jpg" "E"
      "There is nothing remarkable about this wall." "Loop2N" "Loop2S" [ door ]
  in
  button_dimension door 800 250 175 350;

  prep_board global

let room_seven_wall_north () =
  let wall =
    Room.get_wall ~direction:0 !(List.assoc "loop_room_2" !master_list)
  in

  let drawer = loader_interactable wall "drawer_two" in

  let door =
    loader "door1" (fun _ ->
        W.set_text text
          "This door is locked and cannot be opened from this side.")
  in

  let global =
    prepare_everything "assets/background_images/room_six_wall_red.jpg" "N"
      "There seems to be quite a lot of candles and drawers in the area for no \
       real reason. Yet, you note that there is 1 candle and 1 drawer."
      "Loop2W" "Loop2E" [ door; drawer ]
  in

  button_dimension door 700 250 175 350;

  prep_board global

let room_six_wall_west () =
  let drawer =
    loader "drawer_three" (fun _ ->
        W.set_text text "There seems to be nothing in the drawers")
  in
  let global =
    prepare_everything "assets/background_images/room_six_wall_grey.jpg" "W"
      "There seems to be quite a lot of candles and drawers in the area for no \
       real reason. Yet, you note that there are 3 candles and 1 drawer."
      "LoopS" "LoopN" [ drawer ]
  in

  button_dimension drawer 200 400 130 240;

  prep_board global

let room_six_wall_south () =
  let wall =
    Room.get_wall ~direction:2 !(List.assoc "loop_room_1" !master_list)
  in

  let statue = loader_interactable wall "statue" in

  let door =
    loader "door1" (fun _ ->
        W.set_text text "The door behind you closes shut.";
        room := "Loop2E";
        T.push_quit ())
  in

  let global =
    prepare_everything "assets/background_images/room_six_wall_red.jpg" "S"
      "Your compass has been acting weirdly and you keep blanking out between \
       rooms since you entered these rooms with red and gray walls."
      "LoopE" "LoopW" [ door; statue ]
  in

  button_dimension door 500 250 175 350;

  prep_board global

let room_six_wall_east () =
  let door =
    loader "door1" (fun _ ->
        W.set_text text
          "This door is locked and cannot be opened from this side.")
  in

  let global =
    prepare_everything "assets/background_images/room_six_wall_grey.jpg" "E"
      "There is nothing remarkable about this wall." "LoopN" "LoopS" [ door ]
  in
  button_dimension door 700 250 175 350;
  prep_board global

let room_six_wall_north () =
  let door = loader "door1" (transition "SolutionN") in

  let global =
    prepare_everything "assets/background_images/room_six_wall_red.jpg" "N"
      "There is nothing remarkable about this wall." "LoopW" "LoopE" [ door ]
  in
  button_dimension door 700 250 175 350;
  prep_board global

let room_five_wall_west () =
  let door =
    loader "door1" (fun _ ->
        W.set_text text "The door behind you closes shut.";
        room := "LoopS";
        T.push_quit ())
  in

  let global =
    prepare_everything
      "assets/background_images/room_four_walls_north_south.jpg" "W"
      "There is nothing remarkable about this wall." "PaintingS" "PaintingN"
      [ door ]
  in

  button_dimension door 700 250 175 350;

  prep_board global

let room_five_wall_south () =
  let door =
    loader "door1" (fun _ ->
        W.set_text text
          "This door is locked and cannot be opened from this side.")
  in

  let global =
    prepare_everything "assets/background_images/room_four_walls_east_west.jpg"
      "S" "There is nothing remarkable about this wall." "PaintingE" "PaintingW"
      [ door ]
  in

  button_dimension door 700 250 175 350;

  prep_board global

let room_five_wall_east () =
  let wall =
    Room.get_wall ~direction:1 !(List.assoc "painting_room" !master_list)
  in

  let drawer = loader_interactable wall "drawer_two" in

  let global =
    prepare_everything
      "assets/background_images/room_four_walls_north_south.jpg" "E"
      "There seems to be quite a lot of candles and drawers in the area for no \
       real reason. Yet, you note that there is 1 candle and 1 drawer."
      "PaintingN" "PaintingS" [ drawer ]
  in

  prep_board global

let room_five_wall_north () =
  let global =
    prepare_everything "assets/background_images/room_five_wall_north.jpg" "N"
      "There is nothing remarkable about this wall." "PaintingW" "PaintingE" []
  in

  prep_board global

let room_four_wall_west () =
  let door =
    loader "door1" (fun _ ->
        W.set_text text
          "This door is locked and cannot be opened from this side.")
  in

  let global =
    prepare_everything "assets/background_images/room_four_walls_east_west.jpg"
      "W" "There is nothing remarkable about this wall." "CandlesS" "CandlesN"
      [ door ]
  in

  button_dimension door 600 250 175 350;

  prep_board global

let room_four_wall_south () =
  let wall =
    Room.get_wall ~direction:2 !(List.assoc "candles_room" !master_list)
  in

  let fish_bowl = loader_interactable wall "fish_bowl" in

  let global =
    prepare_everything
      "assets/background_images/room_four_walls_north_south.jpg" "S"
      "There is nothing remarkable about this wall." "CandlesE" "CandlesW"
      [ fish_bowl ]
  in

  prep_board global

let room_four_wall_east () =
  let wall =
    Room.get_wall ~direction:1 !(List.assoc "candles_room" !master_list)
  in

  let drawer = loader_interactable wall "drawer_one" in

  let door = loader "door1" (transition "MainE") in

  let global =
    prepare_everything "assets/background_images/room_four_walls_east_west.jpg"
      "E"
      "There seems to be quite a lot of candles and drawers in the area for no \
       real reason. Yet, you note that there are 4 candles and 3 drawers."
      "CandlesN" "CandlesS" [ door; drawer ]
  in

  button_dimension door 700 250 175 350;

  prep_board global

let room_four_wall_north () =
  let wall =
    Room.get_wall ~direction:0 !(List.assoc "candles_room" !master_list)
  in

  let couch = loader_interactable wall "couch" in

  let drawer = loader_interactable wall "drawer_two" in

  let door =
    loader "door1" (fun _ ->
        W.set_text text "The door behind you closes shut.";
        room := "PaintingW";
        T.push_quit ())
  in

  let global =
    prepare_everything
      "assets/background_images/room_four_walls_north_south.jpg" "N"
      "There seems to be quite a lot of candles and drawers in the area for no \
       real reason. Yet, you note that there is 1 candle and 1 drawer."
      "CandlesW" "CandlesE" [ door; drawer; couch ]
  in

  button_dimension door 600 250 175 350;

  button_dimension couch 1050 450 360 150;

  prep_board global

let room_three_wall_west () =
  let wall =
    Room.get_wall ~direction:3 !(List.assoc "vault_room" !master_list)
  in

  let fish_bowl =
    loader_interactable
      ~f:(fun _ ->
        if !item_selected = "" then (
          if is_in_inventory "west key" then
            W.set_text text "There are fishes swimming around in the bowl."
          else
            W.set_text text
              (Interactable.get_description
                 (match Wall.get_interactable wall "fish_bowl" with
                 | Some x -> x
                 | None -> failwith ""));
          add_tool "west key"
            "It is a key with a label saying west door key. On the back there \
             is a aminous warning saying, do not trust your senses. ")
        else
          W.set_text text
            ("You are not quite sure how to use " ^ !item_selected
           ^ " on the item you clicked on "))
      wall "fish_bowl"
  in

  let global =
    let hint =
      if is_in_inventory "west key" then
        "There is nothing remarkable about this wall."
      else "Something shiny catches your eye."
    in
    prepare_everything "assets/background_images/room_three_wall_west.jpg" "W"
      hint "VaultS" "VaultN" [ fish_bowl ]
  in

  prep_board global

let room_three_wall_south () =
  let wall =
    Room.get_wall ~direction:2 !(List.assoc "vault_room" !master_list)
  in

  let lamp = loader_interactable wall "lamp" in

  let door = loader "door1" (transition "CircuitS") in

  let global =
    prepare_everything "assets/background_images/room_three_wall_south.jpg" "S"
      "There is nothing remarkable about this wall." "VaultE" "VaultW"
      [ lamp; door ]
  in

  button_dimension door 600 250 175 350;

  prep_board global

let room_three_wall_east () =
  let wall =
    Room.get_wall ~direction:1 !(List.assoc "vault_room" !master_list)
  in
  let closet_puzzle = get_puzzle wall "closet" in
  let x = Puzzle.is_solved closet_puzzle in
  let y = is_in_inventory "screw driver" in
  let closet =
    loader "closet" (fun _ ->
        if !item_selected = "" then
          if y then
            W.set_text text
              "There doesn't seems to be anything of intrest in here anymore"
          else if x then (
            W.set_text text
              "You open the doors and found a lot of cobwebs, spiders, and \
               insects. As you peer into the closet, three things catch your \
               eye, a screw driver, sissors, and a faucet. They have all been \
               added to your inventory";
            add_tool "screw driver"
              "It is a screw driver, what else do you expect it to be?";
            add_tool "pliers"
              "These are pliers, what else do you expect them to be?";
            add_tool "faucet knob"
              "It is a faucet knob, it seems like it can fit almost anything \
               but it might not stay there for long.";
            T.push_quit ())
          else W.set_text text (Puzzle.get_description closet_puzzle)
        else if Puzzle.is_solved closet_puzzle then
          W.set_text text
            "There isn't anything more you can do with this closet"
        else if Puzzle.try_solve !item_selected closet_puzzle "YAY" then (
          W.set_text text "You put the key in and turn the knob and it unlocks";
          item_selected := "";
          T.push_quit ())
        else (
          W.set_text text
            ("You couldn't figure our how to use the " ^ !item_selected
           ^ " on the closet ");
          item_selected := ""))
  in

  let global =
    let hint =
      if x then "The closet holds many valuable tools"
      else
        "The closet could have something valuable, search for a key that \
         unlocks it."
    in
    prepare_everything "assets/background_images/room_three_wall_east.jpg" "E"
      hint "VaultN" "VaultS" [ closet ]
  in

  button_dimension closet 900 250 480 360;

  prep_board global

let room_three_wall_north () =
  let wall =
    Room.get_wall ~direction:0 !(List.assoc "vault_room" !master_list)
  in
  let light_switch_puzzle = get_puzzle wall "switch" in
  let x = Puzzle.is_solved light_switch_puzzle in
  let vault =
    loader "vault" (fun _ ->
        if x then (
          W.set_text text
            "The valut is now open. Inside you find a piece of paper. 'blue \
             paper 1' has been acquired";
          add_tool "blue paper" "It is a blue piece of paper that says '24'";
          T.push_quit ())
        else
          W.set_text text
            (Interactable.get_description
               (match Wall.get_interactable wall "vault" with
               | Some l -> l
               | None -> failwith "")))
  in

  let light_switch =
    loader "light_switch" (fun _ ->
        if x then
          W.set_text text "You dont have a need to flip the switch again"
        else if !item_selected = "" then
          W.set_text text (Puzzle.get_description light_switch_puzzle)
        else if Puzzle.try_solve !item_selected light_switch_puzzle "WHOOSH"
        then (
          W.set_text text
            "You took the long bamboo stick and flipped the light swtich, You \
             hear a clanking sound and the vault rumbles a little";
          T.push_quit ())
        else
          W.set_text text
            ("The swtich is too high to do anything with " ^ !item_selected))
  in

  let global =
    let hint =
      if x then "The switch has unlocked the safe"
      else
        "The switch seems to control the safe. Maybe some long tool could \
         reach it."
    in
    prepare_everything "assets/background_images/room_three_wall_north.jpg" "N"
      hint "VaultW" "VaultE" [ vault; light_switch ]
  in

  button_dimension vault 600 350 250 230;

  button_dimension light_switch 200 20 87 120;

  prep_board global

let room_two_wall_west () =
  let wall = Room.get_wall ~direction:3 !(List.assoc "Circuit" !master_list) in

  let bookshelf = loader_interactable wall "bookshelf" in

  let door = loader "door1" (transition "MainW") in

  let global =
    prepare_everything "assets/background_images/room_two_all_walls.jpg" "W"
      "There is nothing remarkable about this wall." "CircuitS" "CircuitN"
      [ door; bookshelf ]
  in

  button_dimension door 750 250 175 350;

  prep_board global

let room_two_wall_south () =
  let wall = Room.get_wall ~direction:2 !(List.assoc "Circuit" !master_list) in
  let glue_puzzle, knob_puzzle =
    match
      (Wall.get_puzzle wall "sink_noglue", Wall.get_puzzle wall "sink_glue")
    with
    | Some x, Some y -> (x, y)
    | _, _ -> failwith "Could not find anything"
  in
  let x, y = (Puzzle.is_solved glue_puzzle, Puzzle.is_solved knob_puzzle) in
  let sink_button =
    loader "sink" (fun _ ->
        (if !item_selected = "" then
           W.set_text text
             (if y then
                "The sink is fully functional now, and is spewing stale water."
              else if x then
                "You've put glue on the broken faucet. The glue doesn't seem \
                 to dry out anytime soon."
              else
                "A sink with a broken faucet. The knob of the faucet is \
                 missing.")
         else if !item_selected = "filled water bucket" && y then
           W.set_text text "You can only hold so much water at once."
         else if !item_selected = "water bucket" && y then (
           inventory :=
             Inventory.of_list
               (remove_waterbucket false (Inventory.to_list !inventory));
           W.set_text text "You fill up the bucket with odd smelling water.";
           T.push_quit ())
         else
           match (x, y) with
           | true, false ->
               if Puzzle.try_solve !item_selected knob_puzzle "" then (
                 W.set_text text
                   "You attach the knob onto the faucet, and now it works. Now \
                    you have access to water.";
                 T.push_quit ())
               else
                 W.set_text text
                   ("You tired to use the " ^ !item_selected
                  ^ " but couldn't figure out how to use it")
           | false, _ ->
               if Puzzle.try_solve !item_selected glue_puzzle "" then (
                 W.set_text text
                   "You apply glue to the broken part of the faucet.";
                 T.push_quit ())
               else
                 W.set_text text
                   ("You tried to use the " ^ !item_selected
                  ^ " but couldn't figure out how to use it")
           | true, true ->
               W.set_text text
                 ("You tired to use the " ^ !item_selected
                ^ " but couldn't figure out how to use it"));
        item_selected := "")
  in
  let water_bucket =
    match
      ( Inventory.get_tool !inventory "water bucket",
        Inventory.get_tool !inventory "filled water bucket" )
    with
    | None, None ->
        loader "water_bucket" (fun _ ->
            W.set_text text
              "A bucket. Could be filled up with water if the sink right over \
               there was working. You have acquired a 'water bucket'";
            add_tool "water bucket" "It is a water bucket";
            T.push_quit ())
    | _, _ ->
        loader "empty" (fun _ -> W.set_text text "This is where the bucket was")
  in

  let global =
    let hint =
      if y then
        "The sink is working now, the water bucket can be filled up with water \
         and used elsewhere"
      else if x then "The sink has a missing knob, maybe it's somewhere nearby."
      else
        "The sink is broken, it needs to be fixed using some form of adhesive."
    in
    prepare_everything "assets/background_images/room_two_all_walls.jpg" "S"
      hint "CircuitE" "CircuitW"
      [ sink_button; water_bucket ]
  in

  button_dimension sink_button 815 275 500 500;

  button_dimension water_bucket 150 500 107 156;

  prep_board global

let room_two_wall_east () =
  let wall = Room.get_wall ~direction:1 !(List.assoc "Circuit" !master_list) in
  let pliers_puzzle, bucket_puzzle =
    match
      ( Wall.get_puzzle wall "circuit pliers",
        Wall.get_puzzle wall "circuit bucket" )
    with
    | Some x, Some y -> (x, y)
    | _, _ -> failwith "Could not find anything"
  in
  let x, y = (Puzzle.is_solved pliers_puzzle, Puzzle.is_solved bucket_puzzle) in
  let circuit_button =
    loader "circuit" (fun _ ->
        (if !item_selected = "" then
           W.set_text text
             (if y then
                "The circuit is fried, sparks shooting off periodically. Maybe \
                 some electrical component has been interfered by this."
              else if x then
                "The wires in the circuit board have been cut off, but an \
                 emergency backup system is still keeping things functional."
              else
                "A circuit board that seems operational. Two wires are \
                 sticking out")
         else if !item_selected = "filled water bucket" && y then
           W.set_text text "Splashing water again did nothing."
         else if !item_selected = "pliers" && x && not y then
           W.set_text text "There aren't anymore exposed wires to cut"
         else
           match (x, y) with
           | true, false ->
               if Puzzle.try_solve !item_selected bucket_puzzle "" then (
                 W.set_text text
                   "You splash water onto the cut wires, shorting the circuit \
                    and breaking the emergency system. A spark is heard from \
                    the trapdoor beside.";
                 inventory :=
                   Inventory.of_list
                     (remove_waterbucket true (Inventory.to_list !inventory));
                 T.push_quit ())
           | false, _ ->
               if Puzzle.try_solve !item_selected pliers_puzzle "" then (
                 W.set_text text
                   "You cut the wires, but an emergency backup system is still \
                    keeping things functional.";
                 T.push_quit ())
               else
                 W.set_text text
                   ("You tried to use the " ^ !item_selected
                  ^ " but couldn't figure out how to use it")
           | true, true ->
               W.set_text text
                 ("You tried to use the " ^ !item_selected
                ^ " but couldn't figure out how to use it"));
        item_selected := "")
  in

  let trap_door =
    loader "trapdoor" (fun _ ->
        if not (!item_selected = "") then (
          W.set_text text
            ("You tired to use the " ^ !item_selected
           ^ " but couldn't figure out how to use it");
          item_selected := "")
        else if y then (
          W.set_text text
            "The trapdoor isn't shut tight anymore. Inside you find a piece of \
             paper. Blue Paper has been acquired";
          add_tool "blue paper" "It is a blue piece of paper that says '32'";
          T.push_quit ())
        else
          W.set_text text
            "A door on the wall. Its power is likely controlled by that \
             circuit board.")
  in

  let global =
    prepare_everything "assets/background_images/room_two_all_walls.jpg" "E"
      "The circuit board needs to be shorted somehow to prop open the \
       trapdoor.f"
      "CircuitN" "CircuitS"
      [ circuit_button; trap_door ]
  in

  button_dimension circuit_button 950 100 360 360;

  button_dimension trap_door 650 350 202 212;

  prep_board global

let room_two_wall_north () =
  let door = loader "door1" (transition "VaultN") in

  let cabinet =
    loader "cabinet" (fun _ -> W.set_text text "This is a cabinet.")
  in

  let global =
    prepare_everything "assets/background_images/room_two_all_walls.jpg" "N"
      "There is nothing remarkable about this wall." "CircuitW" "CircuitE"
      [ door; cabinet ]
  in

  button_dimension door 600 250 175 350;

  button_dimension cabinet 50 150 520 520;

  prep_board global

let room_one_wall_west () =
  let wall = Room.get_wall ~direction:3 !(List.assoc "Main" !master_list) in
  let door =
    loader "door1" (fun _ ->
        match Wall.get_puzzle wall "west_door" with
        | Some x ->
            if !item_selected = "" then
              if Puzzle.is_solved x then (
                room := "CandlesN";
                T.push_quit ())
              else W.set_text text (Puzzle.get_description x)
            else if Puzzle.is_solved x then
              W.set_text text
                "You can't seem to do anything more with your tools"
            else if
              Puzzle.try_solve !item_selected x
                "It is unlocked but you wont be seeing this text"
            then (
              W.set_text text
                "You insert the key into the door and turn it. The door is now \
                 unlocked";
              item_selected := "")
            else (
              W.set_text text
                ("You tired to use the " ^ !item_selected
               ^ " but couldn't figure out how to use it");
              item_selected := "")
        | None -> failwith "could not find puzzle")
  in
  let global =
    prepare_everything
      "assets/background_images/room_four_walls_north_south.jpg" "W"
      "Try searching the other rooms to find a way to unlock this door." "MainS"
      "MainN" [ door ]
  in

  button_dimension door 600 250 175 350;

  prep_board global

let room_one_wall_south () =
  let wall = Room.get_wall ~direction:2 !(List.assoc "Main" !master_list) in
  let pot_puzzle, water_puzzle, sleep_puzzle =
    match
      ( Wall.get_puzzle wall "pot",
        Wall.get_puzzle wall "filled water bucket",
        Wall.get_puzzle wall "sleeper" )
    with
    | Some x, Some y, Some z -> (x, y, z)
    | _, _, _ -> failwith "Could not find anything"
  in
  let x, y, z =
    ( Puzzle.is_solved pot_puzzle (*If there are seeds in it*),
      Puzzle.is_solved water_puzzle (*IF you have water it *),
      Puzzle.is_solved sleep_puzzle (*IF you have slept*) )
  in

  let pot =
    loader "empty_pot" (fun _ ->
        (if !item_selected = "" then
           W.set_text text
             (if z then "You dont think there is anymore purpose to this"
              else if y then
                "It will take some time for the seeds to grow now that they \
                 have water. You should find something to do to pass the time"
              else if x then
                "There are the seeds that you planted, They dont seem to be \
                 growing right now. It looks like it needs something else"
              else "It is a pot with some dirt ")
         else if is_in_inventory "bamboo stick" then
           W.set_text text
             "There doesn't seem to be anything more you can do here"
         else
           match (x, y, z) with
           | true, false, _ ->
               if
                 Puzzle.try_solve !item_selected water_puzzle
                   "You wont see this \
                    HAHAHAHAHAHAHAHAHAHAHAHAHAHAHAHAHAHAHAHAHAH"
               then (
                 W.set_text text
                   "You dump the water into the pot. The dirt now is wet; it \
                    will take a bit for the bamboo to grow ";
                 inventory :=
                   Inventory.of_list
                     (remove_waterbucket true (Inventory.to_list !inventory));
                 T.push_quit ())
               else
                 W.set_text text
                   ("You aren't quite sure how you would use " ^ !item_selected
                  ^ " on the pot")
           | false, _, _ ->
               if Puzzle.try_solve !item_selected pot_puzzle "Whoops" then (
                 W.set_text text
                   "You dug some dirt out and planted the bamboo seeds";
                 T.push_quit ())
               else
                 W.set_text text
                   ("You aren't quite sure how you would use " ^ !item_selected
                  ^ " on the pot")
           | _, _, _ -> failwith "end");
        item_selected := "")
  in
  let condition = z && not (is_in_inventory "bamboo stick") in
  let bamboo =
    loader
      (if condition then "bamboo" else "empty")
      (fun _ ->
        if !item_selected = "" then
          if condition then (
            W.set_text text
              "You broke the bamboo tree at it stem. As you examine it over in \
               your hand, it looks like it is a couple meters talls";
            add_tool "bamboo stick"
              "It is a stick made up of bamboo that is a couple meters long";
            T.push_quit ())
          else
            W.set_text text
              "This is some normal ordinary air, nothing to see here"
        else
          W.set_text text
            ("You are not quite sure how to use the " ^ !item_selected
           ^ "on the bamboo"))
  in
  let bed =
    loader_interactable
      ~f:(fun _ ->
        if !item_selected = "" then
          if y then (
            ignore (Puzzle.try_solve "sleeper" sleep_puzzle "AMONGUS");
            W.set_text text
              "You felt really tired all of a sudden and went to sleep";
            T.push_quit ())
          else
            W.set_text text
              (Interactable.get_description
                 (match Wall.get_interactable wall "bed" with
                 | Some x -> x
                 | None -> failwith "Could not find bed"))
        else
          W.set_text text
            ("You are not quite sure how to use the " ^ !item_selected
           ^ " on the bed"))
      wall "bed"
  in

  let global =
    prepare_everything "assets/background_images/room_one_south.jpg" "S"
      "The pot can be used to grow a bamboo stick. It could help you access \
       areas previously unreachable."
      "MainE" "MainW" [ bed; pot; bamboo ]
  in

  button_dimension pot 150 450 175 175;

  button_dimension bamboo 155 250 151 260;

  prep_board global

let room_one_wall_east () =
  let wall = Room.get_wall ~direction:1 !(List.assoc "Main" !master_list) in
  let door = loader "door1" (transition "CircuitE") in

  let clock = loader_interactable wall "clock" in

  let global =
    prepare_everything "assets/background_images/room_one_east.jpg" "E"
      "Try clicking on the door." "MainN" "MainS" [ door; clock ]
  in

  button_dimension door 600 250 175 350;

  prep_board global

let room_one_wall_north () =
  let attempt_lock_solution puzzle solved lock =
   fun _ ->
    if solved then W.set_text text ("This is where the " ^ lock ^ " lock was")
    else if !item_selected = "" then
      let input_str = read_line () in
      if Puzzle.try_solve input_str puzzle "SUS" then (
        W.set_text text
          ("The code you inputted work. The " ^ lock
         ^ " lock feel onto the gound");
        T.push_quit ())
      else
        W.set_text text
          ("The code you inputted ( " ^ input_str ^ " ) didn't work")
    else (
      W.set_text text
        ("You cannot use " ^ !item_selected ^ " on this " ^ lock ^ " lock");
      item_selected := "")
  in
  let wall = Room.get_wall ~direction:0 !(List.assoc "Main" !master_list) in

  let red_puzzle, green_puzzle, blue_puzzle =
    match
      ( Wall.get_puzzle wall "red_lock",
        Wall.get_puzzle wall "green_lock",
        Wall.get_puzzle wall "blue_lock" )
    with
    | Some x, Some y, Some z -> (x, y, z)
    | _, _, _ -> failwith "Locks not found"
  in
  let red_solved, green_solved, blue_solved =
    match
      ( Puzzle.is_solved red_puzzle,
        Puzzle.is_solved green_puzzle,
        Puzzle.is_solved blue_puzzle )
    with
    | x, y, z -> (x, y, z)
  in
  let door_layout =
    loader "door1" (fun _ ->
        if red_solved && green_solved && blue_solved then (
          room := "Outro";
          T.push_quit ())
        else
          W.set_text text
            ("You try to open the door but it is locked by the "
            ^ (match (red_solved, green_solved, blue_solved) with
              | true, true, false -> " blue lock "
              | true, false, true -> " green lock "
              | true, false, false -> "green lock and blue lock"
              | false, true, true -> "red lock"
              | false, true, false -> "red lock and blue lock"
              | false, false, true -> "red lock and green lock"
              | false, false, false -> "red lock, green lock, and blue lock"
              | _, _, _ -> "")
            ^ " so you cannot open and escape. Upon closer inspection, it \
               seems like all of them require a 3 digit code"))
  in

  let red_lock =
    loader
      (if red_solved then "empty" else "red_lock")
      (attempt_lock_solution red_puzzle red_solved "red")
  in

  let green_lock =
    loader
      (if green_solved then "empty" else "green_lock")
      (attempt_lock_solution green_puzzle green_solved "green")
  in

  let blue_lock =
    loader
      (if blue_solved then "empty" else "blue_lock")
      (attempt_lock_solution blue_puzzle blue_solved "blue")
  in

  (* creating a button for drawer. Similar process like door. Only thing
     different is the action. When a user has pressed the button, you are
     deciding what happens. For the drawer, when it is pressed, we want to
     update the text to say that bamboo seeds have been found then redraw the
     room so that the text is updated. *)
  let drawer_layout =
    loader "drawers" (fun _ ->
        if !item_selected = "" then
          match Inventory.get_tool !inventory "bamboo" with
          | None ->
              W.set_text text
                "You open up the first level of the drawers: you didnt find \
                 anything. You open up the the second level and found a packet \
                 of something. Upon closer inspection, you see bambo writien \
                 accross the top with a picture of it near the center. ";
              add_tool "bamboo" "It is a packet of bamboo seeds"
          | Some _ -> W.set_text text "There is nothing left in the drawers "
        else (
          W.set_text text
            ("You tried to use the item " ^ !item_selected
           ^ " on the drawers but you werent quite sure what to do");
          item_selected := ""))
  in

  let window_layout = loader_interactable wall "window" in

  let sign = loader_interactable wall "error" in

  (* have to put door in a resident. note that only a single button should be in
     a resident. reasoning for this is because you will set properties such as
     dimensions and positioning later. *)
  let global =
    prepare_everything "assets/background_images/room_one_north.jpg" "N"
      "The code for red is __" "MainW" "MainE"
      [
        door_layout;
        drawer_layout;
        window_layout;
        red_lock;
        green_lock;
        blue_lock;
        sign;
      ]
  in

  (* positioning objects through helper function. takes in layout, x value
     position, y value position, button width, button height. *)
  button_dimension door_layout 600 250 175 350;

  button_dimension red_lock 600 250 85 105;

  button_dimension green_lock 700 350 80 105;

  button_dimension blue_lock 600 450 85 105;

  button_dimension drawer_layout 50 450 410 230;

  prep_board global

let outro () =
  let outro_text =
    "You rush out the door and sprint into the forest.\n\
     You hear a harsh yell from far behind,\n\
     it must be the man who trapped you there.\n\n\
     Your lungs feel like they are about to explode,\n\
     but you manage to pull out your phone.\n\
     One bar.\n\n\
     You called 911 and told them what happened.\n\n\
     Now all you have to do is wait...\n\n\
     You have ESCAPED!\n\
    \ "
  in
  let lines = String.split_on_char '\n' outro_text in
  let button = L.resident (W.button "SKIP" ~action:(transition "EXITED")) in
  let widgets =
    List.mapi
      (fun i line ->
        let label =
          W.label ~size:48 ~fg:Draw.(opaque (find_color "yellow")) line
        in
        let layout = L.resident label in
        L.set_width layout 1200;

        ignore
          (Timeout.add (i * 1400) (fun () -> L.fade_in ~duration:1400 layout));
        layout)
      lines
  in

  let scroll_layout = Layout.tower widgets in
  L.setx scroll_layout 100;
  L.sety scroll_layout 720;

  let background =
    make_image_background 1420 800
      "assets/background_images/3110_Final_Project.png"
  in
  let global =
    Layout.superpose ~scale_content:false [ background; scroll_layout; button ]
  in

  let rec animate y =
    if y > -1700 then (
      L.sety scroll_layout y;
      ignore (Timeout.add 16 (fun () -> animate (y - 1))))
  in
  ignore (Timeout.add 1000 (fun () -> animate 720));
  button_dimension button 20 20 100 100;
  prep_board global;
  ignore (Timeout.add 16000 (fun () -> transition "EXITED" true))

let intro_zero () =
  let line1 = "The door will have three locks." in
  let line2 =
    "When you click on the lock, please navigate to the terminal and type your \
     guess in."
  in
  let line3 =
    "After doing so, navigate back to the escape room and you will see whether \
     you guessed correctly or not. Good luck~~"
  in
  let rline1 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line1 |> L.resident
  in
  let rline2 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line2 |> L.resident
  in
  let rline3 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line3 |> L.resident
  in

  L.setx rline1 600;
  L.sety rline1 250;
  L.setx rline2 400;
  L.sety rline2 300;
  L.setx rline3 300;
  L.sety rline3 350;

  let continue =
    L.resident (W.button ~action:(transition "MainN") "CONTINUE")
  in
  let global =
    L.superpose
      [
        make_image_background 1420 720 "assets/background_images/dark_room.png";
        rline1;
        rline2;
        rline3;
        continue;
      ]
  in

  L.setx continue 700;
  L.sety continue 500;

  prep_board global

let intro_five () =
  let line1 = "The door in front of you is locked with several padlocks." in
  let line2 = "It is now your job to find a way out." in
  let rline1 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line1 |> L.resident
  in
  let rline2 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line2 |> L.resident
  in

  L.setx rline1 400;
  L.sety rline1 350;
  L.setx rline2 400;
  L.sety rline2 400;

  let global =
    L.superpose
      [
        make_image_background 1420 720 "assets/background_images/dark_room.png";
        rline1;
        rline2;
      ]
  in

  let _ = Timeout.add 8000 (fun () -> transition "IntroOne" true) in
  prep_board global

let intro_four () =
  let line1 = "Next thing you know, you wake up inside a poorly lit room" in
  let line2 = "one filament light bulb dangling from the ceiling" in
  let line3 = "the smell of rotting wood all over the air" in
  let line4 =
    "and a throbbing headache so sharp it feels like your head is splitting \
     open"
  in
  let line5 = "You realize you've been kidnapped, for reasons unknown" in
  let line6 = "and whoever kidnapped you does not want you to escape." in
  let rline1 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line1 |> L.resident
  in
  let rline2 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line2 |> L.resident
  in
  let rline3 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line3 |> L.resident
  in
  let rline4 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line4 |> L.resident
  in
  let rline6 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line6 |> L.resident
  in
  let rline5 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line5 |> L.resident
  in
  let global =
    L.superpose
      [
        make_image_background 1420 720 "assets/background_images/dark_room.png";
        rline1;
        rline2;
        rline3;
        rline4;
        rline5;
        rline6;
      ]
  in

  L.setx rline1 400;
  L.sety rline1 350;
  L.setx rline2 400;
  L.sety rline2 400;
  L.setx rline3 400;
  L.sety rline3 450;
  L.setx rline4 400;
  L.sety rline4 500;
  L.setx rline5 400;
  L.sety rline5 550;
  L.setx rline6 400;
  L.sety rline6 600;

  L.fade_in ~duration:5000 rline5;
  L.fade_in ~duration:5000 rline6;

  let _ = Timeout.add 8000 (fun () -> transition "IntroZero" true) in
  prep_board global

let intro_three () =
  let global =
    L.superpose
      [ make_image_background 1420 720 "assets/background_images/image2.png" ]
  in

  let _ = Timeout.add 2000 (fun () -> transition "IntroFour" true) in

  prep_board global

let intro_two () =
  let initial_sound = Mixer.init () in

  let make_initial_sound = Mixer.create_mixer initial_sound in
  let sound_effect =
    Mixer.load_chunk make_initial_sound "assets/audio/scene2.wav"
  in

  Mixer.unpause make_initial_sound;
  let _ = Mixer.play_chunk make_initial_sound sound_effect in

  let line1 = "The narrow forest path you're driving through" in
  let line2 = "gives off an eerie ambience, and the radio" in
  let line3 = "spouting pure static isn't helping the situation either..." in
  let line4 =
    "You suddenly hear one of your tires pop, and you swerve into a tree?!"
  in
  let rline1 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line1 |> L.resident
  in
  let rline2 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line2 |> L.resident
  in
  let rline3 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line3 |> L.resident
  in
  let rline4 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line4 |> L.resident
  in

  L.setx rline1 400;
  L.sety rline1 250;
  L.setx rline2 400;
  L.sety rline2 300;
  L.setx rline3 400;
  L.sety rline3 350;
  L.setx rline4 400;
  L.sety rline4 400;
  L.fade_in ~duration:7500 rline4;

  let global =
    L.superpose
      [
        make_image_background 1420 720
          "assets/background_images/driving_through_woods2.png";
        rline1;
        rline2;
        rline3;
        rline4;
      ]
  in

  let _ =
    Timeout.add 9000 (fun () ->
        Mixer.close make_initial_sound;
        transition "IntroThree" true)
  in
  prep_board global

let intro_one () =
  let initial_sound = Mixer.init () in

  let make_initial_sound = Mixer.create_mixer initial_sound in
  let sound_effect =
    Mixer.load_chunk make_initial_sound "assets/audio/driving.wav"
  in

  Mixer.unpause make_initial_sound;
  let _ = Mixer.play_chunk make_initial_sound sound_effect in

  let line1 = "After a terrible day at work" in
  let line2 = "locked in a heated argument with your boss," in
  let line3 =
    "you're on your way back home thinking the day couldn't possibly get any \
     worse."
  in
  let rline1 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line1 |> L.resident
  in
  let rline2 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line2 |> L.resident
  in
  let rline3 =
    W.label ~size:18 ~fg:Draw.(opaque (find_color "white")) line3 |> L.resident
  in

  L.setx rline1 400;
  L.sety rline1 250;
  L.setx rline2 400;
  L.sety rline2 300;
  L.setx rline3 400;
  L.sety rline3 350;

  let global =
    L.superpose
      [
        make_image_background 1420 720
          "assets/background_images/driving_through_woods.png";
        rline1;
        rline2;
        rline3;
      ]
  in

  let _ =
    Timeout.add 5000 (fun () ->
        Mixer.close make_initial_sound;
        transition "IntroTwo" true)
  in

  prep_board global

let home_page () =
  let title =
    W.label ~size:50
      ~fg:(Draw.opaque (255, 255, 255))
      "Welcome to the 2D Escape Room!"
  in
  let contain_title = L.resident title in
  let start_button =
    L.resident
      (W.button ~border_radius:10
         ~fg:(Draw.opaque (Draw.find_color "green"))
         ~action:(fun _ ->
           add_tool "red paper"
             "It is a red piece of paper that has the number '58' on it.";
           room := "IntroOne";
           T.push_quit ())
         ~bg_on:(Style.color_bg (Draw.opaque (Draw.find_color "grey")))
         ~bg_off:(Style.color_bg (Draw.opaque (Draw.find_color "grey")))
         ~bg_over:(Some (Style.color_bg (Draw.opaque (Draw.find_color "grey"))))
         "Start")
  in
  let quit_button =
    L.resident
      (W.button ~border_radius:10
         ~fg:(Draw.opaque (205, 77, 81))
         ~bg_on:(Style.color_bg (Draw.opaque (Draw.find_color "grey")))
         ~bg_off:(Style.color_bg (Draw.opaque (Draw.find_color "grey")))
         ~bg_over:(Some (Style.color_bg (Draw.opaque (Draw.find_color "grey"))))
         ~action:(transition "EXITED") "Quit")
  in

  button_dimension contain_title 300 300 900 200;
  button_dimension start_button 750 750 80 100;
  button_dimension quit_button 750 900 80 100;

  let layout =
    L.superpose
      [
        make_image_background 1600 1400
          "assets/background_images/3110_Final_Project.png";
        contain_title;
        start_button;
        quit_button;
      ]
  in

  L.slide_in ~duration:1000 ~from:Left contain_title;

  prep_board layout

(**When ever you added a new function that represents a wall, make sure to add
   it here. *)
let rec hub () =
  (if !in_inventory = true then display_inventory ()
   else
     match !room with
     | "" -> home_page ()
     | "IntroZero" -> intro_zero ()
     | "IntroOne" -> intro_one ()
     | "IntroTwo" -> intro_two ()
     | "IntroThree" -> intro_three ()
     | "IntroFour" -> intro_four ()
     | "IntroFive" -> intro_five ()
     | "MainN" -> room_one_wall_north ()
     | "MainW" -> room_one_wall_west ()
     | "MainS" -> room_one_wall_south ()
     | "MainE" -> room_one_wall_east ()
     | "CircuitN" -> room_two_wall_north ()
     | "CircuitW" -> room_two_wall_west ()
     | "CircuitS" -> room_two_wall_south ()
     | "CircuitE" -> room_two_wall_east ()
     | "VaultN" -> room_three_wall_north ()
     | "VaultE" -> room_three_wall_east ()
     | "VaultS" -> room_three_wall_south ()
     | "VaultW" -> room_three_wall_west ()
     | "CandlesN" -> room_four_wall_north ()
     | "CandlesE" -> room_four_wall_east ()
     | "CandlesS" -> room_four_wall_south ()
     | "CandlesW" -> room_four_wall_west ()
     | "PaintingN" -> room_five_wall_north ()
     | "PaintingE" -> room_five_wall_east ()
     | "PaintingS" -> room_five_wall_south ()
     | "PaintingW" -> room_five_wall_west ()
     | "LoopN" -> room_six_wall_north ()
     | "LoopE" -> room_six_wall_east ()
     | "LoopS" -> room_six_wall_south ()
     | "LoopW" -> room_six_wall_west ()
     | "Loop2N" -> room_seven_wall_north ()
     | "Loop2E" -> room_seven_wall_east ()
     | "Loop2S" -> room_seven_wall_south ()
     | "Loop2W" -> room_seven_wall_west ()
     | "RiddleN" -> room_eight_wall_north ()
     | "RiddleE" -> room_eight_wall_east ()
     | "RiddleS" -> room_eight_wall_south ()
     | "RiddleW" -> room_eight_wall_west ()
     | "SolutionN" -> room_nine_wall_north ()
     | "SolutionE" -> room_nine_wall_east ()
     | "SolutionS" -> room_nine_wall_south ()
     | "SolutionW" -> room_nine_wall_west ()
     | "Outro" -> outro ()
     | "EXITED" -> ()
     | _ -> failwith ("Cannot find room " ^ !room));
  if !room = "EXITED" then () else hub ()

let _ = hub ()
let _ = quit ()
