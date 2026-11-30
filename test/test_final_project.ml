open OUnit2
open Final_project

let interactable_tests =
  [
    ( "create test" >:: fun _ ->
      let door = Interactable.create 10 20 100 200 "door" "A wooden door." in
      assert_equal (10, 20) (Interactable.get_coords door);
      assert_equal (100, 200) (Interactable.get_dimensions door);
      assert_equal "door" (Interactable.get_id door);
      assert_equal "A wooden door." (Interactable.get_description door) );
    ( "set_description test" >:: fun _ ->
      let i = Interactable.create 10 20 100 200 "button" "Not Pressed" in
      Interactable.set_description i "Pressed";
      assert_equal "Pressed" (Interactable.get_description i) );
  ]

let test_tool name =
  let i =
    Interactable.create 0 0 1 1 (name ^ "_id") ("Description of " ^ name)
  in
  Tool.create name i

let inventory_tests =
  [
    ( "empty inventory has no tools" >:: fun _ ->
      let inventory = Inventory.empty in
      assert_equal None (Inventory.get_tool inventory "hammer");
      assert_equal "" (Inventory.to_string inventory) );
    ( "add_tools adds tool to inventory" >:: fun _ ->
      let tool = test_tool "screwdriver" in
      let inventory = Inventory.add_tool Inventory.empty tool in
      match Inventory.get_tool inventory "screwdriver" with
      | Some t -> assert_equal "screwdriver" (Tool.get_name t)
      | None -> assert_failure "Tool not found" );
    ( "get_tool returns None for nonexistent" >:: fun _ ->
      let tool = test_tool "screwdriver" in
      let inventory = Inventory.add_tool Inventory.empty tool in
      assert_equal None (Inventory.get_tool inventory "hammer") );
    ( "to_string lists all tools" >:: fun _ ->
      let tool1 = test_tool "screwdriver" in
      let tool2 = test_tool "wrench" in
      let inventory =
        Inventory.add_tool (Inventory.add_tool Inventory.empty tool1) tool2
      in
      let str = Inventory.to_string inventory in
      assert_bool "Both tool contained:"
        (String.contains str 's' && String.contains str 'w') );
  ]

let tool_tests =
  [
    ( "create test" >:: fun _ ->
      let tool = test_tool "hammer" in
      assert_equal "hammer" (Tool.get_name tool);
      assert_equal "Description of hammer"
        (Interactable.get_description (Tool.get_interactable tool)) );
    ( "test description change" >:: fun _ ->
      let i = Interactable.create 0 0 1 1 "hammer_id" "Old description" in
      let tool = Tool.create "hammer" i in
      Interactable.set_description i "New description";
      assert_equal "New description"
        (Interactable.get_description (Tool.get_interactable tool)) );
    ( "is_in_inventory false test" >:: fun _ ->
      let tool = test_tool "hammer" in
      assert_equal false (Tool.is_in_inventory tool) );
  ]

let puzzle_tests =
  [
    ( "create test" >:: fun _ ->
      let i = Interactable.create 0 0 10 10 "puzzle1" "Locked box" in
      let puzzle = Puzzle.create "box" i "123" in
      assert_equal "box" (Puzzle.get_name puzzle);
      assert_equal "Locked box" (Puzzle.get_description puzzle);
      assert_equal false (Puzzle.is_solved puzzle) );
    ( "solve test successful" >:: fun _ ->
      let i = Interactable.create 0 0 10 10 "lock" "Locked" in
      let puzzle = Puzzle.create "lock" i "123" in
      assert_equal true (Puzzle.try_solve "123" puzzle "Unlocked");
      assert_equal true (Puzzle.is_solved puzzle);
      assert_equal "Unlocked" (Puzzle.get_description puzzle) );
    ( "solve test unsuccessful" >:: fun _ ->
      let i = Interactable.create 0 0 10 10 "lock" "Locked" in
      let puzzle = Puzzle.create "lock" i "123" in
      assert_equal false (Puzzle.try_solve "234" puzzle "Unlocked");
      assert_equal false (Puzzle.is_solved puzzle);
      assert_equal "Locked" (Puzzle.get_description puzzle) );
  ]

let test_puzzle name solution desc =
  let i = Interactable.create 0 0 1 1 (name ^ "_id") desc in
  Puzzle.create name i solution

let test_interactable id desc = Interactable.create 1 1 1 1 id desc

let wall_tests =
  [
    ( "add_tool, get_tool test" >:: fun _ ->
      let tool = test_tool "hammer" in
      let wall = Wall.add_tool Wall.empty tool in
      match Wall.get_tool wall "hammer" with
      | Some t -> assert_equal "hammer" (Tool.get_name t)
      | None -> assert_failure "Not found" );
    ( "get_tool empty test" >:: fun _ ->
      assert_equal None (Wall.get_tool Wall.empty "anything") );
    ( "get_tool multiple test" >:: fun _ ->
      let tool1 = test_tool "hammer" in
      let tool2 = test_tool "wrench" in
      let wall0 = Wall.add_tool Wall.empty tool1 in
      let wall1 = Wall.add_tool wall0 tool2 in
      match Wall.get_tool wall1 "hammer" with
      | Some tool -> assert_equal "hammer" (Tool.get_name tool)
      | None -> assert_failure "Not found" );
    ( "remove_tool basic test" >:: fun _ ->
      let tool = test_tool "hammer" in
      let wall1 = Wall.add_tool Wall.empty tool in
      let wall2 = Wall.remove_tool wall1 "hammer" in
      assert_equal None (Wall.get_tool wall2 "hammer") );
    ( "remove_tool middle test" >:: fun _ ->
      let tool1 = test_tool "hammer" in
      let tool2 = test_tool "flathead" in
      let wall1 = Wall.add_tool Wall.empty tool1 in
      let wall2 = Wall.add_tool wall1 tool2 in
      let wall3 = Wall.remove_tool wall2 "hammer" in
      assert_equal None (Wall.get_tool wall3 "hammer");
      assert_equal (Some "flathead")
        (Option.map Tool.get_name (Wall.get_tool wall3 "flathead")) );
    ( "add_puzzle, get_puzzle test" >:: fun _ ->
      let puzzle = test_puzzle "lock" "123" "Locked lock" in
      let wall = Wall.add_puzzle Wall.empty puzzle in
      match Wall.get_puzzle wall "lock" with
      | Some p -> assert_equal "lock" (Puzzle.get_name p)
      | None -> assert_failure "Not found" );
    ( "get_puzzle None test" >:: fun _ ->
      assert_equal None (Wall.get_puzzle Wall.empty "nonexistent puzzle") );
    ( "get_puzzle recursive" >:: fun _ ->
      let puzzle1 = test_puzzle "safe" "000" "locked" in
      let puzzle2 = test_puzzle "zipper" "123" "zipped" in
      let wall0 = Wall.add_puzzle Wall.empty puzzle1 in
      let wall1 = Wall.add_puzzle wall0 puzzle2 in
      match Wall.get_puzzle wall1 "safe" with
      | Some puzzle -> assert_equal "safe" (Puzzle.get_name puzzle)
      | None -> assert_failure "Not found" );
    ( "add_interactable, get_interactable test" >:: fun _ ->
      let inter = test_interactable "door" "wooden door" in
      let wall = Wall.add_interactable Wall.empty inter in
      match Wall.get_interactable wall "door" with
      | Some i -> assert_equal "door" (Interactable.get_id i)
      | None -> assert_failure "Not found" );
    ( "get_interactable None test" >:: fun _ ->
      assert_equal None (Wall.get_interactable Wall.empty "nonexistent_id") );
    ( "get_interactable recursive test" >:: fun _ ->
      let interactable1 = test_interactable "button" "secret button" in
      let interactable2 = test_interactable "lever" "secret lever" in
      let wall0 = Wall.add_interactable Wall.empty interactable1 in
      let wall1 = Wall.add_interactable wall0 interactable2 in
      match Wall.get_interactable wall1 "button" with
      | Some interactable ->
          assert_equal "button" (Interactable.get_id interactable)
      | None -> assert_failure "Not found" );
    ( "add_connection, get_connection test" >:: fun _ ->
      let wall = Wall.add_connection Wall.empty "secret_room" in
      let connections = Wall.get_connections wall in
      assert_bool "Contains secret_room" (List.mem "secret_room" connections) );
  ]

let test_wall name = Wall.add_tool Wall.empty (test_tool name)

let room_tests =
  [
    ( "empty room test" >:: fun _ ->
      let room = Room.empty in
      assert_equal 0 (Room.get_direction room) );
    ( "look_left test" >:: fun _ ->
      let room0 = Room.empty in
      let room1 = Room.look_left room0 in
      let room2 = Room.look_left room1 in
      let room3 = Room.look_left room2 in
      let room4 = Room.look_left room3 in
      assert_equal 0 (Room.get_direction room0);
      assert_equal 3 (Room.get_direction room1);
      assert_equal 2 (Room.get_direction room2);
      assert_equal 1 (Room.get_direction room3);
      assert_equal 0 (Room.get_direction room4) );
    ( "look_right test" >:: fun _ ->
      let room0 = Room.empty in
      let room1 = Room.look_right room0 in
      let room2 = Room.look_right room1 in
      let room3 = Room.look_right room2 in
      let room4 = Room.look_right room3 in
      assert_equal 0 (Room.get_direction room0);
      assert_equal 1 (Room.get_direction room1);
      assert_equal 2 (Room.get_direction room2);
      assert_equal 3 (Room.get_direction room3);
      assert_equal 0 (Room.get_direction room4) );
    ( "get_wall returns correct wall test" >:: fun _ ->
      let wall0 = test_wall "front" in
      let wall1 = test_wall "right" in
      let wall2 = test_wall "back" in
      let wall3 = test_wall "left" in
      let room0 = Room.set_wall ~direction:0 Room.empty wall0 in
      let room1 = Room.set_wall ~direction:1 room0 wall1 in
      let room2 = Room.set_wall ~direction:2 room1 wall2 in
      let room3 = Room.set_wall ~direction:3 room2 wall3 in
      let w0 = Room.get_wall ~direction:0 room3 in
      let w1 = Room.get_wall ~direction:1 room3 in
      let w2 = Room.get_wall ~direction:2 room3 in
      let w3 = Room.get_wall ~direction:3 room3 in
      assert_equal (Some "front")
        (Option.map Tool.get_name (Wall.get_tool w0 "front"));
      assert_equal (Some "right")
        (Option.map Tool.get_name (Wall.get_tool w1 "right"));
      assert_equal (Some "back")
        (Option.map Tool.get_name (Wall.get_tool w2 "back"));
      assert_equal (Some "left")
        (Option.map Tool.get_name (Wall.get_tool w3 "left")) );
    ( "set_wall without manually setting direction test" >:: fun _ ->
      let wall = test_wall "default" in
      let room0 = Room.set_direction Room.empty 2 in
      let room1 = Room.set_wall room0 wall in
      let wall = Room.get_wall ~direction:2 room1 in
      assert_equal (Some "default")
        (Option.map Tool.get_name (Wall.get_tool wall "default")) );
    ( "get_wall without direction test" >:: fun _ ->
      let wall = test_wall "test" in
      let room0 = Room.set_direction Room.empty 1 in
      let room1 = Room.set_wall ~direction:1 room0 wall in
      let wall = Room.get_wall room1 in
      assert_equal (Some "test")
        (Option.map Tool.get_name (Wall.get_tool wall "test")) );
  ]

let test_suite =
  "Escape Room Test Suite"
  >::: [
         "Interactable" >::: interactable_tests;
         "Inventory" >::: inventory_tests;
         "Tool" >::: tool_tests;
         "Puzzle" >::: puzzle_tests;
         "Wall" >::: wall_tests;
         "Room" >::: room_tests;
       ]

let () = run_test_tt_main test_suite
