(* Edge cases for the turn engine that cross into Board and Deck: three doubles,
   Get Out of Jail Free returning to its deck, bankruptcy partway through a
   payment, repairs, and rent on a built street.

   Every test uses this 10-square board, written inline:

   0 Go | 1 Red A ($60, rent 4, house $50, rents 20/60/180/320/450) | 2 Red B
   ($60, rent 2, house $50, rents 10/30/90/160/250) | 3 Chance | 4 Jail | 5 Free
   Parking | 6 Free Parking | 7 Go to Jail | 8 Mansion ($1000, rent 2000; it is
   a one-square group, so its owner always holds the set and charges 4000) | 9
   Free Parking

   Expected numbers are worked out by hand from that layout. *)

open OUnit2
open Monopoly

let board =
  match
    Board.of_string
      {|{"squares":[
        {"name":"Go","kind":"go"},
        {"name":"Red A","kind":"property","group":"red","price":60,"rent":4,
         "house_cost":50,"house_rents":[20,60,180,320,450]},
        {"name":"Red B","kind":"property","group":"red","price":60,"rent":2,
         "house_cost":50,"house_rents":[10,30,90,160,250]},
        {"name":"Chance","kind":"chance"},
        {"name":"Jail","kind":"jail"},
        {"name":"Free Parking","kind":"free_parking"},
        {"name":"Free Parking","kind":"free_parking"},
        {"name":"Go to Jail","kind":"go_to_jail"},
        {"name":"Mansion","kind":"property","group":"gold","price":1000,"rent":2000},
        {"name":"Free Parking","kind":"free_parking"}
      ]}|}
  with
  | Ok b -> b
  | Error e -> failwith e

(** Decks whose Chance pile holds exactly [chance_effect]. Community Chest is
    never landed on, so it holds one harmless card. *)
let decks chance_effect =
  match
    Deck.of_string ~squares:10
      (Printf.sprintf
         {|{ "chance": [ { "text": "the card", "effect": %s } ],
             "community_chest": [ { "text": "unused", "effect": { "kind": "collect", "amount": 1 } } ] }|}
         chance_effect)
  with
  | Ok d -> d
  | Error e -> failwith e

let two = [ ("a", "Alex"); ("b", "Blake") ]
let three = [ ("a", "Alex"); ("b", "Blake"); ("c", "Casey") ]

let ok = function
  | Ok g -> g
  | Error e -> assert_failure ("unexpected error: " ^ e)

let find g id = List.find (fun (p : Game.player) -> p.id = id) (Game.players g)
let cash g id = (find g id).cash
let position g id = (find g id).position
let pp_int = string_of_int
let current_id g = (Game.current g).id

(** Roll for the current player, failing the test on any error. *)
let roll d g = ok (Game.roll d g)

(** Alex owns both reds with a hotel on Red A and 4 houses on Red B. It is
    Alex's turn, waiting to roll, on square 2. Blake is on Go.

    Alex: 0 -(5,6)-> 1 buy, Blake 0 -(2,3)-> 5, Alex 1 -(5,6)-> 2 buy, Blake 5
    -(2,3)-> 0. Alex passed Go twice: 1500 + 400 - 120 = 1780, then builds 9
    times at $50: 1780 - 450 = 1330. *)
let built ?decks () =
  let g = Game.create ?decks board two in
  let g = ok (Game.buy (roll (5, 6) g)) in
  let g = roll (2, 3) g in
  let g = ok (Game.buy (roll (5, 6) g)) in
  let g = roll (2, 3) g in
  (* Build evenly: 1, 2, 1, 2, ... until Red A has a hotel and Red B has 4. *)
  List.fold_left
    (fun g i -> ok (Game.build i g))
    g
    [ 1; 2; 1; 2; 1; 2; 1; 2; 1 ]

let built_tests =
  [
    ( "setup: hotel on Red A, 4 houses on Red B, Alex has $1330" >:: fun _ ->
      let g = built () in
      assert_equal "a" (current_id g);
      assert_equal Game.Awaiting_roll (Game.phase g);
      assert_equal 5 (Game.houses_at g 1) ~printer:pp_int;
      assert_equal 4 (Game.houses_at g 2) ~printer:pp_int;
      assert_equal 1330 (cash g "a") ~printer:pp_int );
    ( "a sixth build on a hotel is refused" >:: fun _ ->
      (* Red B gets its hotel too; then neither street can take more. *)
      let g = ok (Game.build 2 (built ())) in
      assert_equal 5 (Game.houses_at g 2) ~printer:pp_int;
      assert_bool "built past a hotel on Red A"
        (Result.is_error (Game.build 1 g));
      assert_bool "built past a hotel on Red B"
        (Result.is_error (Game.build 2 g)) );
    ( "rent on a hotel is the hotel rent, not doubled base" >:: fun _ ->
      (* Alex 2 -(1,2)-> 5; Blake 0 -(5,6)-> 1, which has a hotel. *)
      let g = roll (1, 2) (built ()) in
      let g = roll (5, 6) g in
      assert_equal
        (Game.Awaiting_rent { square = 1; owner = "a"; amount = 450 })
        (Game.phase g);
      let blake = cash g "b" and alex = cash g "a" in
      let g = ok (Game.pay g) in
      assert_equal (blake - 450) (cash g "b") ~printer:pp_int;
      assert_equal (alex + 450) (cash g "a") ~printer:pp_int );
    ( "rent on 4 houses is the 4-house rent" >:: fun _ ->
      (* Alex 2 -(1,2)-> 5; Blake 0 -(6,6)-> 2, which has 4 houses ($160). *)
      let g = roll (1, 2) (built ()) in
      let g = roll (6, 6) g in
      assert_equal
        (Game.Awaiting_rent { square = 2; owner = "a"; amount = 160 })
        (Game.phase g) );
    ( "repairs charge per house and per hotel" >:: fun _ ->
      (* 4 houses x $40 + 1 hotel x $115 = $275. Alex 2 -(5,6)-> 3 passes Go. *)
      let decks =
        decks {|{ "kind": "repairs", "per_house": 40, "per_hotel": 115 }|}
      in
      let g = roll (5, 6) (built ~decks ()) in
      assert_equal 3 (position g "a") ~printer:pp_int;
      let g = ok (Game.ack_card ~dice:(fun () -> (1, 1)) g) in
      assert_equal (1330 + 200 - 275) (cash g "a") ~printer:pp_int;
      assert_equal "b" (current_id g) );
    ( "repairs with no buildings cost nothing" >:: fun _ ->
      let decks =
        decks {|{ "kind": "repairs", "per_house": 40, "per_hotel": 115 }|}
      in
      let g = Game.create ~decks board two in
      let g = roll (1, 2) g in
      let g = ok (Game.ack_card ~dice:(fun () -> (1, 1)) g) in
      assert_equal 1500 (cash g "a") ~printer:pp_int;
      assert_equal "b" (current_id g) );
  ]

let doubles_tests =
  [
    ( "three doubles in a row sends the player to jail" >:: fun _ ->
      (* 0 -(2,2)-> 4 Jail (visiting) -(2,2)-> 8 Mansion, pass -(2,2)-> jail. *)
      let g = Game.create board two in
      let g = roll (2, 2) g in
      assert_equal "a" (current_id g);
      let g = ok (Game.pass (roll (2, 2) g)) in
      assert_equal "a" (current_id g);
      let g = roll (2, 2) g in
      let alex = find g "a" in
      assert_bool "Alex should be in jail" alex.in_jail;
      assert_equal 4 alex.position ~printer:pp_int;
      assert_equal 1500 alex.cash ~printer:pp_int;
      assert_equal "b" (current_id g);
      assert_equal Game.Awaiting_roll (Game.phase g) );
    ( "two doubles then a non-double does not jail" >:: fun _ ->
      let g = Game.create board two in
      let g = roll (2, 2) g in
      let g = ok (Game.pass (roll (2, 2) g)) in
      let g = roll (1, 2) g in
      assert_bool "Alex should not be in jail" (not (find g "a").in_jail);
      assert_equal 1 (position g "a") ~printer:pp_int );
    ( "the doubles streak resets on the next turn" >:: fun _ ->
      (* Alex: two doubles, then 8 -(1,2)-> 1, buys. Blake 0 -(2,3)-> 5. If
         Alex's streak carried over, the next double would be the third. Alex 1
         -(1,1)-> 3 Chance (no deck), and gets another roll instead. *)
      let g = Game.create board two in
      let g = roll (2, 2) g in
      let g = ok (Game.pass (roll (2, 2) g)) in
      let g = ok (Game.buy (roll (1, 2) g)) in
      let g = roll (2, 3) g in
      let g = roll (1, 1) g in
      assert_bool "Alex should not be in jail" (not (find g "a").in_jail);
      assert_equal 3 (position g "a") ~printer:pp_int;
      assert_equal "a" (current_id g);
      assert_equal Game.Awaiting_roll (Game.phase g) );
  ]

let jail_card_tests =
  [
    ( "a used Get Out of Jail Free card goes back to its deck" >:: fun _ ->
      let g =
        Game.create
          ~decks:(decks {|{ "kind": "get_out_of_jail_free" }|})
          board two
      in
      (* Alex 0 -(1,2)-> 3 Chance and keeps the only card. *)
      let g = ok (Game.ack_card ~dice:(fun () -> (1, 1)) (roll (1, 2) g)) in
      assert_equal 1 (List.length (Game.held_cards g "a")) ~printer:pp_int;
      (* Blake 0 -(1,2)-> 3 Chance: the deck is empty while Alex holds it. *)
      let g = roll (1, 2) g in
      assert_equal "a" (current_id g);
      assert_equal Game.Awaiting_roll (Game.phase g);
      (* Alex 3 -(1,3)-> 7 Go to Jail. Blake 3 -(2,3)-> 8 Mansion, pass. *)
      let g = roll (1, 3) g in
      assert_bool "Alex should be in jail" (find g "a").in_jail;
      let g = ok (Game.pass (roll (2, 3) g)) in
      assert_equal Game.Awaiting_jail (Game.phase g);
      let g = ok (Game.use_jail_card g) in
      assert_equal [] (Game.held_cards g "a");
      assert_bool "Alex should be out of jail" (not (find g "a").in_jail);
      (* Alex 4 -(2,3)-> 9. Blake 8 -(2,3)-> 3 Chance draws the card again. *)
      let g = roll (2, 3) g in
      let g = roll (2, 3) g in
      match Game.phase g with
      | Game.Awaiting_card { deck = Game.Chance; card } ->
          assert_equal Deck.Get_out_of_jail_free card.action
      | _ -> assert_failure "Blake should have drawn the returned card" );
    ( "using a jail card without holding one is an error" >:: fun _ ->
      let g = Game.create board two in
      (* Alex 0 -(3,4)-> 7 Go to Jail. Blake 0 -(2,3)-> 5. *)
      let g = roll (2, 3) (roll (3, 4) g) in
      assert_equal Game.Awaiting_jail (Game.phase g);
      assert_bool "should be an error" (Result.is_error (Game.use_jail_card g))
    );
    ( "a bankrupt player's held cards are released" >:: fun _ ->
      (* Alex keeps the card, Blake buys the Mansion, Alex lands on it and
         cannot pay $4000, so Alex no longer holds the card. *)
      let g =
        Game.create
          ~decks:(decks {|{ "kind": "get_out_of_jail_free" }|})
          board two
      in
      let g = ok (Game.ack_card ~dice:(fun () -> (1, 1)) (roll (1, 2) g)) in
      (* Blake 0 -(3,5)-> 8 Mansion, buys. Alex 3 -(2,3)-> 8, owes $4000. *)
      let g = ok (Game.buy (roll (3, 5) g)) in
      let g = roll (2, 3) g in
      let g = ok (Game.pay g) in
      assert_equal (Some "b") (Game.winner g);
      assert_equal [] (Game.held_cards g "a") );
  ]

let bankruptcy_tests =
  [
    ( "rent above a player's cash bankrupts them and pays the owner" >:: fun _ ->
      (* Alex 0 -(3,5)-> 8 Mansion, buys: $500 left. Blake 0 -(3,5)-> 8 owes
         $4000 (2000 doubled for the full set) with $1500 and nothing to
         sell. *)
      let g = Game.create board two in
      let g = ok (Game.buy (roll (3, 5) g)) in
      let g = roll (3, 5) g in
      assert_equal
        (Game.Awaiting_rent { square = 8; owner = "a"; amount = 4000 })
        (Game.phase g);
      let g = ok (Game.pay g) in
      assert_bool "Blake should be bankrupt" (find g "b").bankrupt;
      assert_equal 0 (cash g "b") ~printer:pp_int;
      assert_equal 2000 (cash g "a") ~printer:pp_int;
      assert_equal (Some "a") (Game.winner g);
      assert_equal (Game.Game_over "a") (Game.phase g) );
    ( "pay is refused while the debtor can still mortgage" >:: fun _ ->
      (* Alex 0 -(3,5)-> 8 Mansion, buys. Blake 0 -(5,6)-> 1 Red A, buys, so
         Blake has a deed to mortgage. Alex 8 -(2,3)-> 3 Chance (no deck). Blake
         1 -(3,4)-> 8 owes $4000 with $1640. *)
      let g = Game.create board two in
      let g = ok (Game.buy (roll (3, 5) g)) in
      let g = ok (Game.buy (roll (5, 6) g)) in
      let g = roll (2, 3) g in
      let g = roll (3, 4) g in
      assert_bool "should refuse to pay" (Result.is_error (Game.pay g));
      assert_bool "Blake should not be bankrupt" (not (find g "b").bankrupt) );
    ( "bankruptcy partway through paying each player" >:: fun _ ->
      (* Alex 0 -(1,2)-> 3 Chance: pay each player $1000. Blake is paid first,
         leaving $500, then Alex cannot pay Casey and has nothing to sell, so
         Casey takes the $500 and Alex is out. Two players remain. *)
      let g =
        Game.create
          ~decks:(decks {|{ "kind": "pay_each", "amount": 1000 }|})
          board three
      in
      let g = ok (Game.ack_card ~dice:(fun () -> (1, 1)) (roll (1, 2) g)) in
      assert_bool "Alex should be bankrupt" (find g "a").bankrupt;
      assert_equal 0 (cash g "a") ~printer:pp_int;
      assert_equal 2500 (cash g "b") ~printer:pp_int;
      assert_equal 2000 (cash g "c") ~printer:pp_int;
      assert_equal None (Game.winner g);
      assert_equal "b" (current_id g);
      assert_equal Game.Awaiting_roll (Game.phase g) );
    ( "a bankrupt player is skipped in turn order" >:: fun _ ->
      let g =
        Game.create
          ~decks:(decks {|{ "kind": "pay_each", "amount": 1000 }|})
          board three
      in
      let g = ok (Game.ack_card ~dice:(fun () -> (1, 1)) (roll (1, 2) g)) in
      (* Blake 0 -(2,3)-> 5, Casey 0 -(2,3)-> 5, then back to Blake. *)
      let g = roll (2, 3) (roll (2, 3) g) in
      assert_equal "b" (current_id g) );
  ]

let () =
  run_test_tt_main
    ("Game edge-case tests"
    >::: List.concat
           [ built_tests; doubles_tests; jail_card_tests; bankruptcy_tests ])
