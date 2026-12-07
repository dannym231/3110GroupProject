(* Tests for Deck: loading, validation, drawing, and shuffling.

   Expected values come from data/cards.json, counted by hand:
   - Chance has 16 cards: 2 nearest-railroad, 1 nearest-utility, 1 Get Out of
     Jail Free; its first card is "Advance to Boardwalk" (square 39).
   - Community Chest has 16 cards, 1 Get Out of Jail Free (the 5th card); its
     first card is "Advance to Go" (square 0), and its birthday card collects
     $10 from each player. *)

open OUnit2
open Monopoly

let chance, chest =
  match Deck.load "../data/cards.json" with
  | Ok decks -> decks
  | Error e -> failwith ("could not load cards: " ^ e)

let pp_int = string_of_int
let effects d = List.map (fun (c : Deck.card) -> c.action) (Deck.cards d)
let count p d = List.length (List.filter p (effects d))

(** Draw [n] cards in a row, returning them in order and the deck after. *)
let draw_n n d =
  let rec go n d acc =
    if n = 0 then (List.rev acc, d)
    else
      let c, d = Deck.draw d in
      go (n - 1) d (c :: acc)
  in
  go n d []

let accepts name json =
  name >:: fun _ ->
  match Deck.of_string json with
  | Ok _ -> ()
  | Error e -> assert_failure ("expected Ok, got Error: " ^ e)

let rejects name json =
  name >:: fun _ ->
  match Deck.of_string json with
  | Ok _ -> assert_failure "expected Error, got Ok"
  | Error _ -> ()

(** A file whose Community Chest is valid and whose Chance deck holds the given
    cards, so each malformed case only describes what it is testing. *)
let with_chance cards =
  {|{ "community_chest": [ { "text": "ok", "effect": { "kind": "collect", "amount": 1 } } ], "chance": [ |}
  ^ cards ^ " ] }"

let card a = Printf.sprintf {|{ "text": "t", "effect": %s }|} a

let real_deck_tests =
  [
    ( "both decks have 16 cards" >:: fun _ ->
      assert_equal 16 (Deck.size chance) ~printer:pp_int;
      assert_equal 16 (Deck.size chest) ~printer:pp_int );
    ( "Chance starts with Advance to Boardwalk" >:: fun _ ->
      let top, _ = Deck.draw chance in
      assert_equal (Deck.Move_to 39) top.action;
      assert_equal "Advance to Boardwalk." top.text ~printer:Fun.id );
    ( "Chance has 2 nearest-railroad cards and 1 nearest-utility" >:: fun _ ->
      assert_equal 2
        (count (( = ) (Deck.Nearest Deck.Nearest_railroad)) chance)
        ~printer:pp_int;
      assert_equal 1
        (count (( = ) (Deck.Nearest Deck.Nearest_utility)) chance)
        ~printer:pp_int );
    ( "each deck has exactly one Get Out of Jail Free card" >:: fun _ ->
      assert_equal 1 (count (( = ) Deck.Get_out_of_jail_free) chance) ~printer:pp_int;
      assert_equal 1 (count (( = ) Deck.Get_out_of_jail_free) chest) ~printer:pp_int );
    ( "each deck has one Go to Jail card" >:: fun _ ->
      assert_equal 1 (count (( = ) Deck.Go_to_jail) chance) ~printer:pp_int;
      assert_equal 1 (count (( = ) Deck.Go_to_jail) chest) ~printer:pp_int );
    ( "Chance repairs are $25 per house and $100 per hotel" >:: fun _ ->
      assert_bool "missing"
        (List.mem (Deck.Repairs { per_house = 25; per_hotel = 100 }) (effects chance)) );
    ( "Community Chest has the $10 birthday card" >:: fun _ ->
      assert_bool "missing" (List.mem (Deck.Collect_from_each 10) (effects chest)) );
    ( "Chance has go back 3 spaces" >:: fun _ ->
      assert_bool "missing" (List.mem (Deck.Move_by (-3)) (effects chance)) );
  ]

let draw_tests =
  [
    ( "drawing moves the top card to the bottom" >:: fun _ ->
      let top, rest = Deck.draw chance in
      assert_equal 16 (Deck.size rest) ~printer:pp_int;
      assert_equal top (List.nth (Deck.cards rest) 15) );
    ( "draws follow file order without a shuffle" >:: fun _ ->
      let drawn, _ = draw_n 16 chance in
      assert_equal (Deck.cards chance) drawn );
    ( "Get Out of Jail Free leaves the deck when drawn" >:: fun _ ->
      (* It is the 5th Community Chest card. *)
      let drawn, after = draw_n 5 chest in
      assert_equal Deck.Get_out_of_jail_free (List.nth drawn 4).action;
      assert_equal 15 (Deck.size after) ~printer:pp_int;
      assert_equal 0 (count (( = ) Deck.Get_out_of_jail_free) after) ~printer:pp_int );
    ( "returning the card puts it on the bottom" >:: fun _ ->
      let drawn, after = draw_n 5 chest in
      let back = Deck.return_card (List.nth drawn 4) after in
      assert_equal 16 (Deck.size back) ~printer:pp_int;
      assert_equal Deck.Get_out_of_jail_free
        (List.nth (Deck.cards back) 15).action );
    ( "after a full pass the deck cycles to its first card" >:: fun _ ->
      let first, _ = Deck.draw chest in
      let _, after = draw_n 16 chest in
      let again, _ = Deck.draw after in
      assert_equal first again );
    ( "drawing from an empty deck is an error" >:: fun _ ->
      let _, only_jail_card =
        match Deck.of_string (with_chance (card {|{ "kind": "get_out_of_jail_free" }|})) with
        | Ok (c, _) -> Deck.draw c
        | Error e -> assert_failure e
      in
      assert_raises (Invalid_argument "Deck.draw: empty deck") (fun () ->
          Deck.draw only_jail_card) );
  ]

let shuffle_tests =
  [
    ( "the same seed gives the same order" >:: fun _ ->
      assert_equal
        (Deck.cards (Deck.shuffle ~seed:42 chance))
        (Deck.cards (Deck.shuffle ~seed:42 chance)) );
    ( "different seeds give different orders" >:: fun _ ->
      assert_bool "orders matched"
        (Deck.cards (Deck.shuffle ~seed:1 chance)
        <> Deck.cards (Deck.shuffle ~seed:2 chance)) );
    ( "shuffling keeps exactly the same cards" >:: fun _ ->
      let sorted d = List.sort compare (Deck.cards d) in
      assert_equal (sorted chance) (sorted (Deck.shuffle ~seed:7 chance)) );
  ]

let parse_tests =
  [
    accepts "a one-card deck is valid" (with_chance (card {|{ "kind": "pay", "amount": 5 }|}));
    accepts "move_by may be negative"
      (with_chance (card {|{ "kind": "move_by", "spaces": -3 }|}));
    accepts "move_to the last square is valid"
      (with_chance (card {|{ "kind": "move_to", "square": 39 }|}));
    rejects "text that is not JSON" "not json";
    rejects "missing chance deck" {|{ "community_chest": [] }|};
    rejects "missing community chest deck"
      {|{ "chance": [ { "text": "t", "effect": { "kind": "go_to_jail" } } ] }|};
    rejects "empty chance deck" (with_chance "");
    rejects "deck is not a list"
      {|{ "chance": 5, "community_chest": [] }|};
    rejects "card without text" (with_chance {|{ "effect": { "kind": "go_to_jail" } }|});
    rejects "card without effect" (with_chance {|{ "text": "t" }|});
    rejects "unknown effect kind" (with_chance (card {|{ "kind": "teleport" }|}));
    rejects "negative collect" (with_chance (card {|{ "kind": "collect", "amount": -5 }|}));
    rejects "negative pay_each" (with_chance (card {|{ "kind": "pay_each", "amount": -1 }|}));
    rejects "amount given as a string"
      (with_chance (card {|{ "kind": "pay", "amount": "15" }|}));
    rejects "move_to past the last square"
      (with_chance (card {|{ "kind": "move_to", "square": 40 }|}));
    rejects "move_to a negative square"
      (with_chance (card {|{ "kind": "move_to", "square": -1 }|}));
    rejects "repairs missing per_hotel"
      (with_chance (card {|{ "kind": "repairs", "per_house": 25 }|}));
    rejects "unknown nearest target"
      (with_chance (card {|{ "kind": "nearest", "target": "airport" }|}));
    ( "a smaller board narrows the valid move_to squares" >:: fun _ ->
      match
        Deck.of_string ~squares:6 (with_chance (card {|{ "kind": "move_to", "square": 6 }|}))
      with
      | Ok _ -> assert_failure "expected Error"
      | Error _ -> () );
    ( "missing file is an Error, not an exception" >:: fun _ ->
      match Deck.load "no/such/cards.json" with
      | Ok _ -> assert_failure "expected Error"
      | Error _ -> () );
  ]

let goojf_count d = count (( = ) Deck.Get_out_of_jail_free) d

let edge_tests =
  [
    rejects "negative repairs per_house"
      (with_chance (card {|{ "kind": "repairs", "per_house": -25, "per_hotel": 100 }|}));
    rejects "negative repairs per_hotel"
      (with_chance (card {|{ "kind": "repairs", "per_house": 25, "per_hotel": -100 }|}));
    rejects "negative collect_from_each"
      (with_chance (card {|{ "kind": "collect_from_each", "amount": -10 }|}));
    rejects "move_by given as a float"
      (with_chance (card {|{ "kind": "move_by", "spaces": 1.5 }|}));
    rejects "move_by given as a string"
      (with_chance (card {|{ "kind": "move_by", "spaces": "3" }|}));
    rejects "nearest without a target" (with_chance (card {|{ "kind": "nearest" }|}));
    rejects "effect without a kind" (with_chance (card {|{ "amount": 5 }|}));
    rejects "top-level JSON that is not an object" {|[ 1, 2 ]|};
    ( "shuffling keeps exactly one Get Out of Jail Free card per deck" >:: fun _ ->
      List.iter
        (fun seed ->
          assert_equal 1 (goojf_count (Deck.shuffle ~seed chance)) ~printer:pp_int;
          assert_equal 1 (goojf_count (Deck.shuffle ~seed chest)) ~printer:pp_int)
        [ 0; 1; 7; 42; 3110 ] );
    ( "drawing all of Chance removes only its Get Out of Jail Free card" >:: fun _ ->
      let drawn, after = draw_n 16 chance in
      assert_equal (Deck.cards chance) drawn;
      assert_equal 15 (Deck.size after) ~printer:pp_int;
      assert_equal 0 (goojf_count after) ~printer:pp_int );
    ( "a deck keeps cycling after its Get Out of Jail Free card is held" >:: fun _ ->
      (* 15 cards remain, so drawing 15 more brings the first card back. *)
      let first, _ = Deck.draw chance in
      let _, after = draw_n 16 chance in
      let _, after = draw_n 15 after in
      let again, _ = Deck.draw after in
      assert_equal first again );
    ( "return_card rejects a card that is not Get Out of Jail Free" >:: fun _ ->
      let top, rest = Deck.draw chance in
      assert_raises
        (Invalid_argument "Deck.return_card: not a Get Out of Jail Free card")
        (fun () -> Deck.return_card top rest) );
    ( "return_card leaves the deck unchanged when it rejects a card" >:: fun _ ->
      let top, rest = Deck.draw chance in
      (try ignore (Deck.return_card top rest) with Invalid_argument _ -> ());
      assert_equal 16 (Deck.size rest) ~printer:pp_int );
  ]

let () =
  run_test_tt_main
    ("Deck tests"
    >::: List.concat
           [ real_deck_tests; draw_tests; shuffle_tests; parse_tests; edge_tests ])
