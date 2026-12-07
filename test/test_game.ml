open OUnit2
open Monopoly

(* A small 6-square board written inline, so the tests don't depend on reading
   data/board.json from disk: 0 Go | 1 Brown A ($60, rent 4) | 2 Brown B ($60,
   rent 2) 3 Chance | 4 Mansion ($2000, rent 100) | 5 Free Parking *)
let board =
  match
    Board.of_string
      {|{"squares":[
        {"name":"Go","kind":"go"},
        {"name":"Brown A","kind":"property","group":"brown","price":60,"rent":4},
        {"name":"Brown B","kind":"property","group":"brown","price":60,"rent":2},
        {"name":"Chance","kind":"chance"},
        {"name":"Mansion","kind":"property","group":"gold","price":2000,"rent":100},
        {"name":"Free Parking","kind":"free_parking"}
      ]}|}
  with
  | Ok b -> b
  | Error e -> failwith e

let new_game () = Game.create board [ ("a", "Alex"); ("b", "Blake") ]

(* Unwrap a result, failing the test with the error message if it's Error. *)
let ok = function
  | Ok g -> g
  | Error e -> assert_failure ("unexpected error: " ^ e)

let is_error = function
  | Ok _ -> false
  | Error _ -> true

let find g id = List.find (fun (p : Game.player) -> p.id = id) (Game.players g)
let cash g id = (find g id).cash
let position g id = (find g id).position
let pp_int = string_of_int

let tests =
  "game tests"
  >::: [
         ( "players start on Go with $1500" >:: fun _ ->
           let g = new_game () in
           assert_equal 0 (position g "a") ~printer:pp_int;
           assert_equal 1500 (cash g "a") ~printer:pp_int;
           assert_equal 1500 (cash g "b") ~printer:pp_int );
         ( "first player is Alex, waiting to roll" >:: fun _ ->
           let g = new_game () in
           assert_equal "a" (Game.current g).id;
           assert_equal Game.Awaiting_roll (Game.phase g) );
         ( "need at least two players" >:: fun _ ->
           assert_raises (Invalid_argument "Game.create: need two players")
             (fun () -> Game.create board [ ("a", "Alex") ]) );
         ( "roll 1+2 moves to square 3" >:: fun _ ->
           let g = ok (Game.roll (1, 2) (new_game ())) in
           assert_equal 3 (position g "a") ~printer:pp_int );
         ( "landing on an unowned property offers it" >:: fun _ ->
           (* 6 squares, so 3+4 = 7 wraps to square 1 *)
           let g = ok (Game.roll (3, 4) (new_game ())) in
           assert_equal (Game.Awaiting_buy 1) (Game.phase g) );
         ( "passing Go pays $200" >:: fun _ ->
           let g = ok (Game.roll (3, 4) (new_game ())) in
           assert_equal 1 (position g "a") ~printer:pp_int;
           assert_equal 1700 (cash g "a") ~printer:pp_int );
         ( "buying costs the price and records the owner" >:: fun _ ->
           let g = ok (Game.roll (3, 4) (new_game ())) in
           let g = ok (Game.buy g) in
           assert_equal 1640 (cash g "a") ~printer:pp_int;
           assert_equal (Some "a") (Game.owner g 1) );
         ( "buying ends the turn" >:: fun _ ->
           let g = ok (Game.buy (ok (Game.roll (3, 4) (new_game ())))) in
           assert_equal "b" (Game.current g).id;
           assert_equal Game.Awaiting_roll (Game.phase g) );
         ( "passing leaves the square unowned" >:: fun _ ->
           let g = ok (Game.pass (ok (Game.roll (3, 4) (new_game ())))) in
           assert_equal None (Game.owner g 1);
           assert_equal "b" (Game.current g).id );
         ( "landing on someone else's property charges rent" >:: fun _ ->
           (* Alex buys square 1; Blake rolls 3+4 and lands on it *)
           let g = ok (Game.buy (ok (Game.roll (3, 4) (new_game ())))) in
           let g = ok (Game.roll (3, 4) g) in
           assert_equal
             (Game.Awaiting_rent { square = 1; owner = "a"; amount = 4 })
             (Game.phase g) );
         ( "paying rent moves the money" >:: fun _ ->
           let g = ok (Game.buy (ok (Game.roll (3, 4) (new_game ())))) in
           let g = ok (Game.pay (ok (Game.roll (3, 4) g))) in
           (* Blake: 1500 + 200 (Go) - 4 rent; Alex: 1640 + 4 *)
           assert_equal 1696 (cash g "b") ~printer:pp_int;
           assert_equal 1644 (cash g "a") ~printer:pp_int );
         ( "can't buy what you can't afford" >:: fun _ ->
           (* 2+2 lands on the $2000 Mansion *)
           let g = ok (Game.roll (2, 2) (new_game ())) in
           assert_equal (Game.Awaiting_buy 4) (Game.phase g);
           assert_bool "buy should fail" (is_error (Game.buy g)) );
         ( "can't buy, pass, or pay before rolling" >:: fun _ ->
           let g = new_game () in
           assert_bool "buy" (is_error (Game.buy g));
           assert_bool "pass" (is_error (Game.pass g));
           assert_bool "pay" (is_error (Game.pay g)) );
         ( "can't roll twice in a row" >:: fun _ ->
           let g = ok (Game.roll (3, 4) (new_game ())) in
           assert_bool "second roll" (is_error (Game.roll (1, 1) g)) );
         ( "dice must be 1 to 6" >:: fun _ ->
           let g = new_game () in
           assert_bool "0" (is_error (Game.roll (0, 3) g));
           assert_bool "7" (is_error (Game.roll (7, 1) g)) );
         ( "a chance card waits until it is acknowledged" >:: fun _ ->
           let decks =
             match
               Deck.of_string ~squares:6
                 {|{"chance":[{"text":"Advance to Go. Collect $200.","effect":{"kind":"move_to","square":0}}],"community_chest":[{"text":"Bank error.","effect":{"kind":"collect","amount":1}}]}|}
             with
             | Ok decks -> decks
             | Error e -> failwith e
           in
           let g =
             Game.create ~decks board [ ("a", "Alex"); ("b", "Blake") ]
           in
           let drawn = ok (Game.roll (1, 2) g) in
           assert_equal 3 (position drawn "a") ~printer:pp_int;
           assert_equal "a" (Game.current drawn).id;
           (match Game.phase drawn with
           | Game.Awaiting_card { deck = Chance; card } ->
               assert_equal "Advance to Go. Collect $200." card.text
           | _ -> assert_failure "expected a Chance card");
           let g = ok (Game.ack_card ~dice:(fun () -> (1, 1)) drawn) in
           (* 3 -> 0 passes Go, so 1500 + 200. *)
           assert_equal 0 (position g "a") ~printer:pp_int;
           assert_equal 1700 (cash g "a") ~printer:pp_int;
           assert_equal "b" (Game.current g).id );
         ( "turns go Alex, Blake, Alex" >:: fun _ ->
           let g0 = new_game () in
           (* 2+3 lands on Free Parking, so the turn changes hands. *)
           let g1 = ok (Game.roll (2, 3) g0) in
           let g2 = ok (Game.roll (2, 3) g1) in
           assert_equal [ "a"; "b"; "a" ]
             (List.map (fun g -> (Game.current g).id) [ g0; g1; g2 ]) );
         ( "same seed gives the same rolls" >:: fun _ ->
           let r1 = Dice.roller ~seed:42 () and r2 = Dice.roller ~seed:42 () in
           let five r = List.init 5 (fun _ -> r ()) in
           assert_equal (five r1) (five r2) );
         ( "dice are always 1 to 6" >:: fun _ ->
           let r = Dice.roller ~seed:7 () in
           for _ = 1 to 1000 do
             let a, b = r () in
             assert_bool "in range" (a >= 1 && a <= 6 && b >= 1 && b <= 6)
           done );
         ( "players can trade without changing the turn" >:: fun _ ->
           let offer squares_from squares_to cash_from cash_to =
             {
               Game.from_player = "a";
               to_player = "b";
               offer_cash = cash_from;
               offer_squares = squares_from;
               request_cash = cash_to;
               request_squares = squares_to;
             }
           in
           let g = ok (Game.buy (ok (Game.roll (3, 4) (new_game ())))) in
           (* Blake's turn. Alex owns square 1 and still has the bought cash. *)
           assert_equal "b" (Game.current g).id;
           assert_equal Game.Awaiting_roll (Game.phase g);
           let proposed = ok (Game.propose_trade (offer [ 1 ] [] 40 10) g) in
           assert_equal "b" (Game.current proposed).id;
           assert_equal Game.Awaiting_roll (Game.phase proposed);
           assert_bool "pending" (Option.is_some (Game.pending_trade proposed));
           assert_bool "proposer cannot accept"
             (is_error (Game.accept_trade ~by:"a" proposed));
           let accepted = ok (Game.accept_trade ~by:"b" proposed) in
           assert_equal None (Game.pending_trade accepted);
           assert_equal (Some "b") (Game.owner accepted 1);
           assert_equal "b" (Game.current accepted).id;
           (* Alex passed Go (+200), bought for 60, paid 40, received 10. *)
           assert_equal
             (1700 - 60 - 40 + 10)
             (cash accepted "a") ~printer:pp_int;
           assert_equal (1500 + 40 - 10) (cash accepted "b") ~printer:pp_int );
         ( "a bad trade is refused and a decline clears it" >:: fun _ ->
           let g = new_game () in
           let offer =
             {
               Game.from_player = "a";
               to_player = "b";
               offer_cash = 25;
               offer_squares = [];
               request_cash = 0;
               request_squares = [];
             }
           in
           assert_bool "empty"
             (is_error (Game.propose_trade { offer with offer_cash = 0 } g));
           assert_bool "self"
             (is_error (Game.propose_trade { offer with to_player = "a" } g));
           assert_bool "broke"
             (is_error (Game.propose_trade { offer with offer_cash = 2000 } g));
           assert_bool "unowned"
             (is_error
                (Game.propose_trade { offer with offer_squares = [ 1 ] } g));
           let pending = ok (Game.propose_trade offer g) in
           assert_bool "already pending"
             (is_error (Game.propose_trade offer pending));
           assert_bool "stranger"
             (is_error (Game.decline_trade ~by:"nope" pending));
           let cleared = ok (Game.decline_trade ~by:"a" pending) in
           assert_equal None (Game.pending_trade cleared);
           assert_equal 1500 (cash cleared "a") ~printer:pp_int );
         ( "doubles roll again and the third sends the player to jail" >::
           fun _ ->
             let board =
               match
                 Board.of_string
                   {|{"squares":[
                     {"name":"Go","kind":"go"},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Jail","kind":"jail"}
                   ]}|}
               with
               | Ok b -> b
               | Error e -> failwith e
             in
             let g = Game.create board [ ("a", "Alex"); ("b", "Blake") ] in
             let g = ok (Game.roll (1, 1) g) in
             assert_equal "a" (Game.current g).id;
             assert_equal 2 (position g "a") ~printer:pp_int;
             let g = ok (Game.roll (1, 1) g) in
             assert_equal 4 (position g "a") ~printer:pp_int;
             let g = ok (Game.roll (1, 1) g) in
             assert_equal 5 (position g "a") ~printer:pp_int;
             assert_bool "in jail" (find g "a").in_jail;
             assert_equal "b" (Game.current g).id );
         ( "jail fine and a third missed roll" >:: fun _ ->
             let board =
               match
                 Board.of_string
                   {|{"squares":[
                     {"name":"Go","kind":"go"},
                     {"name":"Jail","kind":"jail"},
                     {"name":"Go to Jail","kind":"go_to_jail"},
                     {"name":"Free Parking","kind":"free_parking"}
                   ]}|}
               with
               | Ok b -> b
               | Error e -> failwith e
             in
             let roll a b g = ok (Game.roll (a, b) g) in
             let start () = Game.create board [ ("a", "Alex"); ("b", "Blake") ] in
             let waiting = roll 1 2 (roll 1 1 (start ())) in
             assert_equal Game.Awaiting_jail (Game.phase waiting);
             let freed = ok (Game.pay_fine waiting) in
             assert_equal 1450 (cash freed "a") ~printer:pp_int;
             assert_bool "left jail" (not (find freed "a").in_jail);
             assert_equal Game.Awaiting_roll (Game.phase freed);
             let g = roll 1 2 (roll 1 1 (start ())) in
             let g = roll 1 2 g in
             let g = roll 1 3 g in
             let g = roll 1 2 g in
             let g = roll 1 3 g in
             let g = roll 1 2 g in
             (* 1500 - 50 fine + 200 for passing Go. Blake passed Go twice. *)
             assert_equal 1650 (cash g "a") ~printer:pp_int;
             assert_equal 1900 (cash g "b") ~printer:pp_int;
             assert_equal 0 (position g "a") ~printer:pp_int;
             assert_bool "out" (not (find g "a").in_jail);
             assert_equal "b" (Game.current g).id );
         ( "one house changes the rent" >:: fun _ ->
             let board =
               match
                 Board.of_string
                   {|{"squares":[
                     {"name":"Go","kind":"go"},
                     {"name":"A","kind":"property","group":"brown","price":60,"rent":2,"house_cost":50,"house_rents":[10,30,90,160,250]},
                     {"name":"B","kind":"property","group":"brown","price":60,"rent":4,"house_cost":50,"house_rents":[20,60,180,320,450]},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Park","kind":"free_parking"}
                   ]}|}
               with
               | Ok b -> b
               | Error e -> failwith e
             in
             let roll a b g = ok (Game.roll (a, b) g) in
             let g = Game.create board [ ("a", "Alex"); ("b", "Blake") ] in
             let g = ok (Game.buy (roll 1 1 g)) in
             let g = ok (Game.buy (roll 2 3 g)) in
             let g = roll 1 2 g in
             let g = ok (Game.build 1 g) in
             let g = roll 2 4 g in
             let g = roll 1 3 g in
             assert_equal
               (Game.Awaiting_rent { square = 1; owner = "a"; amount = 10 })
               (Game.phase g) );
         ( "a mortgaged deed charges no rent" >:: fun _ ->
             let board =
               match
                 Board.of_string
                   {|{"squares":[
                     {"name":"Go","kind":"go"},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Lot","kind":"property","group":"red","price":100,"rent":10,"house_cost":50,"house_rents":[20,40,80,160,320]},
                     {"name":"Park","kind":"free_parking"}
                   ]}|}
               with
               | Ok b -> b
               | Error e -> failwith e
             in
             let g = Game.create board [ ("a", "Alex"); ("b", "Blake") ] in
             let g = ok (Game.buy (ok (Game.roll (1, 1) g))) in
             let g = ok (Game.mortgage 2 g) in
             let g = ok (Game.roll (1, 2) g) in
             let g = ok (Game.roll (1, 1) g) in
             assert_equal Game.Awaiting_roll (Game.phase g);
             assert_equal 1500 (cash g "b") ~printer:pp_int;
             assert_equal (Some "a") (Game.owner g 2) );
         ( "a short tax bankrupts the debtor" >:: fun _ ->
             let board =
               match
                 Board.of_string
                   {|{"squares":[
                     {"name":"Go","kind":"go"},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Tax","kind":"tax","amount":2000},
                     {"name":"Park","kind":"free_parking"}
                   ]}|}
               with
               | Ok b -> b
               | Error e -> failwith e
             in
             let g = Game.create board [ ("a", "Alex"); ("b", "Blake") ] in
             let g = ok (Game.roll (1, 1) g) in
             let g = ok (Game.pay g) in
             assert_equal (Some "b") (Game.winner g);
             assert_bool "bankrupt" (find g "a").bankrupt;
             assert_equal 0 (cash g "a") ~printer:pp_int;
             assert_equal 1500 (cash g "b") ~printer:pp_int );
         ( "the buy prompt uses the real rent" >:: fun _ ->
             let board =
               match
                 Board.of_string
                   {|{"squares":[
                     {"name":"Go","kind":"go"},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Reading","kind":"railroad","price":200},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Short Line","kind":"railroad","price":200}
                   ]}|}
               with
               | Ok b -> b
               | Error e -> failwith e
             in
             let g = Game.create board [ ("a", "Alex"); ("b", "Blake") ] in
             let g = ok (Game.buy (ok (Game.roll (1, 1) g))) in
             let g = ok (Game.roll (2, 3) g) in
             let state = Play.snapshot g in
             assert_equal
               (View_state.Buy_or_pass { square = 7; price = 200; rent = 50 })
               state.screen );
         ( "pay waits while a deed can still be mortgaged" >:: fun _ ->
             let board =
               match
                 Board.of_string
                   {|{"squares":[
                     {"name":"Go","kind":"go"},
                     {"name":"Park","kind":"free_parking"},
                     {"name":"Lot","kind":"property","group":"red","price":100,"rent":8},
                     {"name":"Tax","kind":"tax","amount":2000}
                   ]}|}
               with
               | Ok b -> b
               | Error e -> failwith e
             in
             let g = Game.create board [ ("a", "Alex"); ("b", "Blake") ] in
             let g = ok (Game.buy (ok (Game.roll (1, 1) g))) in
             let g = ok (Game.roll (2, 3) g) in
             assert_bool "must raise cash" (is_error (Game.pay g));
             let g = ok (Game.mortgage 2 g) in
             let g = ok (Game.pay g) in
             assert_equal (Some "b") (Game.winner g);
             assert_equal None (Game.owner g 2);
             assert_equal 0 (cash g "a") ~printer:pp_int );
       ]

let _ = run_test_tt_main tests
