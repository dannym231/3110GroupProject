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

(* A second 6-square board for tax and bankruptcy: 0 Go | 1 Free Parking |
   2 Shack B (brown, $60, rent 2) | 3 Income Tax ($100) | 4 Hotel (gold, $100,
   rent 900) | 5 Shack A (brown, $60, rent 4). Hotel is the only gold square,
   so whoever owns it holds the full set and its rent doubles to $1800, more
   than anyone starts with. Rolls avoid doubles unless a test is about them. *)
let tax_board =
  match
    Board.of_string
      {|{"squares":[
        {"name":"Go","kind":"go"},
        {"name":"Free Parking","kind":"free_parking"},
        {"name":"Shack B","kind":"property","group":"brown","price":60,"rent":2},
        {"name":"Income Tax","kind":"tax","amount":100},
        {"name":"Hotel","kind":"property","group":"gold","price":100,"rent":900},
        {"name":"Shack A","kind":"property","group":"brown","price":60,"rent":4}
      ]}|}
  with
  | Ok b -> b
  | Error e -> failwith e

let two () = Game.create tax_board [ ("a", "Alex"); ("b", "Blake") ]

let three () =
  Game.create tax_board [ ("a", "Alex"); ("b", "Blake"); ("c", "Casey") ]

let bankrupt g id = (find g id).bankrupt

(* Alex hands Blake $1450 so Alex is down to $50. *)
let alex_down_to_50 () =
  let offer =
    {
      Game.from_player = "a";
      to_player = "b";
      offer_cash = 1450;
      offer_squares = [];
      request_cash = 0;
      request_squares = [];
    }
  in
  ok (Game.accept_trade ~by:"b" (ok (Game.propose_trade offer (two ()))))

(* Three players. Alex buys Hotel (0 -> 4), Blake buys Shack A (0 -> 5), Casey
   pays tax (0 -> 3), Alex passes Go to Free Parking (4 -> 1), then Blake passes
   Go and lands on Hotel (5 -> 4) owing $1800. Cash by hand: Alex 1500 - 100 +
   200 = 1600; Blake 1500 - 60 + 200 = 1640; Casey 1400. *)
let blake_owes_1800 () =
  let g = ok (Game.buy (ok (Game.roll (1, 3) (three ())))) in
  let g = ok (Game.buy (ok (Game.roll (2, 3) g))) in
  let g = ok (Game.pay (ok (Game.roll (1, 2) g))) in
  let g = ok (Game.roll (1, 2) g) in
  ok (Game.roll (1, 4) g)

(* Blake still owns Shack A, so he has to mortgage it before a short payment
   counts as bankruptcy. The mortgage is $30. *)
let blake_goes_broke () =
  ok (Game.pay (ok (Game.mortgage 5 (blake_owes_1800 ()))))

let tax_tests =
  "tax and bankruptcy tests"
  >::: [
         ( "landing on tax waits for payment" >:: fun _ ->
           let g = ok (Game.roll (1, 2) (two ())) in
           assert_equal
             (Game.Awaiting_tax { square = 3; amount = 100 })
             (Game.phase g);
           assert_equal "a" (Game.current g).id );
         ( "paying tax goes to the bank and ends the turn" >:: fun _ ->
           let g = ok (Game.pay (ok (Game.roll (1, 2) (two ())))) in
           assert_equal 1400 (cash g "a") ~printer:pp_int;
           assert_equal 1500 (cash g "b") ~printer:pp_int;
           assert_equal "b" (Game.current g).id;
           assert_equal Game.Awaiting_roll (Game.phase g) );
         ( "can't roll, buy, or pass while tax is owed" >:: fun _ ->
           let g = ok (Game.roll (1, 2) (two ())) in
           assert_bool "roll" (is_error (Game.roll (1, 2) g));
           assert_bool "buy" (is_error (Game.buy g));
           assert_bool "pass" (is_error (Game.pass g)) );
         ( "exact cash pays without going bankrupt" >:: fun _ ->
           (* Alex gives away $1400, keeping exactly the $100 tax. *)
           let offer =
             {
               Game.from_player = "a";
               to_player = "b";
               offer_cash = 1400;
               offer_squares = [];
               request_cash = 0;
               request_squares = [];
             }
           in
           let g =
             ok (Game.accept_trade ~by:"b" (ok (Game.propose_trade offer (two ()))))
           in
           let g = ok (Game.pay (ok (Game.roll (1, 2) g))) in
           assert_equal 0 (cash g "a") ~printer:pp_int;
           assert_bool "still in" (not (bankrupt g "a"));
           assert_equal None (Game.winner g) );
         ( "can't pay tax: bankrupt, and the last player wins" >:: fun _ ->
           let g = ok (Game.pay (ok (Game.roll (1, 2) (alex_down_to_50 ())))) in
           assert_bool "Alex bankrupt" (bankrupt g "a");
           assert_equal 0 (cash g "a") ~printer:pp_int;
           (* Alex's $50 goes to the bank, not to Blake *)
           assert_equal 2950 (cash g "b") ~printer:pp_int;
           assert_equal (Game.Game_over "b") (Game.phase g);
           assert_equal (Some "b") (Game.winner g) );
         ( "nothing is allowed after the game ends" >:: fun _ ->
           let g = ok (Game.pay (ok (Game.roll (1, 2) (alex_down_to_50 ())))) in
           assert_bool "roll" (is_error (Game.roll (1, 1) g));
           assert_bool "pay" (is_error (Game.pay g));
           assert_bool "trade"
             (is_error
                (Game.propose_trade
                   {
                     Game.from_player = "b";
                     to_player = "a";
                     offer_cash = 1;
                     offer_squares = [];
                     request_cash = 0;
                     request_squares = [];
                   }
                   g)) );
         ( "rent bigger than your cash is computed in full" >:: fun _ ->
           let g = blake_owes_1800 () in
           assert_equal 1640 (cash g "b") ~printer:pp_int;
           assert_equal
             (Game.Awaiting_rent { square = 4; owner = "a"; amount = 1800 })
             (Game.phase g) );
         ( "can't pay rent: cash and deeds go to the owner" >:: fun _ ->
           let g = blake_goes_broke () in
           assert_bool "Blake bankrupt" (bankrupt g "b");
           assert_equal 0 (cash g "b") ~printer:pp_int;
           (* Alex: 1600 + Blake's 1640 + the $30 mortgage *)
           assert_equal 3270 (cash g "a") ~printer:pp_int;
           assert_equal (Some "a") (Game.owner g 5);
           assert_bool "mortgage stays" (Game.is_mortgaged g 5);
           assert_equal 1400 (cash g "c") ~printer:pp_int;
           assert_equal None (Game.winner g) );
         ( "bankrupt players are skipped" >:: fun _ ->
           let g = blake_goes_broke () in
           assert_equal "c" (Game.current g).id;
           (* Casey 3 -> 0 on Go; Alex is next *)
           let g = ok (Game.roll (1, 2) g) in
           assert_equal "a" (Game.current g).id;
           (* Alex 1 -> 5, Shack A, which Alex took from Blake. The turn
              should skip Blake's seat and go to Casey. *)
           let g = ok (Game.roll (1, 3) g) in
           assert_equal "c" (Game.current g).id );
         ( "a bankrupt player can't trade" >:: fun _ ->
           let g = blake_goes_broke () in
           assert_bool "to Blake"
             (is_error
                (Game.propose_trade
                   {
                     Game.from_player = "a";
                     to_player = "b";
                     offer_cash = 10;
                     offer_squares = [];
                     request_cash = 0;
                     request_squares = [];
                   }
                   g)) );
         ( "going bankrupt cancels your pending trade" >:: fun _ ->
           let g = ok (Game.mortgage 5 (blake_owes_1800 ())) in
           let g =
             ok
               (Game.propose_trade
                  {
                    Game.from_player = "b";
                    to_player = "c";
                    offer_cash = 0;
                    offer_squares = [ 5 ];
                    request_cash = 10;
                    request_squares = [];
                  }
                  g)
           in
           let g = ok (Game.pay g) in
           assert_equal None (Game.pending_trade g) );
         ( "trading away the deed you're owed rent on cancels the rent" >:: fun _ ->
           (* Alex buys Shack A; Blake lands on it owing $4 *)
           let g = ok (Game.buy (ok (Game.roll (1, 4) (two ())))) in
           let g = ok (Game.roll (1, 4) g) in
           assert_equal
             (Game.Awaiting_rent { square = 5; owner = "a"; amount = 4 })
             (Game.phase g);
           let g =
             ok
               (Game.propose_trade
                  {
                    Game.from_player = "a";
                    to_player = "b";
                    offer_cash = 0;
                    offer_squares = [ 5 ];
                    request_cash = 0;
                    request_squares = [];
                  }
                  g)
           in
           let g = ok (Game.accept_trade ~by:"b" g) in
           assert_equal (Some "b") (Game.owner g 5);
           assert_equal 1500 (cash g "b") ~printer:pp_int;
           assert_equal "a" (Game.current g).id;
           assert_equal Game.Awaiting_roll (Game.phase g) );
         ( "completing a set mid-rent raises the rent" >:: fun _ ->
           (* Alex buys Shack A (0 -> 5), Blake buys Shack B (0 -> 2, passing
              Go), then Alex lands on Shack B (5 -> 2) owing $2. Blake gets
              Shack A for $100: now a full brown set, so rent doubles to $4. *)
           let g = ok (Game.buy (ok (Game.roll (1, 4) (two ())))) in
           let g = ok (Game.buy (ok (Game.roll (3, 5) g))) in
           let g = ok (Game.roll (1, 2) g) in
           assert_equal
             (Game.Awaiting_rent { square = 2; owner = "b"; amount = 2 })
             (Game.phase g);
           let g =
             ok
               (Game.propose_trade
                  {
                    Game.from_player = "a";
                    to_player = "b";
                    offer_cash = 0;
                    offer_squares = [ 5 ];
                    request_cash = 100;
                    request_squares = [];
                  }
                  g)
           in
           let g = ok (Game.accept_trade ~by:"b" g) in
           assert_equal
             (Game.Awaiting_rent { square = 2; owner = "b"; amount = 4 })
             (Game.phase g) );
       ]

(* An 8-square board for jail and doubles: 0 Go | 1 Free Parking | 2 Jail |
   3 Free Parking | 4 Go To Jail | 5 Lot (green, $100, rent 10) |
   6 Free Parking | 7 Free Parking. *)
let jail_board =
  match
    Board.of_string
      {|{"squares":[
        {"name":"Go","kind":"go"},
        {"name":"Free Parking","kind":"free_parking"},
        {"name":"Jail","kind":"jail"},
        {"name":"Free Parking","kind":"free_parking"},
        {"name":"Go To Jail","kind":"go_to_jail"},
        {"name":"Lot","kind":"property","group":"green","price":100,"rent":10},
        {"name":"Free Parking","kind":"free_parking"},
        {"name":"Free Parking","kind":"free_parking"}
      ]}|}
  with
  | Ok b -> b
  | Error e -> failwith e

let jail_game () = Game.create jail_board [ ("a", "Alex"); ("b", "Blake") ]
let in_jail g id = (find g id).in_jail

(* Alex lands on Go To Jail (0 -> 4) and is moved to Jail (2). Blake then
   rolls 1 + 2 to Free Parking, so it is Alex's turn again, in jail. *)
let alex_jailed () =
  let g = ok (Game.roll (1, 3) (jail_game ())) in
  ok (Game.roll (1, 2) g)

let jail_tests =
  "jail and doubles tests"
  >::: [
         ( "doubles give another roll" >:: fun _ ->
           (* 1 + 1 to Jail, just visiting *)
           let g = ok (Game.roll (1, 1) (jail_game ())) in
           assert_equal "a" (Game.current g).id;
           assert_equal Game.Awaiting_roll (Game.phase g);
           assert_bool "just visiting" (not (in_jail g "a")) );
         ( "the extra roll waits for the buy decision" >:: fun _ ->
           (* 1 + 1 to 2, then 1 + 2 to the Lot *)
           let g = ok (Game.roll (1, 1) (jail_game ())) in
           let g = ok (Game.roll (1, 2) g) in
           assert_equal (Game.Awaiting_buy 5) (Game.phase g);
           let g = ok (Game.pass g) in
           assert_equal "b" (Game.current g).id );
         ( "doubles then a normal roll ends the turn" >:: fun _ ->
           let g = ok (Game.roll (1, 1) (jail_game ())) in
           let g = ok (Game.roll (3, 4) g) in
           (* 2 + 7 = 9 wraps to 1, Free Parking *)
           assert_equal 1 (position g "a") ~printer:pp_int;
           assert_equal "b" (Game.current g).id );
         ( "three doubles in a row go to jail without moving" >:: fun _ ->
           (* 1 + 1 to 2, 3 + 3 to 8 = Go (+$200), then a third double *)
           let g = ok (Game.roll (1, 1) (jail_game ())) in
           let g = ok (Game.roll (3, 3) g) in
           assert_equal 0 (position g "a") ~printer:pp_int;
           let g = ok (Game.roll (1, 1) g) in
           assert_bool "in jail" (in_jail g "a");
           assert_equal 2 (position g "a") ~printer:pp_int;
           assert_equal 1700 (cash g "a") ~printer:pp_int;
           assert_equal "b" (Game.current g).id );
         ( "Go To Jail sends you to the jail square" >:: fun _ ->
           let g = ok (Game.roll (1, 3) (jail_game ())) in
           assert_bool "in jail" (in_jail g "a");
           assert_equal 2 (position g "a") ~printer:pp_int;
           assert_equal "b" (Game.current g).id );
         ( "doubles onto Go To Jail don't give another roll" >:: fun _ ->
           let g = ok (Game.roll (2, 2) (jail_game ())) in
           assert_bool "in jail" (in_jail g "a");
           assert_equal "b" (Game.current g).id );
         ( "a jailed player's turn starts in jail" >:: fun _ ->
           let g = alex_jailed () in
           assert_equal "a" (Game.current g).id;
           assert_equal Game.Awaiting_jail (Game.phase g);
           assert_bool "buy" (is_error (Game.buy g));
           assert_bool "pay" (is_error (Game.pay g)) );
         ( "paying the fine frees you to roll normally" >:: fun _ ->
           let g = ok (Game.pay_fine (alex_jailed ())) in
           assert_equal 1450 (cash g "a") ~printer:pp_int;
           assert_bool "free" (not (in_jail g "a"));
           assert_equal Game.Awaiting_roll (Game.phase g);
           (* 2 + 3 = 5, the Lot *)
           let g = ok (Game.roll (1, 2) g) in
           assert_equal (Game.Awaiting_buy 5) (Game.phase g) );
         ( "can't pay the fine outside jail" >:: fun _ ->
           assert_bool "fine" (is_error (Game.pay_fine (jail_game ()))) );
         ( "doubles get you out and move you, with no extra roll" >:: fun _ ->
           let g = ok (Game.roll (2, 2) (alex_jailed ())) in
           assert_bool "free" (not (in_jail g "a"));
           assert_equal 6 (position g "a") ~printer:pp_int;
           assert_equal 1500 (cash g "a") ~printer:pp_int;
           assert_equal "b" (Game.current g).id );
         ( "missing doubles keeps you in jail" >:: fun _ ->
           let g = ok (Game.roll (1, 2) (alex_jailed ())) in
           assert_bool "still in" (in_jail g "a");
           assert_equal 2 (position g "a") ~printer:pp_int;
           assert_equal 1 (find g "a").jail_turns ~printer:pp_int;
           assert_equal "b" (Game.current g).id );
         ( "third miss pays the fine and moves" >:: fun _ ->
           (* Blake keeps rolling 1 + 2 between Alex's misses *)
           let g = ok (Game.roll (1, 2) (alex_jailed ())) in
           let g = ok (Game.roll (1, 2) g) in
           let g = ok (Game.roll (1, 2) g) in
           let g = ok (Game.roll (1, 2) g) in
           assert_equal Game.Awaiting_jail (Game.phase g);
           let g = ok (Game.roll (1, 2) g) in
           assert_bool "free" (not (in_jail g "a"));
           assert_equal 1450 (cash g "a") ~printer:pp_int;
           assert_equal (Game.Awaiting_buy 5) (Game.phase g) );
         ( "third miss without the fine is bankruptcy" >:: fun _ ->
           (* Alex gives Blake $1460 while in jail, keeping $40 *)
           let g = alex_jailed () in
           let g =
             ok
               (Game.accept_trade ~by:"b"
                  (ok
                     (Game.propose_trade
                        {
                          Game.from_player = "a";
                          to_player = "b";
                          offer_cash = 1460;
                          offer_squares = [];
                          request_cash = 0;
                          request_squares = [];
                        }
                        g)))
           in
           assert_bool "can't afford fine" (is_error (Game.pay_fine g));
           let g = ok (Game.roll (1, 2) g) in
           let g = ok (Game.roll (1, 2) g) in
           let g = ok (Game.roll (1, 2) g) in
           let g = ok (Game.roll (1, 2) g) in
           let g = ok (Game.roll (1, 2) g) in
           assert_bool "bankrupt" (find g "a").bankrupt;
           assert_equal (Some "b") (Game.winner g) );
         ( "the view shows the jail screen and its options" >:: fun _ ->
           let state = Play.snapshot (alex_jailed ()) in
           assert_equal
             (View_state.Jail
                { player = "a"; turns_left = 3; fine = 50; has_card = false })
             state.screen;
           let keys =
             List.map (fun (i : View_state.menu_item) -> i.command) state.menu
           in
           assert_bool "pay option" (List.mem View_state.Pay_jail keys);
           assert_bool "roll option" (List.mem View_state.Roll_doubles keys);
           let g =
             Play.apply ~roll:(fun () -> (1, 2)) View_state.Pay_jail
               (alex_jailed ())
           in
           assert_equal 1450 (cash g "a") ~printer:pp_int );
       ]

let _ = run_test_tt_main ("engine" >::: [ tests; tax_tests; jail_tests ])
