open OUnit2
open Monopoly

(* 0 Go | 1 Brown A ($60, rent 2) | 2 Brown B ($60, rent 4) | 3 Income Tax
   ($100) | 4 Jail | 5 Go To Jail *)
let board =
  match
    Board.of_string
      {|{"squares":[
        {"name":"Go","kind":"go"},
        {"name":"Brown A","kind":"property","group":"brown","price":60,"rent":2},
        {"name":"Brown B","kind":"property","group":"brown","price":60,"rent":4},
        {"name":"Income Tax","kind":"tax","amount":100},
        {"name":"Jail","kind":"jail"},
        {"name":"Go To Jail","kind":"go_to_jail"}
      ]}|}
  with
  | Ok b -> b
  | Error e -> failwith e

let new_game () = Game.create board [ ("a", "Alex"); ("b", "Blake") ]

let ok = function
  | Ok g -> g
  | Error e -> assert_failure ("unexpected error: " ^ e)

let cash g id =
  (List.find (fun (p : Game.player) -> p.id = id) (Game.players g)).cash

(* [from] hands [to_] some cash through an accepted trade. *)
let give from to_ amount g =
  let offer =
    {
      Game.from_player = from;
      to_player = to_;
      offer_cash = amount;
      offer_squares = [];
      request_cash = 0;
      request_squares = [];
    }
  in
  ok (Game.accept_trade ~by:to_ (ok (Game.propose_trade offer g)))

let pp_move = function
  | Some Bot.Roll -> "Roll"
  | Some Buy -> "Buy"
  | Some Pass -> "Pass"
  | Some Pay -> "Pay"
  | Some Pay_fine -> "Pay_fine"
  | Some Ack_card -> "Ack_card"
  | Some Decline_trade -> "Decline_trade"
  | None -> "None"

let check expected g id = assert_equal expected (Bot.choose g id) ~printer:pp_move

(* Two bots play the real board until someone wins or [limit] moves pass.
   Returns the final game and how many moves were made. *)
let play_out ~seed ~limit =
  let board =
    match Board.load "data/board.json" with
    | Ok b -> b
    | Error e -> failwith e
  in
  let roll = Dice.roller ~seed () in
  let rec go g n =
    if n >= limit then (g, n)
    else
      match
        List.find_map (fun id -> Bot.act ~roll g id) [ "r1"; "r2"; "r3" ]
      with
      | Some g -> go g (n + 1)
      | None -> (g, n)
  in
  go (Game.create board [ ("r1", "Robo"); ("r2", "Botty"); ("r3", "Chip") ]) 0

let tests =
  "bot"
  >::: [
         ( "does nothing when it isn't its turn" >:: fun _ ->
           check None (new_game ()) "b" );
         ( "rolls on its turn" >:: fun _ ->
           check (Some Bot.Roll) (new_game ()) "a" );
         ( "buys when it keeps the reserve" >:: fun _ ->
           (* 3 + 4 = 7 wraps to Brown A, passing Go: 1700 - 60 >= 200 *)
           let g = ok (Game.roll (3, 4) (new_game ())) in
           check (Some Bot.Buy) g "a" );
         ( "passes when buying would dip below the reserve" >:: fun _ ->
           (* $50 left + $200 Go = $250; 250 - 60 = 190 < 200 *)
           let g = ok (Game.roll (3, 4) (give "a" "b" 1450 (new_game ()))) in
           assert_equal 250 (cash g "a") ~printer:string_of_int;
           check (Some Bot.Pass) g "a" );
         ( "a set someone else holds part of doesn't count" >:: fun _ ->
           (* Alex pays tax (0 -> 3). Blake buys Brown B (0 -> 2, passing Go).
              Alex, down to $10, passes Go to Brown A (3 -> 1) with $210.
              Buying would leave $150, and Blake owns the other brown. *)
           let g = ok (Game.pay (ok (Game.roll (1, 2) (new_game ())))) in
           let g = ok (Game.buy (ok (Game.roll (3, 5) g))) in
           let g = give "a" "b" 1390 g in
           let g = ok (Game.roll (1, 3) g) in
           assert_equal (Game.Awaiting_buy 1) (Game.phase g);
           assert_equal 210 (cash g "a") ~printer:string_of_int;
           (* Brown B belongs to Blake, so buying gives Alex nothing extra *)
           check (Some Bot.Pass) g "a" );
         ( "completes its own set" >:: fun _ ->
           (* Alex buys Brown B (0 -> 2, passing Go), then gives away cash and
              comes back around to Brown A with $250 - 60 = 190 left. *)
           let g = ok (Game.buy (ok (Game.roll (3, 5) (new_game ())))) in
           let g = ok (Game.roll (1, 2) g) in
           let g = ok (Game.pay g) in
           let g = give "a" "b" 1590 g in
           assert_equal 50 (cash g "a") ~printer:string_of_int;
           let g = ok (Game.roll (2, 3) g) in
           assert_equal (Game.Awaiting_buy 1) (Game.phase g);
           assert_equal 250 (cash g "a") ~printer:string_of_int;
           check (Some Bot.Buy) g "a" );
         ( "pays tax" >:: fun _ ->
           check (Some Bot.Pay) (ok (Game.roll (1, 2) (new_game ()))) "a" );
         ( "pays the jail fine when it can spare it" >:: fun _ ->
           (* Alex to Go To Jail (0 -> 5), Blake pays tax, Alex's turn in jail *)
           let g = ok (Game.roll (2, 3) (new_game ())) in
           let g = ok (Game.pay (ok (Game.roll (1, 2) g))) in
           assert_equal Game.Awaiting_jail (Game.phase g);
           check (Some Bot.Pay_fine) g "a" );
         ( "rolls for doubles when the fine would dip below the reserve" >:: fun _ ->
           let g = ok (Game.roll (2, 3) (new_game ())) in
           let g = ok (Game.pay (ok (Game.roll (1, 2) g))) in
           let g = give "a" "b" 1300 g in
           check (Some Bot.Roll) g "a" );
         ( "declines trades, even off its turn" >:: fun _ ->
           let g =
             ok
               (Game.propose_trade
                  {
                    Game.from_player = "a";
                    to_player = "b";
                    offer_cash = 10;
                    offer_squares = [];
                    request_cash = 0;
                    request_squares = [];
                  }
                  (new_game ()))
           in
           check (Some Bot.Decline_trade) g "b";
           match Bot.act ~roll:(fun () -> assert_failure "no roll") g "b" with
           | Some g -> assert_equal None (Game.pending_trade g)
           | None -> assert_failure "bot should act" );
         ( "only rolls through the roll function" >:: fun _ ->
           let calls = ref 0 in
           let roll () =
             incr calls;
             (1, 2)
           in
           (match Bot.act ~roll (new_game ()) "a" with
           | Some g -> assert_equal 3 (List.hd (Game.players g)).position
           | None -> assert_failure "bot should roll");
           assert_equal 1 !calls;
           assert_equal None (Bot.act ~roll (new_game ()) "b");
           assert_equal 1 !calls );
         ( "three bots play 20,000 moves on the real board" >:: fun _ ->
           (* Every move must be legal: act only returns None when there's
              nothing to do, which before the game ends would mean the bots
              got stuck. Nobody's cash may go negative. Without houses, rents
              are too low for these games to end, so we don't expect a winner
              yet. *)
           List.iter
             (fun seed ->
               let g, moves = play_out ~seed ~limit:20_000 in
               List.iter
                 (fun (p : Game.player) ->
                   assert_bool "cash >= 0" (p.cash >= 0))
                 (Game.players g);
               assert_bool
                 (Printf.sprintf "seed %d: bots stopped after %d moves" seed
                    moves)
                 (moves = 20_000 || Game.winner g <> None))
             [ 1; 2; 3; 42 ] );
       ]

let _ = run_test_tt_main tests
