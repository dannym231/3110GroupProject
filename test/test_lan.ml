open OUnit2
open Monopoly

let board =
  let path =
    match List.find_opt Sys.file_exists [ "data/board.json"; "../data/board.json" ] with
    | Some path -> path
    | None -> failwith "data/board.json not found"
  in
  match Board.load path with
  | Ok board -> board
  | Error reason -> failwith reason

let fail_reason = function
  | Lan.Rejected reason | Lan.Disconnected reason | Lan.Ended reason -> reason

let play = function
  | Ok (Lan.Play snapshot) -> snapshot
  | Ok (Lan.Lobby _) -> assert_failure "still in the lobby"
  | Error error -> assert_failure (fail_reason error)

let lobby_of = function
  | Ok (Lan.Lobby lobby) -> lobby
  | Ok (Lan.Play _) -> assert_failure "the game already started"
  | Error error -> assert_failure (fail_reason error)

let rec await pred deadline =
  match pred () with
  | Some value -> value
  | None when Unix.gettimeofday () < deadline ->
      Thread.delay 0.01;
      await pred deadline
  | None -> assert_failure "timed out"

let await_play peer expected =
  await
    (fun () ->
      match Lan.poll peer with
      | Ok (Lan.Play snapshot) when snapshot = expected -> Some ()
      | Error error -> assert_failure (fail_reason error)
      | _ -> None)
    (Unix.gettimeofday () +. 2.)

let await_lobby_chat peer text =
  await
    (fun () ->
      match Lan.poll peer with
      | Ok (Lan.Lobby lobby)
        when List.exists
               (fun (message : View_state.chat_message) -> message.text = text)
               lobby.chat ->
          Some lobby
      | Error error -> assert_failure (fail_reason error)
      | _ -> None)
    (Unix.gettimeofday () +. 2.)

let with_server ?name ?decks ~roll f =
  let host =
    Lan.host ~addr:"127.0.0.1" ~port:0 ~board ~roll
      ~name:(Option.value name ~default:"Alex")
      ?decks ()
  in
  Fun.protect ~finally:(fun () -> Lan.close host) (fun () ->
      f host (Lan.port host))

let join port name =
  Lan.join ~address:"127.0.0.1" ~port ~name

let with_game ~roll test =
  with_server ~roll (fun host port ->
      let guest = join port "Blake" in
      Fun.protect ~finally:(fun () -> Lan.close guest) (fun () ->
          let (_ : Session.snapshot) = play (Lan.start host) in
          test host guest))

let submit peer (state : Session.snapshot) command =
  Lan.submit peer ~revision:state.revision command

let player (state : Session.snapshot) peer =
  View_state.player state.view (Lan.player peer) |> Option.get

let owner (state : Session.snapshot) index =
  (View_state.square state.view index |> Option.get).owner

let assert_rejected result =
  match result with
  | Error (Lan.Rejected _) -> ()
  | Error error -> assert_failure (fail_reason error)
  | Ok _ -> assert_failure "the command was accepted"

let tax_round_trip () =
  with_game
    ~roll:(fun () -> (1, 3))
    (fun host guest ->
      let start = play (Lan.poll host) in
      await_play guest start;
      let due = play (submit host start Roll) in
      await_play guest due;
      assert_equal
        (View_state.Payment
           {
             kind = Tax;
             payer = Lan.player host;
             amount = 200;
             payee = None;
             square = Some 4;
           })
        due.view.screen;
      let paid = play (submit host due Pay) in
      await_play guest paid;
      assert_equal 1300 (player paid host).cash;
      assert_equal (Lan.player guest) paid.view.current)

let full_turns () =
  let rolls = Atomic.make 0 in
  let roll () =
    Atomic.incr rolls;
    (1, 2)
  in
  with_game ~roll (fun host guest ->
      let start = play (Lan.poll host) in
      await_play guest start;
      assert_equal 0 start.revision;
      assert_equal (Lan.player host) start.view.current;
      assert_rejected (submit guest start Roll);
      assert_rejected (submit host start Buy);
      assert_equal 0 (Atomic.get rolls);

      let offered = play (submit host start Roll) in
      await_play guest offered;
      assert_equal start.view.turn offered.view.turn;
      assert_equal 1 offered.revision;
      assert_equal 3 (player offered host).position;
      assert_rejected (submit host start Buy);
      assert_rejected (submit host offered Roll);
      assert_equal 1 (Atomic.get rolls);

      let bought = play (submit host offered Buy) in
      await_play guest bought;
      assert_equal (Some (Lan.player host)) (owner bought 3);
      assert_equal 1440 (player bought host).cash;
      assert_equal (Lan.player guest) bought.view.current;

      assert_rejected (submit guest bought Buy);
      let payment = play (submit guest bought Roll) in
      await_play host payment;
      assert_equal
        (View_state.Payment
           {
             kind = Rent;
             payer = Lan.player guest;
             amount = 4;
             payee = Some (Lan.player host);
             square = Some 3;
           })
        payment.view.screen;
      assert_rejected (submit guest bought Pay);

      let paid = play (submit guest payment Pay) in
      await_play host paid;
      assert_equal 1444 (player paid host).cash;
      assert_equal 1496 (player paid guest).cash;
      assert_equal (Lan.player host) paid.view.current;

      let offered = play (submit host paid Roll) in
      let passed = play (submit host offered Pass) in
      await_play guest passed;
      assert_equal None (owner passed 6);
      assert_equal (Lan.player guest) passed.view.current)

let chat_and_trade () =
  with_game
    ~roll:(fun () -> (1, 2))
    (fun host guest ->
      let start = play (Lan.poll host) in
      await_play guest start;
      assert_rejected (Lan.send_chat host " ");
      assert_rejected (Lan.send_chat guest "bad\nline");
      assert_rejected (Lan.send_chat guest (String.make 201 'a'));
      assert_equal 0 (play (Lan.poll host)).revision;
      let chatted = play (Lan.send_chat host "hello") in
      await_play guest chatted;
      (match chatted.view.chat with
      | [ msg ] ->
          assert_equal (Some (Lan.player host)) msg.sender;
          assert_equal "Alex" msg.author;
          assert_equal "hello" msg.text;
          assert_equal View_state.Chat msg.kind
      | _ -> assert_failure "expected the host's chat line");
      let both = play (Lan.send_chat guest "hi") in
      await_play host both;
      assert_equal [ "hello"; "hi" ]
        (List.map (fun (m : View_state.chat_message) -> m.text) both.view.chat);
      assert_rejected (submit host start Roll);
      let offered = play (submit host both Roll) in
      let bought = play (submit host offered Buy) in
      let pending =
        play
          (submit host bought
             (View_state.Propose_trade
                {
                  to_player = Lan.player guest;
                  offer_cash = 0;
                  offer_squares = [ 3 ];
                  request_cash = 100;
                  request_squares = [];
                }))
      in
      await_play guest pending;
      assert_equal (Lan.player guest) pending.view.current;
      assert_rejected (submit host pending View_state.Accept_trade);
      let accepted = play (submit guest pending View_state.Accept_trade) in
      await_play host accepted;
      assert_equal None accepted.view.pending_trade;
      assert_equal (Some (Lan.player guest)) (owner accepted 3);
      assert_equal 1540 (player accepted host).cash;
      assert_equal 1400 (player accepted guest).cash;
      assert_equal (Lan.player guest) accepted.view.current)

let decline_trade () =
  with_game
    ~roll:(fun () -> (1, 2))
    (fun host guest ->
      let start = play (Lan.poll host) in
      let pending =
        play
          (submit host start
             (View_state.Propose_trade
                {
                  to_player = Lan.player guest;
                  offer_cash = 15;
                  offer_squares = [];
                  request_cash = 0;
                  request_squares = [];
                }))
      in
      await_play guest pending;
      assert_rejected (submit host pending View_state.Accept_trade);
      let declined = play (submit guest pending View_state.Decline_trade) in
      await_play host declined;
      assert_equal None declined.view.pending_trade;
      assert_equal 1500 (player declined host).cash;
      assert_equal 1500 (player declined guest).cash)

let response_of raw =
  match Protocol.decode_response raw with
  | Ok response -> response
  | Error reason -> assert_failure reason

let rejects_raw_requests () =
  with_server
    ~roll:(fun () -> (1, 2))
    (fun host port ->
      let wire = Lan.connect_wire ~address:"127.0.0.1" ~port in
      Fun.protect ~finally:(fun () -> Lan.close_wire wire) (fun () ->
          Lan.wire_send_raw wire (Protocol.encode_request (Join "Blake"));
          let guest_id, _ =
            match response_of (Lan.wire_recv wire) with
            | Joined (id, Lan.Lobby _) -> (id, ())
            | _ -> assert_failure "expected join acknowledgement"
          in
          assert_bool "host and guest have separate ids" (Lan.player host <> guest_id);
          let (_ : Session.snapshot) = play (Lan.start host) in
          let initial =
            match response_of (Lan.wire_recv wire) with
            | Update { id = None; phase = Play snapshot } -> snapshot
            | _ -> assert_failure "expected the started game"
          in
          await_play host initial;
          List.iter
            (fun request ->
              Lan.wire_send_raw wire request;
              match response_of (Lan.wire_recv wire) with
              | Rejected _ -> await_play host initial
              | _ -> assert_failure "expected a rejection")
            [
              "{";
              {|{"type":"act","id":1,"revision":0,"action":"roll","player":"host"}|};
              {|{"type":"act","id":1,"revision":0,"action":"roll","dice":[6,6]}|};
              {|{"type":"act","id":1,"revision":0,"action":"go_to_jail"}|};
              Protocol.encode_request
                (Act { id = 1; revision = 0; command = Roll });
            ];
          Lan.wire_send_raw wire
            (Protocol.encode_request (Chat { id = 2; text = "still here" }));
          match response_of (Lan.wire_recv wire) with
          | Update { id = Some 2; phase = Play snapshot } ->
              assert_equal [ "still here" ]
                (List.map
                   (fun (message : View_state.chat_message) -> message.text)
                   snapshot.view.chat)
          | _ -> assert_failure "the socket closed after a bad request"))

let guest_observes_host_end () =
  with_game
    ~roll:(fun () -> (1, 2))
    (fun host guest ->
      Lan.close host;
      await
        (fun () ->
          match Lan.poll guest with
          | Error (Lan.Ended _) -> Some ()
          | Error (Lan.Rejected reason) -> assert_failure reason
          | _ -> None)
        (Unix.gettimeofday () +. 2.);
      match join (Lan.port host) "Casey" with
      | exception _ -> ()
      | guest ->
          Lan.close guest;
          assert_failure "joined a host that had ended the game")

let guest_can_rejoin () =
  with_game
    ~roll:(fun () -> (1, 2))
    (fun host guest ->
      let id = Lan.player guest in
      Lan.close guest;
      let (_ : Session.snapshot) =
        await
          (fun () ->
            match Lan.poll host with
            | Ok (Lan.Play snapshot)
              when List.exists
                     (fun (message : View_state.chat_message) ->
                       message.text = "Blake disconnected."
                       && message.kind = View_state.System)
                     snapshot.view.chat ->
                Some snapshot
            | Error error -> assert_failure (fail_reason error)
            | _ -> None)
          (Unix.gettimeofday () +. 2.)
      in
      let again = join (Lan.port host) "Blake" in
      Fun.protect ~finally:(fun () -> Lan.close again) (fun () ->
          assert_equal id (Lan.player again);
          let start = play (Lan.poll host) in
          let offered = play (submit host start Roll) in
          let passed = play (submit host offered Pass) in
          await_play again passed;
          let rolled = play (submit again passed Roll) in
          assert_equal 3 (player rolled again).position))

let guest_reconnects_during_purchase () =
  with_game ~roll:(fun () -> (1, 2)) (fun host guest ->
      let start = play (Lan.poll host) in
      let first_offer = play (submit host start Roll) in
      let guest_turn = play (submit host first_offer Pass) in
      await_play guest guest_turn;
      let offered = play (submit guest guest_turn Roll) in
      let id = Lan.player guest in
      let resumed = play (Lan.reconnect guest) in
      assert_equal id (Lan.player guest);
      assert_equal offered.view.current resumed.view.current;
      assert_equal offered.view.screen resumed.view.screen;
      assert_equal offered.view.players resumed.view.players;
      assert_rejected (submit guest offered Buy);
      let bought = play (submit guest resumed Buy) in
      await_play host bought;
      assert_equal (Some id) (owner bought 3);
      assert_equal 1440 (player bought guest).cash)

let duplicate_name_is_rejected () =
  with_server
    ~roll:(fun () -> (1, 2))
    (fun _ port ->
      let guest = join port "Blake" in
      Fun.protect ~finally:(fun () -> Lan.close guest) (fun () ->
          assert_raises (Failure "Blake is already in the room.") (fun () ->
              join port "Blake")))

let start_rules () =
  with_server
    ~roll:(fun () -> (1, 2))
    (fun host port ->
      (match Lan.start host with
      | Error (Lan.Rejected "Need at least two players.") -> ()
      | other -> assert_failure (match other with
        | Error error -> fail_reason error
        | Ok _ -> "started alone"));
      let guest = join port "Blake" in
      Fun.protect ~finally:(fun () -> Lan.close guest) (fun () ->
          (match Lan.start guest with
          | Error (Lan.Rejected "Only the host can start.") -> ()
          | other ->
              assert_failure
                (match other with
                | Error error -> fail_reason error
                | Ok _ -> "a guest started the game"));
          let (_ : Session.snapshot) = play (Lan.start host) in
          assert_raises (Failure "The game has already started.") (fun () ->
              join port "Casey")))

let three_players_chat_then_play () =
  with_server
    ~roll:(fun () -> (1, 2))
    (fun host port ->
      let blake = join port "Blake" in
      let casey = join port "Casey" in
      Fun.protect
        ~finally:(fun () ->
          Lan.close blake;
          Lan.close casey)
        (fun () ->
          let (_ : Room.phase) = Result.get_ok (Lan.send_chat blake "hello") in
          let (_ : Room.lobby) = await_lobby_chat casey "hello" in
          let seen = await_lobby_chat host "hello" in
          assert_equal [ "hello" ]
            (List.map (fun (m : View_state.chat_message) -> m.text) seen.chat);
          let started = play (Lan.start host) in
          assert_equal [ "hello" ]
            (List.map
               (fun (m : View_state.chat_message) -> m.text)
               started.view.chat);
          await_play blake started;
          await_play casey started;
          assert_equal (Lan.player host) started.view.current;
          let offered = play (submit host started Roll) in
          let passed = play (submit host offered Pass) in
          assert_equal (Lan.player blake) passed.view.current;
          let offered = play (submit blake passed Roll) in
          let passed = play (submit blake offered Pass) in
          await_play casey passed;
          assert_equal (Lan.player casey) passed.view.current))

let four_players_finish_a_round () =
  with_server
    ~roll:(fun () -> (1, 2))
    (fun host port ->
      let rec with_guests names guests play_round =
        match names with
        | [] -> play_round (host :: List.rev guests)
        | name :: rest ->
            let guest = join port name in
            Fun.protect
              ~finally:(fun () -> Lan.close guest)
              (fun () -> with_guests rest (guest :: guests) play_round)
      in
      let absent = join port "Evan" in
      Lan.close absent;
      with_guests [ "Blake"; "Casey"; "Drew" ] [] (fun players ->
          let ids = List.map Lan.player players in
          await
            (fun () ->
              let lobby = lobby_of (Lan.poll host) in
              let members =
                List.map (fun (m : Room.member) -> m.id) lobby.members
              in
              if members = ids then Some () else None)
            (Unix.gettimeofday () +. 2.);
          let start = play (Lan.start host) in
          assert_equal ids
            (List.map (fun (p : View_state.player) -> p.id) start.view.players);
          let offered = play (submit host start Roll) in
          let bought = play (submit host offered Buy) in
          let settled =
            List.fold_left
              (fun (state : Session.snapshot) guest ->
                assert_equal (Lan.player guest) state.view.current;
                await_play guest state;
                let owed = play (submit guest state Roll) in
                play (submit guest owed Pay))
              bought (List.tl players)
          in
          List.iter (fun peer -> await_play peer settled) players;
          assert_equal (Lan.player host) settled.view.current;
          assert_equal (Some (Lan.player host)) (owner settled 3);
          assert_equal [ 1452; 1496; 1496; 1496 ]
            (List.map (fun peer -> (player settled peer).cash) players)))

let join_without_host () =
  let fd = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt fd Unix.SO_REUSEADDR true;
  Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let port =
    match Unix.getsockname fd with
    | Unix.ADDR_INET (_, port) -> port
    | Unix.ADDR_UNIX _ -> assert_failure "expected a port"
  in
  Unix.close fd;
  match join port "Blake" with
  | exception Unix.Unix_error (Unix.ECONNREFUSED, _, _) -> ()
  | exception Failure _ -> ()
  | guest ->
      Lan.close guest;
      assert_failure "joined a port with no listener"

let join_times_out_after_upgrade () =
  let listener = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close listener) (fun () ->
      Unix.bind listener (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      Unix.listen listener 1;
      let port =
        match Unix.getsockname listener with
        | Unix.ADDR_INET (_, port) -> port
        | Unix.ADDR_UNIX _ -> assert_failure "expected a port"
      in
      let serve () =
        let accepted, _, _ = Unix.select [ listener ] [] [] 5. in
        assert_bool "the guest connects" (accepted <> []);
        let socket, _ = Unix.accept listener in
        let incoming = Unix.in_channel_of_descr socket in
        Fun.protect ~finally:(fun () -> close_in_noerr incoming) (fun () ->
            let header = "sec-websocket-key:" in
            let header_length = String.length header in
            let rec client_key () =
              let line = String.trim (input_line incoming) in
              if line = "" then assert_failure "missing WebSocket key"
              else if String.starts_with ~prefix:header (String.lowercase_ascii line)
              then
                String.trim
                  (String.sub line header_length (String.length line - header_length))
              else client_key ()
            in
            let key = client_key () in
            let rec finish_headers () =
              if String.trim (input_line incoming) <> "" then finish_headers ()
            in
            finish_headers ();
            let accepted =
              Websocket.b64_encoded_sha1sum (key ^ Websocket.websocket_uuid)
            in
            let response =
              "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n"
              ^ "Connection: Upgrade\r\nSec-WebSocket-Accept: " ^ accepted
              ^ "\r\n\r\n"
            in
            assert_equal (String.length response)
              (Unix.write_substring socket response 0 (String.length response));
            let buffer = Bytes.create 512 in
            let deadline = Unix.gettimeofday () +. 6. in
            let rec wait_for_close () =
              let left = max 0. (deadline -. Unix.gettimeofday ()) in
              let ready, _, _ = Unix.select [ socket ] [] [] left in
              assert_bool "the guest closes the upgraded connection" (ready <> []);
              if Unix.read socket buffer 0 (Bytes.length buffer) <> 0 then
                wait_for_close ()
            in
            wait_for_close ())
      in
      let result = ref (Ok ()) in
      let worker =
        Thread.create (fun () -> result := (try Ok (serve ()) with exn -> Error exn)) ()
      in
      Fun.protect ~finally:(fun () -> Thread.join worker) (fun () ->
          assert_raises (Failure "Timed out waiting for the other player.")
            (fun () -> join port "Blake"));
      match !result with Ok () -> () | Error exn -> raise exn)

let join_after_rejected_handshakes () =
  with_server
    ~roll:(fun () -> (1, 2))
    (fun host port ->
      List.iter
        (fun (request, reason) ->
          let wire = Lan.connect_wire ~address:"127.0.0.1" ~port in
          Fun.protect ~finally:(fun () -> Lan.close_wire wire) (fun () ->
              Lan.wire_send_raw wire request;
              assert_equal
                (Ok (Protocol.Rejected { id = None; reason }))
                (Protocol.decode_response (Lan.wire_recv wire));
              assert_raises End_of_file (fun () -> Lan.wire_recv ~timeout:2. wire)))
        [
          ( Protocol.encode_request (Chat { id = 1; text = "hi" }),
            "Join the game before sending requests." );
          ( {|{"type":"join","version":0,"name":"Blake"}|},
            "Incompatible LAN protocol version." );
          ( Protocol.encode_request (Join " "),
            "Enter a player name of 1 to 32 bytes without control characters." );
        ];
      let guest = join port "Blake" in
      Fun.protect ~finally:(fun () -> Lan.close guest) (fun () ->
          let lobby = lobby_of (Lan.poll guest) in
          assert_equal "Blake"
            (List.find (fun (m : Room.member) -> m.id = Lan.player guest) lobby.members)
              .name;
          assert_equal (lobby_of (Lan.poll host)).revision lobby.revision))

let join_after_silent_peer () =
  with_server
    ~roll:(fun () -> (1, 2))
    (fun host port ->
      let wire = Lan.connect_wire ~address:"127.0.0.1" ~port in
      Fun.protect ~finally:(fun () -> Lan.close_wire wire) (fun () ->
          assert_raises End_of_file (fun () -> Lan.wire_recv ~timeout:6. wire));
      let guest = join port "Blake" in
      Fun.protect ~finally:(fun () -> Lan.close guest) (fun () ->
          let lobby = lobby_of (Lan.poll host) in
          assert_equal [ "Alex"; "Blake" ]
            (List.map (fun (member : Room.member) -> member.name) lobby.members);
          assert_equal 1 lobby.revision;
          assert_equal lobby.revision (lobby_of (Lan.poll guest)).revision))

let decks text =
  match Deck.of_string ~squares:40 text with
  | Ok decks -> decks
  | Error reason -> failwith reason

let queue rolls =
  let rolls = ref rolls in
  fun () ->
    match !rolls with
    | dice :: rest ->
        rolls := rest;
        dice
    | [] -> assert_failure "the test ran out of dice"

let mortgage_round_trip () =
  with_game
    ~roll:(queue [ (1, 2); (4, 6) ])
    (fun host guest ->
      let start = play (Lan.poll host) in
      let offered = play (submit host start Roll) in
      let bought = play (submit host offered Buy) in
      let back = play (submit guest bought Roll) in
      await_play host back;
      let mortgaged = play (submit host back (View_state.Mortgage 3)) in
      assert_bool "mortgaged"
        (View_state.square mortgaged.view 3 |> Option.get).mortgaged;
      let open_again = play (submit host mortgaged (View_state.Unmortgage 3)) in
      await_play guest open_again;
      assert_bool "unmortgaged"
        (not (View_state.square open_again.view 3 |> Option.get).mortgaged))

let build_and_sell_round_trip () =
  with_server
    ~decks:
      (decks
         {|{"chance":[{"text":"Advance to Mediterranean Avenue.","effect":{"kind":"move_to","square":1}}],"community_chest":[{"text":"Bank error in your favor. Collect $1.","effect":{"kind":"collect","amount":1}}]}|})
    ~roll:(queue [ (1, 2); (4, 6); (1, 3); (1, 2) ])
    (fun host port ->
      let guest = join port "Blake" in
      Fun.protect ~finally:(fun () -> Lan.close guest) (fun () ->
          let start = play (Lan.start host) in
          await_play guest start;
          let offered = play (submit host start Roll) in
          let bought = play (submit host offered Buy) in
          let host_turn = play (submit guest bought Roll) in
          let chance = play (submit host host_turn Roll) in
          let moved = play (submit host chance Ack_card) in
          let both = play (submit host moved Buy) in
          let deed = play (submit guest both Roll) in
          let ready = play (submit guest deed Pass) in
          await_play host ready;
          let built = play (submit host ready (View_state.Build 1)) in
          assert_equal 1 (View_state.square built.view 1 |> Option.get).houses;
          let sold = play (submit host built (View_state.Sell 1)) in
          await_play guest sold;
          assert_equal 0 (View_state.square sold.view 1 |> Option.get).houses))

let jail_commands_round_trip () =
  with_server
    ~decks:
      (decks
         {|{"chance":[{"text":"Go to jail.","effect":{"kind":"go_to_jail"}}],"community_chest":[{"text":"Collect $10.","effect":{"kind":"collect","amount":10}}]}|})
    ~roll:(queue [ (3, 4); (1, 1); (2, 6) ])
    (fun host port ->
      let guest = join port "Blake" in
      Fun.protect ~finally:(fun () -> Lan.close guest) (fun () ->
          let start = play (Lan.start host) in
          let drawn = play (submit host start Roll) in
          let jailed = play (submit host drawn Ack_card) in
          assert_bool "in jail" (player jailed host).in_jail;
          let chest = play (submit guest jailed Roll) in
          let again = play (submit guest chest Ack_card) in
          let host_turn = play (submit guest again Roll) in
          await_play host host_turn;
          let free = play (submit host host_turn View_state.Pay_jail) in
          await_play guest free;
          assert_bool "paid the fine" (not (player free host).in_jail);
          assert_equal 1450 (player free host).cash))

let jail_card_round_trip () =
  with_server
    ~decks:
      (decks
         {|{"chance":[{"text":"Go to jail.","effect":{"kind":"go_to_jail"}}],"community_chest":[{"text":"Get out of jail free.","effect":{"kind":"get_out_of_jail_free"}}]}|})
    ~roll:(queue [ (1, 1); (2, 3); (4, 6) ])
    (fun host port ->
      let guest = join port "Blake" in
      Fun.protect ~finally:(fun () -> Lan.close guest) (fun () ->
          let start = play (Lan.start host) in
          let drawn = play (submit host start Roll) in
          let kept = play (submit host drawn Ack_card) in
          assert_equal 1 (List.length (player kept host).cards);
          let chance = play (submit host kept Roll) in
          let jailed = play (submit host chance Ack_card) in
          assert_bool "jailed with the card" (player jailed host).in_jail;
          let host_turn = play (submit guest jailed Roll) in
          let free = play (submit host host_turn View_state.Use_jail_card) in
          await_play guest free;
          assert_bool "card used" (not (player free host).in_jail);
          assert_equal 0 (List.length (player free host).cards)))

let lobby_screen () =
  let you = "p1" in
  let lobby =
    {
      Room.revision = 0;
      host = you;
      members =
        [
          { id = you; name = "Alex"; connected = true };
          { id = "p2"; name = "Blake"; connected = false };
        ];
      chat = [];
    }
  in
  let host_text =
    View.plain (View_lobby.render ~port:3110 ~you lobby View_lobby.initial)
  in
  assert_bool "host sees Start" (let n = String.length "Start" in
    let rec go i =
      if i + n > String.length host_text then false
      else if String.sub host_text i n = "Start" then true
      else go (i + 1)
    in
    go 0);
  assert_bool "disconnected seat is marked"
    (let needle = "disconnected" in
     let n = String.length needle in
     let rec go i =
       if i + n > String.length host_text then false
       else if String.sub host_text i n = needle then true
       else go (i + 1)
     in
     go 0);
  let guest =
    View.plain
      (View_lobby.render ~port:3110 ~you:"p2"
         { lobby with host = "p1" }
         View_lobby.initial)
  in
  assert_bool "guest has no Start row"
    (let needle = "Start" in
     let n = String.length needle in
     let rec go i =
       if i + n > String.length guest then true
       else if String.sub guest i n = needle then false
       else go (i + 1)
     in
     go 0);
  let ui =
    match View_lobby.update ~host:true View_lobby.initial (View.Tab) with
    | Stay ui -> ui
    | _ -> assert_failure "tab should move to Start"
  in
  match View_lobby.update ~host:true ui View.Enter with
  | Start -> ()
  | _ -> assert_failure "Enter on Start should start"

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  run_test_tt_main
    ("lan"
    >::: [
           ("host and guest play complete turns" >:: fun _ -> full_turns ());
           ("a tax payment reaches the guest" >:: fun _ -> tax_round_trip ());
           ( "chat reaches the other player and a trade can finish" >:: fun _ ->
             chat_and_trade () );
           ("the recipient can decline a trade" >:: fun _ -> decline_trade ());
           ( "reject malformed, forged and illegal actions" >:: fun _ ->
             rejects_raw_requests () );
           ( "guest detects that the host ended the game" >:: fun _ ->
             guest_observes_host_end () );
           ("a dropped guest reclaims the same seat" >:: fun _ -> guest_can_rejoin ());
           ( "a reconnect keeps a guest's pending purchase" >:: fun _ ->
             guest_reconnects_during_purchase () );
           ( "join times out when an upgraded server stays silent" >:: fun _ ->
             join_times_out_after_upgrade () );
           ( "a connected name cannot be taken" >:: fun _ ->
             duplicate_name_is_rejected () );
           ("start needs the host and two players" >:: fun _ -> start_rules ());
           ( "three players chat, then play in join order" >:: fun _ ->
             three_players_chat_then_play () );
           ( "four connected players finish a round and see the same balances" >::
             fun _ -> four_players_finish_a_round () );
           ( "join fails when nobody is listening" >:: fun _ -> join_without_host ()
           );
           ( "host rejects bad handshakes and accepts the next guest"
           >:: fun _ -> join_after_rejected_handshakes () );
           ( "host times out a silent peer and accepts the next guest"
           >:: fun _ -> join_after_silent_peer () );
           ("the lobby shows Start only to the host" >:: fun _ -> lobby_screen ());
           ( "mortgage and unmortgage reach the other player" >:: fun _ ->
             mortgage_round_trip () );
           ( "build and sell reach the other player" >:: fun _ ->
             build_and_sell_round_trip () );
           ("paying the jail fine reaches the guest" >:: fun _ ->
             jail_commands_round_trip ());
           ( "a jail card can be kept and used" >:: fun _ ->
             jail_card_round_trip () );
         ])
