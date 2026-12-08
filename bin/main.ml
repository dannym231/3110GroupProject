open Monopoly

let dump () =
  List.iter
    (fun id ->
      let tour = View_dummy.jump id in
      let state = View_dummy.snapshot tour in
      Printf.printf "===== %s =====\n%s\n\n" id
        (View.plain
           (View.render ~demo:true ~preview:(View_dummy.is_preview tour) state)))
    (View_dummy.ids ())

let with_play run =
  View.with_terminal run;
  print_endline "Bye."

let require_tty () =
  if View.isatty () then ()
  else (
    prerr_endline "monopoly: not a terminal; use --dump";
    exit 1)

let remember chat msg =
  let chat = chat @ [ msg ] in
  let extra = List.length chat - 50 in
  if extra <= 0 then chat else List.drop extra chat

let spoken (state : View_state.t) text =
  {
    View_state.sender = Some state.current;
    author = View_state.player_name state state.current;
    text;
    kind = Chat;
  }

let system text =
  { View_state.sender = None; author = ""; text; kind = View_state.System }

let actor_for (state : View_state.t) = function
  | View_state.Accept_trade | View_state.Decline_trade -> (
      match state.pending_trade with
      | Some trade -> trade.request.player
      | None -> state.current)
  | View_state.Cancel_trade -> (
      match state.pending_trade with
      | Some trade -> trade.offer.player
      | None -> state.current)
  | _ -> state.current

let tour () =
  let rec loop tour_state ui size chat ~redraw =
    let state = { (View_dummy.snapshot tour_state) with chat } in
    if redraw then
      View.show
        (View.render ~size ~ui ~demo:true
           ~preview:(View_dummy.is_preview tour_state)
           state);
    match View.read_event ~size with
    | View.Resize size -> loop tour_state ui size chat ~redraw:true
    | End_of_input -> ()
    | Key key -> (
        let next_ui, command = View.update ~demo:true ~size state ui key in
        match command with
        | Some View_state.Quit -> ()
        | Some (View_state.Send_chat text) ->
            loop tour_state
              (View.reconcile state next_ui)
              size
              (remember chat (spoken state text))
              ~redraw:true
        | Some
            ( View_state.Propose_trade _
            | Accept_trade
            | Decline_trade
            | Cancel_trade ) ->
            loop tour_state
              (View.reconcile state next_ui)
              size
              (remember chat
                 (system "Preview only. Trades run in a real game."))
              ~redraw:true
        | _ ->
            let next =
              Option.fold ~none:tour_state
                ~some:(View_dummy.apply tour_state)
                command
            in
            let next_ui = View.reconcile (View_dummy.snapshot next) next_ui in
            if next <> tour_state then loop next next_ui size chat ~redraw:true
            else loop tour_state next_ui size chat ~redraw:(next_ui <> ui))
  in
  let opening = View_dummy.jump "opening" in
  require_tty ();
  with_play (fun () ->
      loop opening
        (View.initial (View_dummy.snapshot opening))
        (View.terminal_size ()) [] ~redraw:true)

(* Seconds to pause after each computer move, so people can follow it. *)
let bot_delay = 0.6

let play ?seed ?(bots = []) game =
  let roll = Dice.roller ?seed () in
  let bot_move game = List.find_map (fun id -> Bot.act ~roll game id) bots in
  let rec loop game ui size chat ~redraw =
    let state = { (Play.snapshot game) with chat } in
    if redraw then View.show (View.render ~size ~ui state);
    match bot_move game with
    | Some next -> (
        let deadline = Unix.gettimeofday () +. bot_delay in
        let rec wait size =
          if Unix.gettimeofday () >= deadline then `Go size
          else
            match View.poll_event ~size with
            | Some (View.Resize size) ->
                let state = { (Play.snapshot game) with chat } in
                View.show (View.render ~size ~ui state);
                wait size
            | Some End_of_input -> `Quit
            | Some (Key (Letter ('q' | 'Q'))) -> `Quit
            | Some (Key _) | None -> wait size
        in
        match wait size with
        | `Quit -> ()
        | `Go size ->
            let state = { (Play.snapshot next) with chat } in
            loop next (View.reconcile state ui) size chat ~redraw:true)
    | None -> (
    match View.read_event ~size with
    | View.Resize size -> loop game ui size chat ~redraw:true
    | End_of_input -> ()
    | Key key -> (
        let next_ui, command = View.update ~size state ui key in
        let keep game chat =
          let state = { (Play.snapshot game) with chat } in
          loop game (View.reconcile state next_ui) size chat ~redraw:true
        in
        match command with
        | Some View_state.Quit -> ()
        | Some (View_state.Next | View_state.Prev) ->
            loop game next_ui size chat ~redraw:(next_ui <> ui)
        | Some (View_state.Send_chat text) ->
            keep game (remember chat (spoken state text))
        | Some
            (( View_state.Propose_trade _
             | Accept_trade
             | Decline_trade
             | Cancel_trade ) as cmd) -> (
            match
              Play.try_apply_as ~actor:(actor_for state cmd) ~roll cmd game
            with
            | Ok game -> keep game chat
            | Error msg -> keep (Game.note msg game) chat)
        | Some cmd -> keep (Play.apply ~roll cmd game) chat
        | None ->
            loop game
              (View.reconcile state next_ui)
              size chat ~redraw:(next_ui <> ui)))
  in
  require_tty ();
  with_play (fun () ->
      let state = Play.snapshot game in
      loop game (View.initial state) (View.terminal_size ()) [] ~redraw:true)

let die msg =
  prerr_endline msg;
  exit 1

let players_of = function
  | [] -> [ ("alex", "Alex"); ("blake", "Blake") ]
  | names -> List.map (fun name -> (name, name)) names

let load_board () =
  match Board.load "data/board.json" with
  | Error msg -> die ("monopoly: " ^ msg)
  | Ok board when Board.size board <> 40 ->
      die "monopoly: the terminal board is 40 squares"
  | Ok board -> board

let load_decks board =
  match Deck.load ~squares:(Board.size board) "data/cards.json" with
  | Error msg -> die ("monopoly: " ^ msg)
  | Ok decks -> decks

let start ?seed ?(bots = []) names =
  let board = load_board () in
  let decks = load_decks board in
  let game =
    try Game.create ~decks ?seed board (players_of names)
    with Invalid_argument msg -> die ("monopoly: " ^ msg)
  in
  play ?seed ~bots game

let usage () =
  prerr_endline
    "usage: monopoly [--dump | --tour | --seed N] [--bot NAME ...] [name ...]\n\
    \       monopoly --host NAME [--port PORT] [--seed N]\n\
    \       monopoly --join HOST NAME [--port PORT]\n\
    \       monopoly with no arguments opens the setup screen";
  exit 2

let run_lan_exn open_game =
  require_tty ();
  let previous_int =
    Sys.signal Sys.sigint (Sys.Signal_handle (fun _ -> raise Sys.Break))
  in
  let previous_pipe = Sys.signal Sys.sigpipe Sys.Signal_ignore in
  Fun.protect
    ~finally:(fun () ->
      Sys.set_signal Sys.sigint previous_int;
      Sys.set_signal Sys.sigpipe previous_pipe)
    (fun () ->
      let game = open_game () in
      Fun.protect
        ~finally:(fun () -> Lan.close game)
        (fun () -> with_play (fun () -> Lan_play.run game)))

let lan_error = function
  | Failure msg -> "monopoly: " ^ msg
  | Unix.Unix_error (error, operation, _) ->
      Printf.sprintf "monopoly: %s: %s" operation (Unix.error_message error)
  | exn -> raise exn

let run_lan open_game =
  try run_lan_exn open_game with
  | Failure _ | Unix.Unix_error _ as exn -> die (lan_error exn)

let open_host ~port ?seed name =
  let board = load_board () in
  let decks = load_decks board in
  let roll = Dice.roller ?seed () in
  Lan.host ~addr:"0.0.0.0" ~port ~board ~roll ~name ~decks ?seed ()

let host ~port ?seed name = run_lan (fun () -> open_host ~port ?seed name)

let rec lan_options ~allow_seed port seed = function
  | [] -> (Option.value port ~default:Lan.default_port, seed)
  | "--port" :: value :: rest when Option.is_none port -> (
      match int_of_string_opt value with
      | Some p when p > 0 && p <= 65535 ->
          lan_options ~allow_seed (Some p) seed rest
      | _ -> usage ())
  | "--seed" :: value :: rest when allow_seed && Option.is_none seed -> (
      match int_of_string_opt value with
      | Some n -> lan_options ~allow_seed port (Some n) rest
      | None -> usage ())
  | _ -> usage ()

(* Names in seat order; [--bot NAME] adds a computer player in that seat. *)
let rec split_seed seed names bots = function
  | [] -> Some (seed, List.rev names, List.rev bots)
  | "--seed" :: n :: rest -> (
      match (seed, int_of_string_opt n) with
      | None, Some n -> split_seed (Some n) names bots rest
      | _ -> None)
  | "--bot" :: name :: rest when not (String.starts_with ~prefix:"--" name) ->
      split_seed seed (name :: names) (name :: bots) rest
  | arg :: _ when String.starts_with ~prefix:"--" arg -> None
  | name :: rest -> split_seed seed (name :: names) bots rest

let setup form =
  require_tty ();
  View.with_terminal (fun () ->
      let rec loop form size =
        View.show (View_setup.render ~size form);
        match View.read_event ~size with
        | View.Resize size -> loop form size
        | End_of_input -> None
        | Key key -> (
            match View_setup.update form key with
            | View_setup.Quit -> None
            | Stay form -> loop form size
            | Launch choice -> Some (form, choice))
      in
      loop form (View.terminal_size ()))

let rec launch form =
  match setup form with
  | None -> ()
  | Some (_, View_setup.Local { names; seed; bots }) -> start ?seed ~bots names
  | Some (form, View_setup.Host { name; port; seed }) -> (
      try run_lan_exn (fun () -> open_host ~port ?seed name)
      with
      | Failure _ | Unix.Unix_error _ as exn ->
          launch (View_setup.with_error form (lan_error exn)))
  | Some (form, View_setup.Join { address; name; port }) -> (
      try run_lan_exn (fun () -> Lan.join ~address ~port ~name) with
      | Failure _ | Unix.Unix_error _ as exn ->
          launch (View_setup.with_error form (lan_error exn)))

let run = function
  | [] -> launch (View_setup.initial ~port:Lan.default_port)
  | [ "--dump" ] -> dump ()
  | [ "--tour" ] -> tour ()
  | "--host" :: name :: options ->
      let port, seed = lan_options ~allow_seed:true None None options in
      host ~port ?seed name
  | "--join" :: address :: name :: options ->
      let port, _ = lan_options ~allow_seed:false None None options in
      run_lan (fun () -> Lan.join ~address ~port ~name)
  | args -> (
      match split_seed None [] [] args with
      | None -> usage ()
      | Some (_, [ _ ], _) ->
          prerr_endline "monopoly: need at least two players";
          exit 2
      | Some (seed, names, bots) -> start ?seed ~bots names)

let () = try run (List.tl (Array.to_list Sys.argv)) with Sys.Break -> exit 130
