type snapshot = {
  revision : int;
  view : View_state.t;
}

type t = {
  roll : unit -> int * int;
  mutex : Mutex.t;
  mutable game : Game.t;
  mutable revision : int;
  mutable chat : View_state.chat_message list;
}

let keep_chat chat =
  let extra = List.length chat - 50 in
  if extra <= 0 then chat else List.drop extra chat

let create ~roll ?(chat = []) game =
  {
    roll;
    game;
    revision = 0;
    chat = keep_chat chat;
    mutex = Mutex.create ();
  }

let take_snapshot t =
  let view = Play.snapshot t.game in
  (* Keep enough history for the terminal without growing every poll
     response. *)
  let log = view.log |> List.rev |> List.take 40 |> List.rev in
  { revision = t.revision; view = { view with log; chat = t.chat } }

let clean_chat text =
  let text = String.trim text in
  if text = "" then Error "Say something."
  else if String.length text > 200 then Error "That message is too long."
  else if String.exists (fun c -> c < ' ' || c = '\127') text then
    Error "Message contains control characters."
  else Ok text

let check_chat = clean_chat

let add_system t text =
  Mutex.protect t.mutex (fun () ->
      let message =
        { View_state.sender = None; author = ""; text; kind = System }
      in
      t.chat <- keep_chat (t.chat @ [ message ]);
      t.revision <- t.revision + 1;
      take_snapshot t)

let send_chat t ~player text =
  Mutex.protect t.mutex (fun () ->
      match
        List.find_opt
          (fun (p : Game.player) -> p.id = player)
          (Game.players t.game)
      with
      | None -> Error "That player is not in the game."
      | Some author -> (
          match clean_chat text with
          | Error msg -> Error msg
          | Ok text ->
              let message =
                {
                  View_state.sender = Some player;
                  author = author.name;
                  text;
                  kind = Chat;
                }
              in
              t.chat <- keep_chat (t.chat @ [ message ]);
              t.revision <- t.revision + 1;
              Ok (take_snapshot t)))

let snapshot t = Mutex.protect t.mutex (fun () -> take_snapshot t)

let submit t ~player ~revision cmd =
  Mutex.protect t.mutex (fun () ->
      let turn_action =
        match cmd with
        | View_state.Roll | Buy | Pass | Pay | Ack_card | Pay_jail | Use_jail_card
        | Roll_doubles | Build _ | Sell _ | Mortgage _ | Unmortgage _ ->
            true
        | _ -> false
      in
      if revision <> t.revision then Error "The board changed. Try again."
      else if turn_action && player <> (Game.current t.game).id then
        Error "Wait for your turn."
      else
        match cmd with
        | View_state.Roll
        | Buy
        | Pass
        | Pay
        | Ack_card
        | Pay_jail
        | Use_jail_card
        | Roll_doubles
        | Build _
        | Sell _
        | Mortgage _
        | Unmortgage _
        | Propose_trade _
        | Accept_trade
        | Decline_trade
        | Cancel_trade ->
            Play.try_apply_as ~actor:player ~roll:t.roll cmd t.game
            |> Result.map (fun game ->
                t.game <- game;
                t.revision <- t.revision + 1;
                take_snapshot t)
        | _ -> Error "This command is unavailable in LAN play.")
