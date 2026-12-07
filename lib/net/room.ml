type member = {
  id : View_state.player_id;
  name : string;
  connected : bool;
}

type lobby = {
  revision : int;
  host : View_state.player_id;
  members : member list;
  chat : View_state.chat_message list;
}

type phase =
  | Lobby of lobby
  | Play of Session.snapshot

type seat = {
  id : string;
  name : string;
  mutable connected : bool;
}

type t = {
  board : Board.t;
  decks : (Deck.t * Deck.t) option;
  seed : int option;
  roll : unit -> int * int;
  host_id : string;
  mutex : Mutex.t;
  mutable seats : seat list;
  mutable revision : int;
  mutable chat : View_state.chat_message list;
  mutable next_index : int;
  mutable session : Session.t option;
}

let name_error =
  "Enter a player name of 1 to 32 bytes without control characters."

let name_of raw =
  let name = String.trim raw in
  if
    name = ""
    || String.length name > 32
    || String.exists (fun c -> c < ' ' || c = '\127') name
  then Error name_error
  else Ok name

let keep_chat chat =
  let extra = List.length chat - 50 in
  if extra <= 0 then chat else List.drop extra chat

let create ?decks ?seed board ~roll raw =
  match name_of raw with
  | Error reason -> failwith reason
  | Ok name ->
      let host = { id = "p1"; name; connected = true } in
      {
        board;
        decks;
        seed;
        roll;
        host_id = host.id;
        mutex = Mutex.create ();
        seats = [ host ];
        revision = 0;
        chat = [];
        next_index = 2;
        session = None;
      }

let host_id t = t.host_id

let lobby t =
  {
    revision = t.revision;
    host = t.host_id;
    members =
      List.map
        (fun seat ->
          ({
             id = seat.id;
             name = seat.name;
             connected = seat.connected;
           }
            : member))
        t.seats;
    chat = t.chat;
  }

let phase t =
  match t.session with
  | None -> Lobby (lobby t)
  | Some session -> Play (Session.snapshot session)

let find t id = List.find_opt (fun seat -> seat.id = id) t.seats

let connected t id =
  match find t id with
  | Some seat -> seat.connected
  | None -> false

let join t raw =
  Mutex.protect t.mutex (fun () ->
      match name_of raw with
      | Error reason -> Error reason
      | Ok name -> (
          match List.find_opt (fun seat -> seat.name = name) t.seats with
          | Some seat when seat.connected ->
              Error (name ^ " is already in the room.")
          | Some seat -> (
              (* shortcut: reclaim is by name, add a resume token if a dropped
                 seat must not be stealable *)
              seat.connected <- true;
              match t.session with
              | None ->
                  t.revision <- t.revision + 1;
                  Ok (seat.id, phase t)
              | Some session ->
                  ignore (Session.add_system session (name ^ " reconnected."));
                  Ok (seat.id, phase t))
          | None -> (
              match t.session with
              | Some _ -> Error "The game has already started."
              | None ->
                  let id = "p" ^ string_of_int t.next_index in
                  t.next_index <- t.next_index + 1;
                  t.seats <- t.seats @ [ { id; name; connected = true } ];
                  t.revision <- t.revision + 1;
                  Ok (id, phase t))))

let disconnect t id =
  Mutex.protect t.mutex (fun () ->
      match find t id with
      | None -> None
      | Some seat when not seat.connected -> None
      | Some seat -> (
          match t.session with
          | None ->
              t.seats <- List.filter (fun other -> other.id <> id) t.seats;
              t.revision <- t.revision + 1;
              Some (phase t)
          | Some session ->
              seat.connected <- false;
              Some
                (Play (Session.add_system session (seat.name ^ " disconnected.")))))

let chat t ~player text =
  Mutex.protect t.mutex (fun () ->
      if not (connected t player) then Error "That player is not in the room."
      else
        match t.session with
        | Some session ->
            Session.send_chat session ~player text
            |> Result.map (fun snapshot -> Play snapshot)
        | None -> (
            match Session.check_chat text with
            | Error reason -> Error reason
            | Ok text ->
                let author =
                  match find t player with
                  | Some seat -> seat.name
                  | None -> player
                in
                let message =
                  {
                    View_state.sender = Some player;
                    author;
                    text;
                    kind = Chat;
                  }
                in
                t.chat <- keep_chat (t.chat @ [ message ]);
                t.revision <- t.revision + 1;
                Ok (phase t)))

let start t ~player =
  Mutex.protect t.mutex (fun () ->
      if player <> t.host_id then Error "Only the host can start."
      else if Option.is_some t.session then Error "The game has already started."
      else
        let playing = List.filter (fun seat -> seat.connected) t.seats in
        if List.length playing < 2 then Error "Need at least two players."
        else
          let game =
            Game.create ?decks:t.decks ?seed:t.seed t.board
              (List.map (fun seat -> (seat.id, seat.name)) playing)
          in
          let session = Session.create ~roll:t.roll ~chat:t.chat game in
          t.session <- Some session;
          Ok (Play (Session.snapshot session)))

let submit t ~player ~revision cmd =
  Mutex.protect t.mutex (fun () ->
      match t.session with
      | None -> Error "The game has not started."
      | Some session when not (connected t player) ->
          Error "That player is not in the room."
      | Some session ->
          Session.submit session ~player ~revision cmd
          |> Result.map (fun snapshot -> Play snapshot))
