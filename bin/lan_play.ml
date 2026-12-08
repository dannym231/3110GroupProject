open Monopoly

let poll_interval = 0.15
let next_poll () = Unix.gettimeofday () +. poll_interval

let reason = function
  | Lan.Rejected reason | Lan.Disconnected reason | Lan.Ended reason -> reason

let state_for_player local_player (snapshot : Session.snapshot) error =
  let state = snapshot.view in
  let menu =
    if state.current = local_player then state.menu
    else
      List.filter
        (fun (item : View_state.menu_item) -> item.command = View_state.Quit)
        state.menu
  in
  let log =
    match error with
    | None -> state.log
    | Some reason -> state.log @ [ reason ]
  in
  { state with menu; log }

let show_reconnect size message =
  View.show
    [
      View_style.title "MONOPOLY";
      View_style.line "";
      View_style.line "Reconnecting...";
      View_style.line message;
      View_style.line "";
      View_style.line "Esc or Q quits";
    ]

let rec reconnect session size message =
  show_reconnect size message;
  let rec pause until =
    if Unix.gettimeofday () >= until then `Again
    else
      match View.poll_event ~size with
      | Some (Key Escape)
      | Some (Key (Letter ('q' | 'Q')))
      | Some End_of_input ->
          `Quit
      | Some (Resize size) ->
          show_reconnect size message;
          pause until
      | _ -> pause until
  in
  match pause (Unix.gettimeofday () +. 0.5) with
  | `Quit -> ()
  | `Again -> (
      match Lan.reconnect session with
      | Ok (Lan.Play snapshot) -> game session snapshot size
      | Ok (Lan.Lobby lobby) -> lobby_loop session lobby size
      | Error (Lan.Ended reason) -> failwith reason
      | Error (Lan.Rejected reason) -> failwith reason
      | Error (Lan.Disconnected reason) -> reconnect session size reason)

and game session snapshot size =
  let local_player = Lan.player session in
  let rec loop snapshot ui size error due ~redraw =
    let state = state_for_player local_player snapshot error in
    if redraw then View.show (View.render ~size ~ui state);
    if Unix.gettimeofday () >= due then
      match Lan.poll session with
      | Ok (Lan.Play fresh) when fresh.revision = snapshot.revision ->
          loop snapshot ui size error (next_poll ()) ~redraw:false
      | Ok (Lan.Play fresh) ->
          loop fresh
            (View.reconcile fresh.view ui)
            size None (next_poll ()) ~redraw:true
      | Ok (Lan.Lobby _) -> loop snapshot ui size error (next_poll ()) ~redraw:false
      | Error (Lan.Ended reason) -> failwith reason
      | Error (Lan.Disconnected _) when Lan.is_host session ->
          failwith "The connection closed."
      | Error (Lan.Disconnected reason) -> reconnect session size reason
      | Error (Lan.Rejected reason) ->
          loop snapshot ui size (Some reason) (next_poll ()) ~redraw:true
    else
      match View.poll_event ~size with
      | None -> loop snapshot ui size error due ~redraw:false
      | Some (Resize size) -> loop snapshot ui size error due ~redraw:true
      | Some End_of_input -> ()
      | Some (Key key) -> (
          let next_ui, command = View.update ~size state ui key in
          let show = ui <> next_ui || Option.is_some error in
          match command with
          | Some View_state.Quit -> ()
          | Some (View_state.Send_chat text) -> (
              match Lan.send_chat session text with
              | Ok (Lan.Play fresh) ->
                  loop fresh
                    (View.reconcile fresh.view next_ui)
                    size None (next_poll ()) ~redraw:true
              | Ok (Lan.Lobby _) ->
                  loop snapshot next_ui size None due ~redraw:show
              | Error (Lan.Rejected reason) ->
                  loop snapshot next_ui size (Some reason) due ~redraw:true
              | Error (Lan.Ended reason) -> failwith reason
              | Error (Lan.Disconnected reason) when Lan.is_host session ->
                  failwith reason
              | Error (Lan.Disconnected reason) -> reconnect session size reason)
          | Some command -> (
              let command =
                match command with
                | View_state.Cancel_trade -> View_state.Decline_trade
                | command -> command
              in
              match command with
              | Roll | Buy | Pass | Pay | Ack_card | Pay_jail | Use_jail_card
              | Roll_doubles | Build _ | Sell _ | Mortgage _ | Unmortgage _
              | Accept_trade | Decline_trade | Propose_trade _ -> (
                  match
                    Lan.submit session ~revision:snapshot.revision command
                  with
                  | Ok (Lan.Play fresh) ->
                      loop fresh
                        (View.reconcile fresh.view next_ui)
                        size None (next_poll ()) ~redraw:true
                  | Ok (Lan.Lobby _) ->
                      loop snapshot next_ui size None due ~redraw:show
                  | Error (Lan.Rejected reason) ->
                      loop snapshot next_ui size (Some reason) due ~redraw:true
                  | Error (Lan.Ended reason) -> failwith reason
                  | Error (Lan.Disconnected reason) when Lan.is_host session ->
                      failwith reason
                  | Error (Lan.Disconnected reason) ->
                      reconnect session size reason)
              | _ -> loop snapshot next_ui size None due ~redraw:show)
          | None -> loop snapshot next_ui size None due ~redraw:show)
  in
  loop snapshot
    (View.initial ~local_player snapshot.view)
    size None (next_poll ()) ~redraw:true

and lobby_loop session lobby size =
  let rec loop lobby ui size due ~redraw =
    let you = Lan.player session in
    let host = you = lobby.Room.host in
    if redraw then
      View.show
        (View_lobby.render ~size ~port:(Lan.port session) ~you lobby ui);
    if Unix.gettimeofday () >= due then
      match Lan.poll session with
      | Ok (Lan.Lobby fresh) when fresh.revision = lobby.revision ->
          loop lobby ui size (next_poll ()) ~redraw:false
      | Ok (Lan.Lobby fresh) -> loop fresh ui size (next_poll ()) ~redraw:true
      | Ok (Lan.Play snapshot) -> game session snapshot size
      | Error (Lan.Ended reason) -> failwith reason
      | Error (Lan.Disconnected _) when Lan.is_host session ->
          failwith "The connection closed."
      | Error (Lan.Disconnected reason) -> reconnect session size reason
      | Error (Lan.Rejected reason) ->
          loop lobby (View_lobby.report ui reason) size (next_poll ())
            ~redraw:true
    else
      match View.poll_event ~size with
      | None -> loop lobby ui size due ~redraw:false
      | Some (Resize size) -> loop lobby ui size due ~redraw:true
      | Some End_of_input -> ()
      | Some (Key key) -> (
          match View_lobby.update ~host ui key with
          | Quit -> ()
          | Stay ui -> loop lobby ui size due ~redraw:true
          | Send text -> (
              match Lan.send_chat session text with
              | Ok (Lan.Lobby fresh) ->
                  loop fresh (View_lobby.clear_draft ui) size (next_poll ())
                    ~redraw:true
              | Ok (Lan.Play snapshot) -> game session snapshot size
              | Error (Lan.Rejected reason) ->
                  loop lobby (View_lobby.report ui reason) size due ~redraw:true
              | Error (Lan.Ended reason) -> failwith reason
              | Error (Lan.Disconnected reason) when Lan.is_host session ->
                  failwith reason
              | Error (Lan.Disconnected reason) -> reconnect session size reason
              )
          | Start -> (
              match Lan.start session with
              | Ok (Lan.Play snapshot) -> game session snapshot size
              | Ok (Lan.Lobby fresh) ->
                  loop fresh ui size (next_poll ()) ~redraw:true
              | Error (Lan.Rejected reason) ->
                  loop lobby (View_lobby.report ui reason) size due ~redraw:true
              | Error (Lan.Ended reason) -> failwith reason
              | Error (Lan.Disconnected reason) when Lan.is_host session ->
                  failwith reason
              | Error (Lan.Disconnected reason) -> reconnect session size reason
              ))
  in
  loop lobby View_lobby.initial size (next_poll ()) ~redraw:true

let run session =
  match Lan.poll session with
  | Ok (Lan.Lobby lobby) -> lobby_loop session lobby (View.terminal_size ())
  | Ok (Lan.Play snapshot) -> game session snapshot (View.terminal_size ())
  | Error error -> failwith (reason error)
