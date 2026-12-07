open Lwt.Infix

module Frame = Websocket.Frame
module Client = Websocket_lwt_unix.Connected_client

let default_port = 3110
let max_frame = 262_144
let request_timeout = 3.

type guest = {
  id : string;
  send : Frame.t -> unit Lwt.t;
  mutable gone : bool;
}

type server = {
  room : Room.t;
  wake : unit Lwt.u option ref;
  guests : (string, guest) Hashtbl.t;
  gate : Lwt_mutex.t;
}

type waiter = {
  gen : int;
  id : int;
  mutable result : (Room.phase, error) result option;
}

and error =
  | Rejected of string
  | Disconnected of string
  | Ended of string

exception Join_error of error

type link = {
  mutex : Mutex.t;
  mutable gen : int;
  mutable phase : Room.phase option;
  mutable failure : error option;
  mutable player : string;
  mutable next_id : int;
  mutable send : string -> unit Lwt.t;
  mutable close : unit -> unit Lwt.t;
  mutable handshake : (string * Room.phase, error) result option;
  waiters : (int, waiter) Hashtbl.t;
}

type role =
  | Host of {
      server : server;
      port : int;
    }
  | Guest of {
      address : string;
      port : int;
      name : string;
      link : link;
    }

type t = {
  mutable player : string;
  role : role;
  closed : bool Atomic.t;
}

type wire = { conn : Websocket_lwt_unix.conn }

type phase = Room.phase =
  | Lobby of Room.lobby
  | Play of Session.snapshot

let text_frame content = Frame.create ~opcode:Frame.Opcode.Text ~content ()

let pong content = Frame.create ~opcode:Frame.Opcode.Pong ~content ()

let connection_error = function
  | End_of_file -> "The connection closed."
  | Failure reason -> reason
  | Lwt_unix.Timeout -> "Timed out waiting for the other player."
  | Unix.Unix_error (error, operation, _) ->
      Printf.sprintf "%s: %s" operation (Unix.error_message error)
  | exn -> Printexc.to_string exn

module Runtime = struct
  type 'a box = {
    mutable res : 'a option;
    mutex : Mutex.t;
    cond : Condition.t;
  }

  let jobs = Queue.create ()
  let jobs_mutex = Mutex.create ()
  let ready_mutex = Mutex.create ()
  let ready = Condition.create ()
  let ready_flag = ref false
  let started = ref false
  let notify_id = ref 0

  let drain () =
    let batch =
      Mutex.protect jobs_mutex (fun () ->
          let items = Queue.to_seq jobs |> List.of_seq in
          Queue.clear jobs;
          items)
    in
    List.iter (fun job -> Lwt.async job) batch

  let start () =
    ignore
      (Thread.create
         (fun () ->
           Mirage_crypto_rng_unix.use_default ();
           let forever, _ = Lwt.wait () in
           Lwt_main.run
             (notify_id := Lwt_unix.make_notification ~once:false drain;
              Mutex.lock ready_mutex;
              ready_flag := true;
              Condition.signal ready;
              Mutex.unlock ready_mutex;
              forever))
         ())

  let ensure () =
    Mutex.lock ready_mutex;
    if not !started then (
      started := true;
      start ();
      while not !ready_flag do
        Condition.wait ready ready_mutex
      done);
    Mutex.unlock ready_mutex

  let run f =
    ensure ();
    let box = { res = None; mutex = Mutex.create (); cond = Condition.create () } in
    let job () =
      Lwt.catch
        (fun () -> f () >|= fun value -> Ok value)
        (fun exn -> Lwt.return (Error exn))
      >|= fun result ->
      Mutex.lock box.mutex;
      box.res <- Some result;
      Condition.signal box.cond;
      Mutex.unlock box.mutex
    in
    Mutex.lock jobs_mutex;
    Queue.add job jobs;
    Mutex.unlock jobs_mutex;
    Lwt_unix.send_notification !notify_id;
    Mutex.lock box.mutex;
    while box.res = None do
      Condition.wait box.cond box.mutex
    done;
    let result = Option.get box.res in
    Mutex.unlock box.mutex;
    match result with
    | Ok value -> value
    | Error exn -> raise exn
end

let make_sender write =
  let chain = ref (Lwt.return_unit) in
  fun frame ->
    let next =
      !chain >>= fun () -> Lwt_unix.with_timeout request_timeout (fun () -> write frame)
    in
    chain := Lwt.catch (fun () -> next) (fun _ -> Lwt.return_unit);
    next

let endpoint address port =
  let ip =
    match Ipaddr.of_string address with
    | Ok ip -> ip
    | Error _ -> (
        match
          Unix.getaddrinfo address (string_of_int port)
            [ Unix.AI_FAMILY Unix.PF_INET; Unix.AI_SOCKTYPE Unix.SOCK_STREAM ]
        with
        | { Unix.ai_addr = Unix.ADDR_INET (addr, _); _ } :: _ ->
            Ipaddr_unix.of_inet_addr addr
        | _ -> failwith ("Could not resolve host " ^ address ^ "."))
  in
  ( `TCP (`IP ip, `Port port),
    Uri.of_string (Printf.sprintf "ws://%s:%d/" address port) )

let connect_socket address port =
  let mode, uri = endpoint address port in
  Websocket_lwt_unix.connect mode uri

let listen addr port =
  let fd = Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt.catch
    (fun () ->
      Lwt_unix.setsockopt fd Unix.SO_REUSEADDR true;
      Lwt_unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_of_string addr, port))
      >>= fun () ->
      Lwt_unix.listen fd 128;
      let bound =
        match Lwt_unix.getsockname fd with
        | Unix.ADDR_INET (_, bound) -> bound
        | Unix.ADDR_UNIX _ -> failwith "expected a TCP port"
      in
      Lwt.return (fd, bound))
    (fun exn -> Lwt_unix.close fd >>= fun () -> Lwt.fail exn)

let new_link () =
  {
    mutex = Mutex.create ();
    gen = 0;
    phase = None;
    failure = None;
    player = "";
    next_id = 1;
    send = (fun _ -> Lwt.fail (Failure "Not connected."));
    close = (fun () -> Lwt.return_unit);
    handshake = None;
    waiters = Hashtbl.create 8;
  }

let protect_link link f = Mutex.protect link.mutex f

let fail_link link gen error =
  protect_link link (fun () ->
      if link.gen = gen && link.failure = None then (
        link.failure <- Some error;
        Hashtbl.iter
          (fun _ waiter ->
            if waiter.result = None then waiter.result <- Some (Error error))
          link.waiters;
        Hashtbl.clear link.waiters))

let set_phase link gen phase =
  protect_link link (fun () ->
      if link.gen = gen then link.phase <- Some phase)

let complete link gen id result =
  protect_link link (fun () ->
      if link.gen = gen then
        match Hashtbl.find_opt link.waiters id with
        | None -> ()
        | Some waiter ->
            Hashtbl.remove link.waiters id;
            waiter.result <- Some result)

let rec fanout server ~except phase =
  let frame =
    text_frame (Protocol.encode_response (Update { id = None; phase }))
  in
  let guests = Hashtbl.fold (fun _ guest acc -> guest :: acc) server.guests [] in
  Lwt_list.iter_p
    (fun (guest : guest) ->
      if guest.gone || guest.id = except then Lwt.return_unit
      else
        Lwt.catch (fun () -> guest.send frame) (fun _ -> drop server guest))
    guests

and drop server guest =
  if guest.gone then Lwt.return_unit
  else (
    guest.gone <- true;
    Hashtbl.remove server.guests guest.id;
    (match Room.disconnect server.room guest.id with
    | None -> ()
    | Some _ ->
        Lwt.async (fun () ->
            Lwt_mutex.with_lock server.gate (fun () ->
                fanout server ~except:"" (Room.phase server.room))));
    Lwt.return_unit)

let encode_rejected id reason =
  Protocol.encode_response (Rejected { id; reason })

let answer (server : server) (guest : guest) id result =
  match result with
  | Error reason -> guest.send (text_frame (encode_rejected (Some id) reason))
  | Ok phase ->
      fanout server ~except:guest.id phase >>= fun () ->
      guest.send
        (text_frame (Protocol.encode_response (Update { id = Some id; phase })))

let handle_text (server : server) (guest : guest) raw =
  Lwt_mutex.with_lock server.gate (fun () ->
      match Protocol.decode_request raw with
      | Error reason -> guest.send (text_frame (encode_rejected None reason))
      | Ok (Join _) ->
          guest.send
            (text_frame
               (encode_rejected None
                  "A player has already joined on this connection."))
      | Ok (Chat { id; text }) ->
          answer server guest id (Room.chat server.room ~player:guest.id text)
      | Ok (Start id) ->
          answer server guest id (Room.start server.room ~player:guest.id)
      | Ok (Act { id; revision; command }) ->
          answer server guest id
            (Room.submit server.room ~player:guest.id ~revision command))

let rec session (server : server) (guest : guest) client =
  if guest.gone then Lwt.return_unit
  else
    Lwt.catch
      (fun () -> Client.recv client)
      (fun _ -> drop server guest >>= fun () -> Lwt.return (Frame.close 1000))
    >>= fun frame ->
    if guest.gone then Lwt.return_unit
    else
      match frame.Frame.opcode with
      | Frame.Opcode.Close -> drop server guest
      | Frame.Opcode.Ping ->
          guest.send (pong frame.Frame.content) >>= fun () ->
          session server guest client
      | Frame.Opcode.Text when String.length frame.Frame.content > max_frame ->
          drop server guest
      | Frame.Opcode.Text ->
          Lwt.catch
            (fun () -> handle_text server guest frame.Frame.content)
            (fun _ -> drop server guest)
          >>= fun () -> session server guest client
      | _ -> session server guest client

let send_text send raw = send (text_frame raw)

let rec read_first client send =
  Client.recv client >>= fun frame ->
  match frame.Frame.opcode with
  | Frame.Opcode.Text -> Lwt.return (`Text frame.Frame.content)
  | Frame.Opcode.Ping ->
      send (pong frame.Frame.content) >>= fun () -> read_first client send
  | Frame.Opcode.Close -> Lwt.return `Close
  | _ -> read_first client send

let reject_handshake send reason =
  send_text send (encode_rejected None reason)

let handshake server client =
  let send = make_sender (fun frame -> Client.send client frame) in
  Lwt_unix.with_timeout request_timeout (fun () -> read_first client send)
  >>= function
  | `Close -> Lwt.return_unit
  | `Text raw -> (
      match Protocol.decode_request raw with
      | Ok (Join name) ->
          Lwt_mutex.with_lock server.gate (fun () ->
              match Room.join server.room name with
              | Error reason -> reject_handshake send reason >|= fun () -> None
              | Ok (player, phase) ->
                  let guest = { id = player; send; gone = false } in
                  Hashtbl.replace server.guests player guest;
                  Lwt.catch
                    (fun () ->
                      send_text send
                        (Protocol.encode_response (Joined (player, phase)))
                      >>= fun () ->
                      fanout server ~except:player phase >|= fun () -> Some guest)
                    (fun _ -> drop server guest >|= fun () -> None))
          >>= (function
          | None -> Lwt.return_unit
          | Some guest ->
              Lwt.finalize
                (fun () -> session server guest client)
                (fun () -> drop server guest))
      | Ok _ ->
          reject_handshake send "Join the game before sending requests."
      | Error reason -> reject_handshake send reason)

let handle server client =
  Lwt.catch (fun () -> handshake server client) (fun _ -> Lwt.return_unit)

type join_wait = {
  woken : bool ref;
  wake : (unit, error) result Lwt.u;
  done_ : bool ref;
}

let finish_once woken wake result =
  if not !woken then (
    woken := true;
    Lwt.wakeup_later wake result)

let rec read_guest link gen conn finish joined =
  let stop () = protect_link link (fun () -> link.gen <> gen) in
  if stop () then Lwt.return_unit
  else
    Lwt.catch
      (fun () -> Websocket_lwt_unix.read conn)
      (fun exn ->
        fail_link link gen (Disconnected (connection_error exn));
        finish_once joined.woken joined.wake (Error (Disconnected (connection_error exn)));
        Lwt.return (Frame.close 1000))
    >>= fun frame ->
    if stop () then Lwt.return_unit
    else
      match frame.Frame.opcode with
      | Frame.Opcode.Close ->
          let error =
            match protect_link link (fun () -> link.failure) with
            | Some error -> error
            | None -> Disconnected "The connection closed."
          in
          fail_link link gen error;
          finish_once joined.woken joined.wake (Error error);
          Lwt.return_unit
      | Frame.Opcode.Ping ->
          finish (pong frame.Frame.content) >>= fun () ->
          read_guest link gen conn finish joined
      | Frame.Opcode.Text -> (
          match Protocol.decode_response frame.Frame.content with
          | Error reason ->
              let error = Disconnected reason in
              fail_link link gen error;
              finish_once joined.woken joined.wake (Error error);
              Lwt.return_unit
          | Ok (Ended reason) ->
              let error = Ended reason in
              fail_link link gen error;
              finish_once joined.woken joined.wake (Error error);
              Lwt.return_unit
          | Ok (Joined (player, phase)) ->
              protect_link link (fun () ->
                  if link.gen = gen then (
                    link.player <- player;
                    link.phase <- Some phase;
                    link.failure <- None;
                    link.handshake <- Some (Ok (player, phase))));
              joined.done_ := true;
              finish_once joined.woken joined.wake (Ok ());
              read_guest link gen conn finish joined
          | Ok (Update { id; phase }) ->
              set_phase link gen phase;
              Option.iter (fun id -> complete link gen id (Ok phase)) id;
              read_guest link gen conn finish joined
          | Ok (Rejected { id = Some id; reason }) ->
              complete link gen id (Error (Rejected reason));
              read_guest link gen conn finish joined
          | Ok (Rejected { id = None; reason }) ->
              let error = Rejected reason in
              if not !(joined.done_) then (
                joined.done_ := true;
                fail_link link gen error;
                finish_once joined.woken joined.wake (Error error);
                Lwt.return_unit)
              else read_guest link gen conn finish joined)
      | _ -> read_guest link gen conn finish joined

let join_error = function
  | Join_error error -> error
  | exn -> Disconnected (connection_error exn)

let connect_guest link address port name =
  let ready, wake = Lwt.wait () in
  let joined = { woken = ref false; wake; done_ = ref false } in
  let gen =
    protect_link link (fun () ->
        link.gen <- link.gen + 1;
        link.handshake <- None;
        link.phase <- None;
        link.failure <- None;
        Hashtbl.clear link.waiters;
        link.gen)
  in
  let mode, uri = endpoint address port in
  let previous = protect_link link (fun () -> link.close) in
  Runtime.run (fun () ->
      previous () >>= fun () ->
      Lwt_unix.with_timeout request_timeout (fun () ->
          Websocket_lwt_unix.connect mode uri)
      >>= fun conn ->
      let send = make_sender (fun frame -> Websocket_lwt_unix.write conn frame) in
      let close () =
        Lwt.catch
          (fun () -> Websocket_lwt_unix.close_transport conn)
          (fun _ -> Lwt.return_unit)
      in
      protect_link link (fun () ->
          if link.gen = gen then (
            link.send <- (fun raw -> send (text_frame raw));
            link.close <- close));
      Lwt.async (fun () ->
          Lwt.catch
            (fun () -> read_guest link gen conn send joined)
            (fun exn ->
              let error = join_error exn in
              fail_link link gen error;
              finish_once joined.woken joined.wake (Error error);
              close ()));
      Lwt.catch
        (fun () ->
          Lwt_unix.with_timeout request_timeout (fun () ->
              send (text_frame (Protocol.encode_request (Join name)))
              >>= fun () -> ready)
          >>= function
          | Ok () -> Lwt.return_unit
          | Error error -> Lwt.fail (Join_error error))
        (fun exn ->
          fail_link link gen (join_error exn);
          close () >>= fun () -> Lwt.fail exn));
  match protect_link link (fun () -> link.handshake) with
  | Some (Ok (player, phase)) -> (player, phase)
  | Some (Error (Rejected reason | Disconnected reason | Ended reason)) ->
      failwith reason
  | None -> failwith "Timed out waiting for the other player."

let guest_call link build =
  let prepared =
    protect_link link (fun () ->
        match link.failure with
        | Some error -> Error error
        | None ->
            let id = link.next_id in
            link.next_id <- id + 1;
            let waiter = { gen = link.gen; id; result = None } in
            Hashtbl.add link.waiters id waiter;
            Ok (waiter, link.send))
  in
  match prepared with
  | Error error -> Error error
  | Ok (waiter, send) -> (
      match Runtime.run (fun () -> send (build waiter.id)) with
      | exception exn ->
          protect_link link (fun () -> Hashtbl.remove link.waiters waiter.id);
          Error (Disconnected (connection_error exn))
      | () ->
          let deadline = Unix.gettimeofday () +. request_timeout in
          let rec wait () =
            match protect_link link (fun () -> waiter.result) with
            | Some result -> result
            | None when Unix.gettimeofday () >= deadline ->
                protect_link link (fun () ->
                    Hashtbl.remove link.waiters waiter.id);
                Error (Disconnected "Timed out waiting for the other player.")
            | None ->
                Thread.delay 0.01;
                wait ()
          in
          wait ())

let host_change server update =
  Runtime.run (fun () ->
      Lwt_mutex.with_lock server.gate (fun () ->
          match update () with
          | Error reason -> Lwt.return (Error (Rejected reason))
          | Ok phase -> fanout server ~except:"" phase >|= fun () -> Ok phase))

let normalize = function
  | View_state.Cancel_trade -> View_state.Decline_trade
  | command -> command

let playable = function
  | View_state.Roll | Buy | Pass | Pay | Ack_card | Pay_jail | Use_jail_card
  | Roll_doubles | Build _ | Sell _ | Mortgage _ | Unmortgage _ | Accept_trade
  | Decline_trade | Propose_trade _ ->
      true
  | _ -> false

let closed_error = Error (Disconnected "This connection is closed.")

let host ~addr ~port ~board ~roll ~name ?decks ?seed () =
  let room = Room.create ?decks ?seed board ~roll name in
  let server =
    {
      room;
      wake = ref None;
      guests = Hashtbl.create 16;
      gate = Lwt_mutex.create ();
    }
  in
  let bound =
    Runtime.run (fun () ->
        let stop, wake = Lwt.wait () in
        server.wake := Some wake;
        listen addr port >>= fun (fd, bound) ->
        Lwt.async (fun () ->
            Websocket_lwt_unix.establish_server ~stop
              ~mode:(`TCP (`Socket fd))
              (handle server));
        Lwt.pause () >>= fun () -> Lwt.return bound)
  in
  {
    player = Room.host_id room;
    role = Host { server; port = bound };
    closed = Atomic.make false;
  }

let join ~address ~port ~name =
  let link = new_link () in
  let player, _ =
    try connect_guest link address port name with
    | Join_error (Rejected reason | Disconnected reason | Ended reason) ->
        failwith reason
    | Lwt_unix.Timeout -> failwith "Timed out waiting for the other player."
  in
  {
    player;
    role = Guest { address; port; name; link };
    closed = Atomic.make false;
  }

let reconnect t =
  if Atomic.get t.closed then closed_error
  else
    match t.role with
    | Host _ -> Error (Rejected "The host stays on this machine.")
    | Guest guest ->
        let rec attempt n =
          try
            let player, phase =
              connect_guest guest.link guest.address guest.port guest.name
            in
            t.player <- player;
            Ok phase
          with
          | Join_error (Rejected reason)
            when n > 0
                 && String.ends_with ~suffix:" is already in the room." reason
            ->
              Thread.delay 0.05;
              attempt (n - 1)
          | exn -> Error (join_error exn)
        in
        attempt 20

let player t =
  match t.role with
  | Host _ -> t.player
  | Guest guest ->
      protect_link guest.link (fun () ->
          if guest.link.player = "" then t.player else guest.link.player)

let port t =
  match t.role with
  | Host host -> host.port
  | Guest guest -> guest.port

let is_host t =
  match t.role with
  | Host _ -> true
  | Guest _ -> false

let poll t =
  if Atomic.get t.closed then closed_error
  else
    match t.role with
    | Host host -> Ok (Room.phase host.server.room)
    | Guest guest -> (
        protect_link guest.link (fun () ->
            match guest.link.failure with
            | Some error -> Error error
            | None -> (
                match guest.link.phase with
                | None -> Error (Disconnected "Not in a room yet.")
                | Some phase -> Ok phase)))

let submit t ~revision command =
  if Atomic.get t.closed then closed_error
  else
    let command = normalize command in
    if not (playable command) then
      Error (Rejected "This command is unavailable in LAN play.")
    else
      match t.role with
      | Host host ->
          host_change host.server (fun () ->
              Room.submit host.server.room ~player:t.player ~revision command)
      | Guest guest ->
          guest_call guest.link (fun id ->
              Protocol.encode_request (Act { id; revision; command }))

let send_chat t text =
  if Atomic.get t.closed then closed_error
  else
    match t.role with
    | Host host ->
        host_change host.server (fun () ->
            Room.chat host.server.room ~player:t.player text)
    | Guest guest ->
        guest_call guest.link (fun id ->
            Protocol.encode_request (Chat { id; text }))

let start t =
  if Atomic.get t.closed then closed_error
  else
    match t.role with
    | Host host ->
        host_change host.server (fun () ->
            Room.start host.server.room ~player:t.player)
    | Guest guest ->
        guest_call guest.link (fun id -> Protocol.encode_request (Start id))

let close_host (server : server) =
  Runtime.run (fun () ->
      Lwt_mutex.with_lock server.gate (fun () ->
          let frame =
            text_frame
              (Protocol.encode_response (Ended "The host ended the game."))
          in
          let guests =
            Hashtbl.fold (fun _ guest acc -> guest :: acc) server.guests []
          in
          List.iter (fun guest -> guest.gone <- true) guests;
          Hashtbl.clear server.guests;
          Lwt_list.iter_p
            (fun (guest : guest) ->
              Lwt.catch (fun () -> guest.send frame) (fun _ -> Lwt.return_unit))
            guests
          >>= fun () ->
          (match !(server.wake) with
          | None -> ()
          | Some wake -> Lwt.wakeup_later wake ());
          Lwt.return_unit))

let close_guest link =
  let close = protect_link link (fun () -> link.close) in
  Runtime.run close

let close t =
  if not (Atomic.exchange t.closed true) then
    match t.role with
    | Host host -> close_host host.server
    | Guest guest -> close_guest guest.link

let connect_wire ~address ~port =
  let conn =
    Runtime.run (fun () ->
        Lwt_unix.with_timeout request_timeout (fun () ->
            connect_socket address port))
  in
  { conn }

let wire_send_raw wire raw =
  Runtime.run (fun () -> Websocket_lwt_unix.write wire.conn (text_frame raw))

let rec read_text conn =
  Websocket_lwt_unix.read conn >>= fun frame ->
  match frame.Frame.opcode with
  | Frame.Opcode.Text -> Lwt.return frame.Frame.content
  | Frame.Opcode.Close -> Lwt.fail End_of_file
  | Frame.Opcode.Ping ->
      Websocket_lwt_unix.write conn (pong frame.Frame.content) >>= fun () ->
      read_text conn
  | _ -> read_text conn

let wire_recv ?(timeout = request_timeout) wire =
  try
    Runtime.run (fun () ->
        Lwt_unix.with_timeout timeout (fun () -> read_text wire.conn))
  with Lwt_unix.Timeout ->
    failwith "Timed out waiting for the other player."

let close_wire wire =
  Runtime.run (fun () -> Websocket_lwt_unix.close_transport wire.conn)
