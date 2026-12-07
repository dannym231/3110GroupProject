(** A network game. The host process is the server. Guests connect with a
    WebSocket, chat in the lobby, and the host starts when ready. *)

type t
type wire

type error =
  | Rejected of string
  | Disconnected of string
  | Ended of string

type phase = Room.phase =
  | Lobby of Room.lobby
  | Play of Session.snapshot

val default_port : int

val host :
  addr:string ->
  port:int ->
  board:Board.t ->
  roll:(unit -> int * int) ->
  name:string ->
  ?decks:Deck.t * Deck.t ->
  ?seed:int ->
  unit ->
  t
(** Listen and return as soon as the waiting room exists. [port] 0 asks the OS
    for a port. The host is seated as the first player. *)

val join : address:string -> port:int -> name:string -> t
(** Join a waiting room. Connection and handshake errors raise an exception. *)

val reconnect : t -> (phase, error) result
(** Open the guest socket again and sit in the same seat when the game has
    started. *)

val player : t -> View_state.player_id
val port : t -> int
val is_host : t -> bool
val poll : t -> (phase, error) result

val submit :
  t -> revision:int -> View_state.command -> (phase, error) result

val send_chat : t -> string -> (phase, error) result
val start : t -> (phase, error) result
val close : t -> unit

val connect_wire : address:string -> port:int -> wire
(** A raw WebSocket, used to test handshake failures. *)

val wire_send_raw : wire -> string -> unit
val wire_recv : ?timeout:float -> wire -> string
val close_wire : wire -> unit
