(** The waiting room and, once the host starts, the game inside it. *)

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

type t

val create :
  ?decks:Deck.t * Deck.t ->
  ?seed:int ->
  Board.t ->
  roll:(unit -> int * int) ->
  string ->
  t
(** [create board ~roll name] seats the host as [p1]. Raises [Failure] when
    [name] is not a player name. *)

val host_id : t -> View_state.player_id
val phase : t -> phase

val join : t -> string -> (View_state.player_id * phase, string) result
(** Seat a new name, or reattach a disconnected seat from the started game.
    A connected name is rejected. *)

val disconnect : t -> View_state.player_id -> phase option
(** Drop a guest. In the lobby that removes the seat. In a game the seat stays
    and the turn is not skipped. *)

val chat :
  t -> player:View_state.player_id -> string -> (phase, string) result

val start : t -> player:View_state.player_id -> (phase, string) result
(** The host begins with every seat connected at this moment. *)

val submit :
  t ->
  player:View_state.player_id ->
  revision:int ->
  View_state.command ->
  (phase, string) result
