(** The controller shared by the host terminal and its LAN guests. *)

type t

type snapshot = {
  revision : int;
  view : View_state.t;
}

val create : roll:(unit -> int * int) -> ?chat:View_state.chat_message list -> Game.t -> t
val snapshot : t -> snapshot
val check_chat : string -> (string, string) result

val add_system : t -> string -> snapshot
(** Append a system line and advance the revision. *)

val submit :
  t ->
  player:View_state.player_id ->
  revision:int ->
  View_state.command ->
  (snapshot, string) result
(** Check the actor, revision and game rules together. Every accepted action
    increases the revision, including actions that leave the turn unchanged.
    Rolls, buys, passes and rent must be the current player. Trades need not. *)

val send_chat :
  t -> player:View_state.player_id -> string -> (snapshot, string) result
(** Append a chat line and advance the revision. The caller does not pass a
    board revision, so a message still sends after the other player has moved.
*)
