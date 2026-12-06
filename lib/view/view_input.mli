type direction =
  | Up
  | Down
  | Left
  | Right

type key =
  | Arrow of direction
  | Enter
  | Escape
  | Tab
  | Backspace
  | Letter of char

type viewport =
  | Board
  | Cards
  | Table

type focus =
  | Viewport
  | Prompt
  | Chat

type detail =
  | Tile of int
  | Player of View_state.player_id
  | Held_card of View_state.held_card

type trade_attention =
  | No_trade
  | Answer of View_state.trade_offer
  | Waiting of View_state.trade_offer
  | Watching of View_state.trade_offer

type t = {
  focus : focus;
  viewport : viewport;
  tile : int option;
  player : View_state.player_id option;
  local_player : View_state.player_id option;
  card_index : int;
  detail : detail option;
  scroll : int;
  chat_buffer : string;
  chat_scroll : int;
  prompt_yes : bool;
  local_notice : string option;
}

val initial : ?local_player:View_state.player_id -> View_state.t -> t
val reconcile : View_state.t -> t -> t
val inventory_player : View_state.t -> t -> View_state.player option
val trade_attention : View_state.t -> t -> trade_attention
val answers_trade : View_state.t -> t -> bool
val is_quit : key -> bool
val command_of_key : View_state.t -> char -> View_state.command option

val update :
  View_state.t ->
  t ->
  scroll_limit:(unit -> int) ->
  key ->
  t * View_state.command option

val decode : read_more:(unit -> char option) -> char -> key option
