(** Chance and Community Chest decks, loaded from a JSON file.

    A deck only describes what a card does. Applying the effect (moving a
    player, paying money, sending someone to jail) is the turn engine's job, so
    the deck never needs the game state. *)

(** Where a "nearest" card sends the player. *)
type target =
  | Nearest_railroad
  | Nearest_utility

(** What happens when a card is drawn. *)
type action =
  | Collect of int  (** The bank pays the player this amount. *)
  | Pay of int  (** The player pays the bank this amount. *)
  | Move_to of int
      (** Move forward to this square index, collecting Go salary if the move
          passes Go. *)
  | Move_by of int  (** Move this many squares; negative moves backward. *)
  | Nearest of target
      (** Move forward to the nearest railroad or utility. If it is owned, a
          railroad charges twice the usual rent and a utility charges ten
          times the dice. *)
  | Go_to_jail  (** Go directly to jail without passing Go. *)
  | Get_out_of_jail_free  (** The player keeps this card until it is used. *)
  | Collect_from_each of int  (** Every other player pays the player this. *)
  | Pay_each of int  (** The player pays every other player this. *)
  | Repairs of {
      per_house : int;
      per_hotel : int;
    }  (** Pay this much for each house and each hotel the player owns. *)

type card = {
  text : string;  (** What the card says, for the display. *)
  action : action;
}

type t
(** One deck. The next card to draw is on top. Immutable: drawing returns a new
    deck. *)

val of_string : ?squares:int -> string -> (t * t, string) result
(** [of_string json] parses [{"chance": [...], "community_chest": [...]}] and
    returns [(chance, community_chest)] in file order. Returns [Error msg] if
    the text is not JSON, a deck is missing or empty, a card is missing its
    text or effect, an effect kind is unknown, an amount is negative, or a
    [move_to] square is outside [0 .. squares - 1]. [squares] defaults to 40. *)

val load : ?squares:int -> string -> (t * t, string) result
(** [load path] reads and parses the card file at [path]. Returns [Error msg]
    if the file cannot be read or [of_string] rejects it. *)

val size : t -> int
(** Number of cards currently in the deck. *)

val cards : t -> card list
(** The cards in draw order, top first. *)

val shuffle : seed:int -> t -> t
(** [shuffle ~seed d] reorders [d]. The same seed always gives the same order,
    so games can be replayed. *)

val draw : t -> card * t
(** [draw d] takes the top card. It goes back on the bottom, except a
    [Get_out_of_jail_free] card, which leaves the deck until [return_card]
    puts it back. Requires: [size d > 0]. *)

val return_card : card -> t -> t
(** [return_card c d] puts a used Get Out of Jail Free card back on the bottom
    of [d]. Raises [Invalid_argument] if [c] is not a Get Out of Jail Free
    card. *)
