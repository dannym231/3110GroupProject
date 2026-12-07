(** The turn engine. A [Game.t] is an immutable snapshot of a game; every action
    returns a new snapshot or an error explaining why the action is not allowed
    right now. Dice values are passed in, so tests and replays can fix them. *)

type card_deck =
  | Chance
  | Community

type player = {
  id : string;
  name : string;
  cash : int;
  position : int;
  bankrupt : bool;  (** Out of the game. Bankrupt players are skipped. *)
  in_jail : bool;
  jail_turns : int;  (** Failed doubles rolls so far in this stay. *)
}

type due = {
  amount : int;
  payee : string option;  (** [None] means the debt is owed to the bank. *)
  reason : string;
}

type phase =
  | Awaiting_roll  (** The current player must roll. *)
  | Awaiting_buy of int
      (** The current player landed on this unowned square and must buy or pass.
      *)
  | Awaiting_rent of {
      square : int;
      owner : string;
      amount : int;
    }  (** The current player owes rent and must pay. *)
  | Awaiting_tax of {
      square : int;
      amount : int;
    }  (** The current player owes this tax to the bank. *)
  | Awaiting_card of {
      deck : card_deck;
      card : Deck.card;
    }  (** The current player must acknowledge the card they drew. *)
  | Awaiting_dues of due  (** A card payment the current player has not settled. *)
  | Awaiting_jail
      (** The current player starts the turn in jail. They can pay the fine, use
          a Get Out of Jail Free card, or roll for doubles. *)
  | Game_over of string
      (** This player is the last one left. No more actions are allowed. *)

type t

val starting_cash : int
(** 1500 *)

val go_salary : int
(** 200 *)

val jail_fine : int
(** 50 *)

val max_jail_turns : int
(** 3. On the third missed doubles roll the player must pay [jail_fine]. *)

val create :
  ?decks:Deck.t * Deck.t -> ?seed:int -> Board.t -> (string * string) list -> t
(** [create board players] starts a game. [players] lists [(id, name)] pairs in
    turn order; everyone starts on Go with [starting_cash]. [decks] is the
    Chance deck and the Community Chest deck. [seed] shuffles them; without one
    they stay in file order. Raises [Invalid_argument] if there are fewer than
    two players or ids repeat. *)

val board : t -> Board.t
val players : t -> player list
val current : t -> player

val turn : t -> int
(** Turn number, starting at 1. *)

val phase : t -> phase
val owner : t -> int -> string option
val last_dice : t -> (int * int) option
val houses_at : t -> int -> int
(** [houses_at g i] is 0-4 houses on square [i], or 5 for a hotel. *)

val is_mortgaged : t -> int -> bool
val held_cards : t -> string -> (card_deck * string) list
(** Get Out of Jail Free cards held by this player, as [(deck, text)]. *)

val winner : t -> string option
(** The id of the last player standing, once the game is over. *)

val log : t -> string list
(** Events so far, oldest first. *)

val roll : int * int -> t -> (t, string) result
(** [roll (d1, d2) g] rolls for the current player. Error unless both dice are
    in 1..6 and the phase is [Awaiting_roll] or [Awaiting_jail].

    In [Awaiting_roll], the player moves [d1 + d2] squares, collecting
    [go_salary] if they pass or land on Go, and the landing square is resolved.
    Doubles give another roll once that resolution is finished. A third double
    in a row sends the player to jail without moving.

    In [Awaiting_jail], doubles leave jail and the player moves, with no extra
    roll. Otherwise they stay. On the [max_jail_turns]th miss they pay
    [jail_fine] and move, or go bankrupt if they cannot pay. *)

val buy : t -> (t, string) result
(** Buy the square in [Awaiting_buy]. Error in any other phase or if the player
    cannot afford it. *)

val pass : t -> (t, string) result
(** Decline the square in [Awaiting_buy]. *)

val pay : t -> (t, string) result
(** Pay the current rent, tax, or card debt. Rent is recomputed from the owners
    and houses at the moment of payment. If cash is short and the player can
    still sell a house or mortgage a deed, this is an error. If they cannot
    raise more, they go bankrupt: houses are cleared, deeds go to the player
    they owe, or become unowned when the debt is to the bank. The last solvent
    player wins. *)

val ack_card : dice:(unit -> int * int) -> t -> (t, string) result
(** Apply the card in [Awaiting_card]. [dice] is rolled only for an owned
    nearest utility. *)

val pay_fine : t -> (t, string) result
(** In [Awaiting_jail], pay [jail_fine] and roll as usual afterward. *)

val use_jail_card : t -> (t, string) result
(** In [Awaiting_jail], spend a Get Out of Jail Free card and roll as usual. *)

val build : int -> t -> (t, string) result
(** Build one house, or a hotel, on this square of a complete unmortgaged color
    set. Buildings stay even: the square must currently have the fewest in the
    set, and no street is more than one ahead of another. *)

val sell : int -> t -> (t, string) result
(** Sell one house, or the hotel, for half its cost. Selling stays even too. *)

val mortgage : int -> t -> (t, string) result
(** Mortgage this deed for half its price. The color set must have no houses.
    Rent on a mortgaged deed is 0. *)

val unmortgage : int -> t -> (t, string) result
(** Pay the mortgage value plus 10 percent and clear the mortgage. *)

type choice =
  | Build of int * int  (** square, cost *)
  | Sell of int * int  (** square, refund *)
  | Mortgage of int * int  (** square, value received *)
  | Unmortgage of int * int  (** square, cost *)

val choices : t -> choice list
(** What the current player may build, sell, or mortgage right now. *)

type trade_offer = {
  from_player : string;
  to_player : string;
  offer_cash : int;
  offer_squares : int list;
  request_cash : int;
  request_squares : int list;
}

val pending_trade : t -> trade_offer option

val propose_trade : trade_offer -> t -> (t, string) result
(** Offer a trade without changing whose turn it is. Error if the game is over,
    a trade is already pending, a player is missing or bankrupt, the two sides
    are the same person, the cash or deeds are not theirs, a traded set still
    has houses, or nothing is being traded. *)

val accept_trade : by:string -> t -> (t, string) result
(** The recipient accepts. Cash and deeds move. The turn does not. If the
    current player owes rent, the rent is recomputed for the new owners. *)

val decline_trade : by:string -> t -> (t, string) result
(** The recipient declines, or the proposer cancels. *)

val note : string -> t -> t
(** Add a message to the log without changing anything else. *)
