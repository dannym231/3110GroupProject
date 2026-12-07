(** A computer player. [choose] looks at the game and picks the bot's next
    move; [act] carries it out. The bot never proposes trades and declines any
    offered to it. *)

type move =
  | Roll
  | Buy
  | Pass
  | Pay
  | Pay_fine
  | Ack_card
  | Decline_trade

val reserve : int
(** Cash the bot tries to keep on hand for rent and tax: 200. *)

val choose : Game.t -> string -> move option
(** [choose g id] is what the bot with player id [id] does next, or [None] if
    it has nothing to do: it isn't its turn, it is bankrupt, or the game is
    over. A trade offered to the bot is always declined first.

    Strategy: always roll, acknowledge a drawn card, and pay what it owes. Buy
    a square if it would still have [reserve] left afterwards, or if the square
    completes a color set and it can afford it. In jail, pay the fine if that
    still leaves [reserve], otherwise roll for doubles. *)

val act : roll:(unit -> int * int) -> Game.t -> string -> Game.t option
(** [act ~roll g id] makes the bot's next move. [None] if it has nothing to do
    or the engine rejects the move, so a caller looping on [act] always stops.
    [roll] is called only when the bot rolls. If a payment is short and a house
    or deed can still be sold, this sells or mortgages one instead of paying. *)
