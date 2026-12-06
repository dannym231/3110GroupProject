(** The turn engine. A [Game.t] is an immutable snapshot of a game; every action
    returns a new snapshot or an error explaining why the action is not allowed
    right now. Dice values are passed in, so tests and replays can fix them. *)

type player = {
  id : string;
  name : string;
  cash : int;
  position : int;
  bankrupt : bool;  (** Out of the game. Bankrupt players are skipped. *)
  in_jail : bool;
  jail_turns : int;  (** Failed doubles rolls so far in this jail stay. *)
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
    }  (** The current player landed on a tax square and must pay the bank. *)
  | Awaiting_jail
      (** The current player starts their turn in jail. They can [pay_fine],
          then roll as usual, or [roll] for doubles. *)
  | Game_over of string
      (** Everyone but this player is bankrupt. No more actions are allowed. *)

type t

val starting_cash : int
(** 1500 *)

val go_salary : int
(** 200 *)

val jail_fine : int
(** 50 *)

val max_jail_turns : int
(** 3. On the third missed doubles roll the player must pay the fine. *)

val create : Board.t -> (string * string) list -> t
(** [create board players] starts a game. [players] lists [(id, name)] pairs in
    turn order; everyone starts on Go with [starting_cash]. Raises
    [Invalid_argument] if there are fewer than two players or ids repeat. *)

val board : t -> Board.t
val players : t -> player list
val current : t -> player

val turn : t -> int
(** Turn number, starting at 1. *)

val phase : t -> phase
val owner : t -> int -> string option
val last_dice : t -> (int * int) option

val winner : t -> string option
(** The id of the last player standing, once the game is over. *)

val log : t -> string list
(** Events so far, oldest first. *)

val roll : int * int -> t -> (t, string) result
(** [roll (d1, d2) g] rolls for the current player. Error unless both dice are
    in 1..6 and the phase is [Awaiting_roll] or [Awaiting_jail].

    In [Awaiting_roll], the player moves [d1 + d2] squares, collecting
    [go_salary] if they pass or land on Go, and the landing square is resolved:
    an unowned buyable square leads to [Awaiting_buy], someone else's to
    [Awaiting_rent], a tax square to [Awaiting_tax], Go to Jail sends them to
    jail, and anything else ends the action. Doubles give another roll once the
    action is done. A third doubles in a row sends the player straight to jail
    without moving.

    In [Awaiting_jail], doubles free the player and they move by the roll, with
    no extra roll. Otherwise they stay and the turn ends, unless this is their
    [max_jail_turns]th miss: then they pay [jail_fine] and move by the roll, or
    go bankrupt if they can't pay. *)

val pay_fine : t -> (t, string) result
(** In [Awaiting_jail], pay [jail_fine] to leave jail, then roll as usual.
    Error if the player can't afford it or isn't in jail. *)

val buy : t -> (t, string) result
(** Buy the square in [Awaiting_buy] and end the turn. Error in any other phase
    or if the player cannot afford it. *)

val pass : t -> (t, string) result
(** Decline the square in [Awaiting_buy] and end the turn. *)

val pay : t -> (t, string) result
(** Pay the rent in [Awaiting_rent] to its owner, or the tax in [Awaiting_tax]
    to the bank, and end the turn. If the player can't cover the full amount,
    they go bankrupt instead: their remaining cash and deeds go to the owner
    they owed (or back to the bank for tax), they leave the game, and any trade
    they were part of is cancelled. When one player is left, the phase becomes
    [Game_over]. Error in any other phase. *)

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
    are the same person, the cash or deeds are not theirs, or nothing is being
    traded. *)

val accept_trade : by:string -> t -> (t, string) result
(** The recipient accepts. Cash and deeds move. The turn does not. If the
    current player owes rent, the rent is recomputed for the new owners. *)

val decline_trade : by:string -> t -> (t, string) result
(** The recipient declines, or the proposer cancels. *)

val note : string -> t -> t
(** Add a message to the log without changing anything else. *)
