(** The game board: squares loaded from a JSON file, plus the rent rules that
    depend only on the board and who owns what. *)

type kind =
  | Go
  | Property of {
      group : string;
      price : int;
      rent : int;  (** Base rent with no houses. *)
      houses : (int * int list) option;
          (** [Some (house_cost, rents)], where [rents] lists the rent with 1,
              2, 3, and 4 houses, then with a hotel. [None] if the board file
              gives no building data. *)
    }
  | Railroad of { price : int }
  | Utility of { price : int }
  | Tax of { amount : int }
  | Chance
  | Community_chest
  | Jail
  | Free_parking
  | Go_to_jail

type square = {
  name : string;
  kind : kind;
}

type t
(** A board of squares indexed from 0 (Go). *)

val of_string : string -> (t, string) result
(** [of_string json] parses a board. Returns [Error msg] if the text is not
    JSON, a square is missing a field or has an unknown kind, a price, rent, or
    tax is negative, the board is empty, or square 0 is not Go. A street's
    building data is optional, but if present it must have both [house_cost] and
    [house_rents], with exactly 5 non-negative, non-decreasing rents. *)

val load : string -> (t, string) result
(** [load path] reads and parses the board file at [path]. Returns [Error msg]
    if the file cannot be read or [of_string] rejects it. *)

val size : t -> int
(** Number of squares. *)

val square : t -> int -> square
(** [square b i] is square [i]. Requires: [0 <= i < size b]. *)

val price : square -> int option
(** Purchase price, or [None] if the square cannot be bought. *)

val group_members : t -> string -> int list
(** Indices of every street in a color group, in board order. *)

val rent :
  t ->
  owner_of:(int -> string option) ->
  ?houses_of:(int -> int) ->
  dice_total:int ->
  int ->
  int
(** [rent b ~owner_of ?houses_of ~dice_total i] is the rent owed for landing on
    owned square [i]. [houses_of i] is 0-4 houses, or 5 for a hotel, and
    defaults to 0. A street with no houses charges base rent, doubled when one
    owner holds the whole color group. A street with houses charges the matching
    entry from its building data, with no doubling. A house count outside 1-5,
    or any count on a street with no building data, is treated as no houses.
    Railroads charge 25, 50, 100, or 200 by how many the owner holds. Utilities
    charge 4x the dice, or 10x if the owner holds both. Returns 0 if [i] is unowned or not buyable. *)

val house_cost : square -> int option
(** Cost of one house (or of the hotel) on this street, or [None] if it can't be
    built on. *)
