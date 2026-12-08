(** The screen shown before a game starts. *)

type launch =
  | Local of {
      names : string list;
      seed : int option;
      bots : string list;
    }
  | Host of {
      name : string;
      port : int;
      seed : int option;
    }
  | Join of {
      address : string;
      name : string;
      port : int;
    }

type t

type step =
  | Stay of t
  | Launch of launch
  | Quit

val initial : port:int -> t
(** [initial ~port] is a local game for Alex and Blake. [port] is the text shown
    when the mode is host or join. *)

val with_error : t -> string -> t

val update : t -> View_input.key -> step
(** Up and Down move between the rows for the current mode. Left and Right
    change the mode or the player count, and on a local player name they toggle
    a computer player. Typing and Backspace edit the focused text. Enter on
    Start launches when the fields are valid, and Enter on any other row moves
    down. Esc quits. *)

val render : ?size:int * int -> t -> View_style.doc
