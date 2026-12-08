(** The room shown before the host starts a network game. *)

type t

type step =
  | Stay of t
  | Send of string
  | Start
  | Quit

val initial : t
val update : host:bool -> t -> View_input.key -> step
val report : t -> string -> t
val clear_draft : t -> t

val render :
  ?size:int * int ->
  port:int ->
  you:View_state.player_id ->
  Room.lobby ->
  t ->
  View_style.doc
(** The host gets a Start row. Tab or the arrow keys move between the message
    and Start. Enter sends the draft, or starts when Start is selected. *)
