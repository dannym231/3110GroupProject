(** One JSON value per WebSocket text frame. *)

type request =
  | Join of string
  | Chat of {
      id : int;
      text : string;
    }
  | Start of int
  | Act of {
      id : int;
      revision : int;
      command : View_state.command;
    }

type response =
  | Joined of View_state.player_id * Room.phase
  | Update of {
      id : int option;
      phase : Room.phase;
    }
  | Rejected of {
      id : int option;
      reason : string;
    }
  | Ended of string

val encode_request : request -> string
val decode_request : string -> (request, string) result
val encode_response : response -> string
val decode_response : string -> (response, string) result
