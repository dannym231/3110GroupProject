type target =
  | Nearest_railroad
  | Nearest_utility

type action =
  | Collect of int
  | Pay of int
  | Move_to of int
  | Move_by of int
  | Nearest of target
  | Go_to_jail
  | Get_out_of_jail_free
  | Collect_from_each of int
  | Pay_each of int
  | Repairs of {
      per_house : int;
      per_hotel : int;
    }

type card = {
  text : string;
  action : action;
}

(* The top of the deck is the head of the list. Decks hold at most 16 cards,
   so putting a card on the bottom with [@] is cheap enough. *)
type t = card list

exception Bad of string

let fail fmt = Printf.ksprintf (fun s -> raise (Bad s)) fmt

let field name json =
  match json with
  | `Assoc fields -> (
      match List.assoc_opt name fields with
      | Some v -> v
      | None -> fail "missing field %S" name)
  | _ -> fail "expected an object"

let to_str name json =
  match field name json with
  | `String s -> s
  | _ -> fail "field %S must be a string" name

let to_int name json =
  match field name json with
  | `Int n -> n
  | _ -> fail "field %S must be an integer" name

let to_amount name json =
  let n = to_int name json in
  if n < 0 then fail "field %S must not be negative" name else n

let action_of_json ~squares json =
  match to_str "kind" json with
  | "collect" -> Collect (to_amount "amount" json)
  | "pay" -> Pay (to_amount "amount" json)
  | "move_to" ->
      let square = to_int "square" json in
      if square < 0 || square >= squares then
        fail "move_to square %d is not on the board" square
      else Move_to square
  | "move_by" -> Move_by (to_int "spaces" json)
  | "nearest" -> (
      match to_str "target" json with
      | "railroad" -> Nearest Nearest_railroad
      | "utility" -> Nearest Nearest_utility
      | other -> fail "unknown nearest target %S" other)
  | "go_to_jail" -> Go_to_jail
  | "get_out_of_jail_free" -> Get_out_of_jail_free
  | "collect_from_each" -> Collect_from_each (to_amount "amount" json)
  | "pay_each" -> Pay_each (to_amount "amount" json)
  | "repairs" ->
      Repairs
        {
          per_house = to_amount "per_house" json;
          per_hotel = to_amount "per_hotel" json;
        }
  | other -> fail "unknown card effect %S" other

let card_of_json ~squares json =
  { text = to_str "text" json; action = action_of_json ~squares (field "effect" json) }

let deck_of_json ~squares name json =
  match field name json with
  | `List [] -> fail "deck %S has no cards" name
  | `List cards ->
      List.mapi
        (fun i card ->
          try card_of_json ~squares card
          with Bad msg -> fail "%s card %d: %s" name i msg)
        cards
  | _ -> fail "field %S must be a list" name

let of_string ?(squares = 40) text =
  try
    let json = Yojson.Safe.from_string text in
    Ok
      ( deck_of_json ~squares "chance" json,
        deck_of_json ~squares "community_chest" json )
  with
  | Bad msg -> Error msg
  | Yojson.Json_error msg -> Error ("invalid JSON: " ^ msg)

let load ?squares path =
  match In_channel.with_open_bin path In_channel.input_all with
  | text -> of_string ?squares text
  | exception Sys_error msg -> Error msg

let size = List.length
let cards d = d

(* Fisher-Yates shuffle driven by a seeded generator. *)
let shuffle ~seed d =
  let state = Random.State.make [| seed |] in
  let a = Array.of_list d in
  for i = Array.length a - 1 downto 1 do
    let j = Random.State.int state (i + 1) in
    let tmp = a.(i) in
    a.(i) <- a.(j);
    a.(j) <- tmp
  done;
  Array.to_list a

let draw = function
  | [] -> invalid_arg "Deck.draw: empty deck"
  | top :: rest ->
      if top.action = Get_out_of_jail_free then (top, rest)
      else (top, rest @ [ top ])

let return_card c d =
  if c.action <> Get_out_of_jail_free then
    invalid_arg "Deck.return_card: not a Get Out of Jail Free card"
  else d @ [ c ]
