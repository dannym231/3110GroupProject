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

module Json = Yojson.Safe
module Read = Json.Util

let obj fields : Json.t = `Assoc fields
let str value : Json.t = `String value
let int value : Json.t = `Int value
let bool value : Json.t = `Bool value
let list write values : Json.t = `List (List.map write values)

let opt write = function
  | None -> `Null
  | Some value -> write value

let get name read value = read (Read.member name value)
let read_str = get "type" Read.to_string

let read_opt read = function
  | `Null -> None
  | value -> Some (read value)

let read_list read value = List.map read (Read.to_list value)
let version = 3

let actions : (string * View_state.command) list =
  [
    ("roll", Roll);
    ("buy", Buy);
    ("pass", Pass);
    ("pay", Pay);
    ("pay_jail", Pay_jail);
    ("roll_doubles", Roll_doubles);
    ("accept_trade", Accept_trade);
    ("decline_trade", Decline_trade);
  ]

let enum read values key =
  match List.assoc_opt key values with
  | Some value -> value
  | None -> failwith ("Unknown " ^ read ^ ".")

let encode_enum values value =
  str (fst (List.find (fun (_, candidate) -> candidate = value) values))

let encode_request request =
  Json.to_string
    (match request with
    | Join name ->
        obj
          [ ("type", str "join"); ("version", int version); ("name", str name) ]
    | Chat { id; text } ->
        obj [ ("type", str "chat"); ("id", int id); ("text", str text) ]
    | Start id -> obj [ ("type", str "start"); ("id", int id) ]
    | Act { id; revision; command = Propose_trade offer } ->
        obj
          [
            ("type", str "act");
            ("id", int id);
            ("revision", int revision);
            ("action", str "propose_trade");
            ("to", str offer.to_player);
            ("offer_cash", int offer.offer_cash);
            ("offer_squares", list int offer.offer_squares);
            ("request_cash", int offer.request_cash);
            ("request_squares", list int offer.request_squares);
          ]
    | Act { id; revision; command } ->
        obj
          [
            ("type", str "act");
            ("id", int id);
            ("revision", int revision);
            ("action", encode_enum actions command);
          ])

let decode read data =
  try Ok (read (Json.from_string data)) with
  | Yojson.Json_error _ | Read.Type_error _ -> Error "Malformed LAN message."
  | Failure reason -> Error reason

let expect_fields fields json =
  let actual = List.map fst (Read.to_assoc json) in
  if List.sort String.compare fields <> List.sort String.compare actual then
    failwith "Unexpected fields in LAN request."

let decode_request =
  decode (fun json ->
      match read_str json with
      | "join" ->
          expect_fields [ "type"; "version"; "name" ] json;
          if get "version" Read.to_int json <> version then
            failwith "Incompatible LAN protocol version.";
          Join (get "name" Read.to_string json)
      | "chat" ->
          expect_fields [ "type"; "id"; "text" ] json;
          Chat
            { id = get "id" Read.to_int json; text = get "text" Read.to_string json }
      | "start" ->
          expect_fields [ "type"; "id" ] json;
          Start (get "id" Read.to_int json)
      | "act" ->
          let id = get "id" Read.to_int json in
          let revision = get "revision" Read.to_int json in
          let action = get "action" Read.to_string json in
          if action = "propose_trade" then (
            expect_fields
              [
                "type";
                "id";
                "revision";
                "action";
                "to";
                "offer_cash";
                "offer_squares";
                "request_cash";
                "request_squares";
              ]
              json;
            Act
              {
                id;
                revision;
                command =
                  Propose_trade
                    {
                      to_player = get "to" Read.to_string json;
                      offer_cash = get "offer_cash" Read.to_int json;
                      offer_squares =
                        get "offer_squares" (read_list Read.to_int) json;
                      request_cash = get "request_cash" Read.to_int json;
                      request_squares =
                        get "request_squares" (read_list Read.to_int) json;
                    };
              })
          else (
            expect_fields [ "type"; "id"; "revision"; "action" ] json;
            Act { id; revision; command = enum "action" actions action })
      | _ -> failwith "Unknown LAN request.")

let groups : (string * View_state.color_group) list =
  [
    ("brown", Brown);
    ("light_blue", Light_blue);
    ("pink", Pink);
    ("orange", Orange);
    ("red", Red);
    ("yellow", Yellow);
    ("green", Green);
    ("dark_blue", Dark_blue);
    ("railroad", Railroad);
    ("utility", Utility);
    ("none", None);
  ]

let decks : (string * View_state.deck) list =
  [ ("chance", Chance); ("community", Community) ]

let payments : (string * View_state.payment_kind) list =
  [ ("rent", Rent); ("tax", Tax) ]

let write_square (sq : View_state.square) =
  obj
    [
      ("index", int sq.index);
      ("name", str sq.name);
      ("group", encode_enum groups sq.group);
      ("price", opt int sq.price);
      ("rent", opt int sq.rent);
      ("owner", opt str sq.owner);
      ("houses", int sq.houses);
      ("hotel", bool sq.hotel);
      ("mortgaged", bool sq.mortgaged);
    ]

let read_square json : View_state.square =
  {
    index = get "index" Read.to_int json;
    name = get "name" Read.to_string json;
    group = enum "color group" groups (get "group" Read.to_string json);
    price = get "price" (read_opt Read.to_int) json;
    rent = get "rent" (read_opt Read.to_int) json;
    owner = get "owner" (read_opt Read.to_string) json;
    houses = get "houses" Read.to_int json;
    hotel = get "hotel" Read.to_bool json;
    mortgaged = get "mortgaged" Read.to_bool json;
  }

let write_card (card : View_state.held_card) =
  obj
    [
      ("deck", encode_enum decks card.deck);
      ("title", str card.title);
      ("body", str card.body);
    ]

let read_card json : View_state.held_card =
  {
    deck = enum "deck" decks (get "deck" Read.to_string json);
    title = get "title" Read.to_string json;
    body = get "body" Read.to_string json;
  }

let write_player (player : View_state.player) =
  obj
    [
      ("id", str player.id);
      ("name", str player.name);
      ("token", str player.token);
      ("cash", int player.cash);
      ("position", int player.position);
      ("in_jail", bool player.in_jail);
      ("bankrupt", bool player.bankrupt);
      ("cards", list write_card player.cards);
    ]

let read_player json : View_state.player =
  {
    id = get "id" Read.to_string json;
    name = get "name" Read.to_string json;
    token = get "token" Read.to_string json;
    cash = get "cash" Read.to_int json;
    position = get "position" Read.to_int json;
    in_jail = get "in_jail" Read.to_bool json;
    bankrupt = get "bankrupt" Read.to_bool json;
    cards = get "cards" (read_list read_card) json;
  }

let write_screen (screen : View_state.screen) =
  match screen with
  | Overview -> obj [ ("type", str "overview") ]
  | Buy_or_pass { square; price; rent } ->
      obj
        [
          ("type", str "buy_or_pass");
          ("square", int square);
          ("price", int price);
          ("rent", int rent);
        ]
  | Payment { kind; payer; amount; payee; square } ->
      obj
        [
          ("type", str "payment");
          ("kind", encode_enum payments kind);
          ("payer", str payer);
          ("amount", int amount);
          ("payee", opt str payee);
          ("square", opt int square);
        ]
  | Jail { player; turns_left; fine; has_card } ->
      obj
        [
          ("type", str "jail");
          ("player", str player);
          ("turns_left", int turns_left);
          ("fine", int fine);
          ("has_card", bool has_card);
        ]
  | Winner { player } -> obj [ ("type", str "winner"); ("player", str player) ]
  | _ -> failwith "Unsupported LAN screen."

let read_screen json : View_state.screen =
  match read_str json with
  | "overview" -> Overview
  | "buy_or_pass" ->
      Buy_or_pass
        {
          square = get "square" Read.to_int json;
          price = get "price" Read.to_int json;
          rent = get "rent" Read.to_int json;
        }
  | "payment" ->
      Payment
        {
          kind = enum "payment" payments (get "kind" Read.to_string json);
          payer = get "payer" Read.to_string json;
          amount = get "amount" Read.to_int json;
          payee = get "payee" (read_opt Read.to_string) json;
          square = get "square" (read_opt Read.to_int) json;
        }
  | "jail" ->
      Jail
        {
          player = get "player" Read.to_string json;
          turns_left = get "turns_left" Read.to_int json;
          fine = get "fine" Read.to_int json;
          has_card = get "has_card" Read.to_bool json;
        }
  | "winner" -> Winner { player = get "player" Read.to_string json }
  | _ -> failwith "Unsupported LAN screen."

let menu_commands = ("quit", View_state.Quit) :: actions

let write_menu_item (item : View_state.menu_item) =
  obj
    [
      ("key", str (String.make 1 item.key));
      ("label", str item.label);
      ("command", encode_enum menu_commands item.command);
    ]

let read_menu_item json : View_state.menu_item =
  let key = get "key" Read.to_string json in
  if String.length key <> 1 then failwith "Invalid menu key.";
  {
    key = key.[0];
    label = get "label" Read.to_string json;
    command =
      enum "menu command" menu_commands (get "command" Read.to_string json);
  }

let write_dice (dice : View_state.dice) =
  obj [ ("die1", int dice.die1); ("die2", int dice.die2) ]

let read_dice json : View_state.dice =
  { die1 = get "die1" Read.to_int json; die2 = get "die2" Read.to_int json }

let kinds : (string * View_state.chat_kind) list =
  [ ("chat", Chat); ("system", System) ]

let write_chat (message : View_state.chat_message) =
  obj
    [
      ("sender", opt str message.sender);
      ("author", str message.author);
      ("text", str message.text);
      ("kind", encode_enum kinds message.kind);
    ]

let read_chat json : View_state.chat_message =
  {
    sender = get "sender" (read_opt Read.to_string) json;
    author = get "author" Read.to_string json;
    text = get "text" Read.to_string json;
    kind = enum "chat kind" kinds (get "kind" Read.to_string json);
  }

let write_side (side : View_state.trade_side) =
  obj
    [
      ("player", str side.player);
      ("cash", int side.cash);
      ("squares", list int side.squares);
    ]

let read_side json : View_state.trade_side =
  {
    player = get "player" Read.to_string json;
    cash = get "cash" Read.to_int json;
    squares = get "squares" (read_list Read.to_int) json;
  }

let write_trade (trade : View_state.trade_offer) =
  obj
    [ ("offer", write_side trade.offer); ("request", write_side trade.request) ]

let read_trade json : View_state.trade_offer =
  { offer = get "offer" read_side json; request = get "request" read_side json }

let write_snapshot ({ revision; view } : Session.snapshot) =
  obj
    [
      ("revision", int revision);
      ("squares", list write_square view.squares);
      ("players", list write_player view.players);
      ("current", str view.current);
      ("turn", int view.turn);
      ("screen", write_screen view.screen);
      ("menu", list write_menu_item view.menu);
      ("log", list str view.log);
      ("last_dice", opt write_dice view.last_dice);
      ("chat", list write_chat view.chat);
      ("pending_trade", opt write_trade view.pending_trade);
    ]

let read_snapshot json : Session.snapshot =
  {
    revision = get "revision" Read.to_int json;
    view =
      {
        squares = get "squares" (read_list read_square) json;
        players = get "players" (read_list read_player) json;
        current = get "current" Read.to_string json;
        turn = get "turn" Read.to_int json;
        screen = get "screen" read_screen json;
        menu = get "menu" (read_list read_menu_item) json;
        log = get "log" (read_list Read.to_string) json;
        last_dice = get "last_dice" (read_opt read_dice) json;
        chat = get "chat" (read_list read_chat) json;
        pending_trade = get "pending_trade" (read_opt read_trade) json;
      };
  }

let write_member (member : Room.member) =
  obj
    [
      ("id", str member.id);
      ("name", str member.name);
      ("connected", bool member.connected);
    ]

let read_member json : Room.member =
  {
    id = get "id" Read.to_string json;
    name = get "name" Read.to_string json;
    connected = get "connected" Read.to_bool json;
  }

let write_lobby (lobby : Room.lobby) =
  obj
    [
      ("revision", int lobby.revision);
      ("host", str lobby.host);
      ("members", list write_member lobby.members);
      ("chat", list write_chat lobby.chat);
    ]

let read_lobby json : Room.lobby =
  {
    revision = get "revision" Read.to_int json;
    host = get "host" Read.to_string json;
    members = get "members" (read_list read_member) json;
    chat = get "chat" (read_list read_chat) json;
  }

let read_phase kind json =
  match kind with
  | "lobby" -> Room.Lobby (get "lobby" read_lobby json)
  | "play" | "state" -> Room.Play (get "state" read_snapshot json)
  | _ -> failwith "Unknown LAN response."

let has_field name json =
  List.exists (fun (key, _) -> key = name) (Read.to_assoc json)

let encode_response response =
  Json.to_string
    (match response with
    | Joined (player, Room.Lobby lobby) ->
        obj
          [
            ("type", str "joined");
            ("player", str player);
            ("phase", str "lobby");
            ("lobby", write_lobby lobby);
          ]
    | Joined (player, Room.Play state) ->
        obj
          [
            ("type", str "joined");
            ("player", str player);
            ("phase", str "play");
            ("state", write_snapshot state);
          ]
    | Update { id; phase = Room.Lobby lobby } ->
        obj
          [
            ("type", str "lobby"); ("id", opt int id); ("lobby", write_lobby lobby);
          ]
    | Update { id; phase = Room.Play state } ->
        obj
          [
            ("type", str "state"); ("id", opt int id); ("state", write_snapshot state);
          ]
    | Rejected { id = None; reason } ->
        obj [ ("type", str "rejected"); ("reason", str reason) ]
    | Rejected { id; reason } ->
        obj
          [ ("type", str "rejected"); ("id", opt int id); ("reason", str reason) ]
    | Ended reason -> obj [ ("type", str "ended"); ("reason", str reason) ])

let decode_response =
  decode (fun json ->
      match read_str json with
      | "joined" ->
          let kind = get "phase" Read.to_string json in
          let fields =
            match kind with
            | "lobby" -> [ "type"; "player"; "phase"; "lobby" ]
            | "play" -> [ "type"; "player"; "phase"; "state" ]
            | _ -> failwith "Unknown LAN response."
          in
          expect_fields fields json;
          Joined
            (get "player" Read.to_string json, read_phase kind json)
      | "lobby" ->
          expect_fields [ "type"; "id"; "lobby" ] json;
          Update
            {
              id = get "id" (read_opt Read.to_int) json;
              phase = read_phase "lobby" json;
            }
      | "state" ->
          expect_fields [ "type"; "id"; "state" ] json;
          Update
            {
              id = get "id" (read_opt Read.to_int) json;
              phase = read_phase "state" json;
            }
      | "rejected" when has_field "id" json ->
          expect_fields [ "type"; "id"; "reason" ] json;
          Rejected
            {
              id = get "id" (read_opt Read.to_int) json;
              reason = get "reason" Read.to_string json;
            }
      | "rejected" ->
          expect_fields [ "type"; "reason" ] json;
          Rejected { id = None; reason = get "reason" Read.to_string json }
      | "ended" ->
          expect_fields [ "type"; "reason" ] json;
          Ended (get "reason" Read.to_string json)
      | _ -> failwith "Unknown LAN response.")
