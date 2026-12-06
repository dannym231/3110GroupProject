type direction =
  | Up
  | Down
  | Left
  | Right

type key =
  | Arrow of direction
  | Enter
  | Escape
  | Tab
  | Backspace
  | Letter of char

type viewport =
  | Board
  | Cards
  | Table

type focus =
  | Viewport
  | Prompt
  | Chat

type detail =
  | Tile of int
  | Player of View_state.player_id
  | Held_card of View_state.held_card

type trade_attention =
  | No_trade
  | Answer of View_state.trade_offer
  | Waiting of View_state.trade_offer
  | Watching of View_state.trade_offer

type t = {
  focus : focus;
  viewport : viewport;
  tile : int option;
  player : View_state.player_id option;
  local_player : View_state.player_id option;
  card_index : int;
  detail : detail option;
  scroll : int;
  chat_buffer : string;
  chat_scroll : int;
  prompt_yes : bool;
  local_notice : string option;
}

let initial ?local_player (state : View_state.t) =
  let active = View_state.player state state.current in
  let tile =
    match Option.bind active (fun p -> View_state.square state p.position) with
    | Some square -> Some square.index
    | None ->
        Option.map
          (fun (s : View_state.square) -> s.index)
          (List.nth_opt state.squares 0)
  in
  let player =
    Option.map
      (fun (p : View_state.player) -> p.id)
      (match active with
      | Some _ -> active
      | None -> List.nth_opt state.players 0)
  in
  {
    focus = Viewport;
    viewport = Board;
    tile;
    player;
    local_player;
    card_index = 0;
    detail = None;
    scroll = 0;
    chat_buffer = "";
    chat_scroll = 0;
    prompt_yes = true;
    local_notice = None;
  }

let inventory_player (state : View_state.t) ui =
  View_state.player state (Option.value ui.local_player ~default:state.current)

let reconcile state ui =
  let count =
    match inventory_player state ui with
    | None -> 0
    | Some player -> List.length (View_panel.items state player)
  in
  let card_index = if count = 0 then 0 else min ui.card_index (count - 1) in
  { ui with card_index = max 0 card_index; chat_scroll = max 0 ui.chat_scroll }

let trade_attention (state : View_state.t) ui =
  match state.pending_trade with
  | None -> No_trade
  | Some trade -> (
      match ui.local_player with
      | Some id when id = trade.request.player -> Answer trade
      | Some id when id = trade.offer.player -> Waiting trade
      | Some _ -> Watching trade
      | None -> Answer trade)

let answers_trade state ui =
  match trade_attention state ui with
  | Answer _ -> true
  | _ -> false

let inventory_items state ui =
  Option.fold ~none:[] ~some:(View_panel.items state)
    (inventory_player state ui)

let is_quit = function
  | Letter ('q' | 'Q') -> true
  | _ -> false

let command_of_key (state : View_state.t) key =
  let key = Char.lowercase_ascii key in
  match
    List.find_opt
      (fun (item : View_state.menu_item) -> Char.lowercase_ascii item.key = key)
      state.menu
  with
  | Some item -> Some item.command
  | None -> (
      match key with
      | 'n' | ']' -> Some View_state.Next
      | 'p' | '[' -> Some View_state.Prev
      | 'q' -> Some View_state.Quit
      | _ -> None)

let menu_command (state : View_state.t) key =
  let key = Char.lowercase_ascii key in
  match
    List.find_opt
      (fun (item : View_state.menu_item) -> Char.lowercase_ascii item.key = key)
      state.menu
  with
  | Some item -> Some item.command
  | None -> None

let move_tile state selected direction =
  let dx, dy =
    match direction with
    | Up -> (0, -1)
    | Down -> (0, 1)
    | Left -> (-1, 0)
    | Right -> (1, 0)
  in
  match
    Option.bind selected (fun index -> View_board.neighbor index ~dx ~dy)
  with
  | Some neighbor when Option.is_some (View_state.square state neighbor) ->
      Some neighbor
  | _ -> selected

let move_player (state : View_state.t) selected step =
  let index =
    List.find_index
      (fun (p : View_state.player) -> Some p.id = selected)
      state.players
  in
  match index with
  | Some i when i + step >= 0 -> (
      match List.nth_opt state.players (i + step) with
      | Some p -> Some p.id
      | None -> selected)
  | _ -> selected

let drop_last text =
  if text = "" then ""
  else
    let rec boundary i =
      if i = 0 || Char.code text.[i] land 0xc0 <> 0x80 then i
      else boundary (i - 1)
    in
    String.sub text 0 (boundary (String.length text - 1))

let help =
  "/roll /buy /pass /pay /accept /decline /cancel  /board /cards /table  \
   /trade [player] give $cash #squares for $cash #squares"

let usage = "Usage: /trade [player] give $cash #squares for $cash #squares"

let words text =
  text |> String.trim |> String.split_on_char ' '
  |> List.filter (fun word -> word <> "")

let find_player (state : View_state.t) token =
  let token = String.lowercase_ascii token in
  List.find_opt
    (fun (p : View_state.player) ->
      String.lowercase_ascii p.id = token
      || String.lowercase_ascii p.name = token)
    state.players

let parse_cash tok =
  let tok =
    if String.starts_with ~prefix:"$" tok then
      String.sub tok 1 (String.length tok - 1)
    else tok
  in
  match int_of_string_opt tok with
  | Some n when n >= 0 -> Some n
  | _ -> None

let parse_squares tok =
  let tok = String.lowercase_ascii tok in
  if tok = "-" || tok = "none" then Some []
  else
    let parts =
      tok |> String.split_on_char ','
      |> List.filter (fun part -> part <> "")
      |> List.map (fun part ->
          if String.starts_with ~prefix:"#" part then
            String.sub part 1 (String.length part - 1)
          else part)
    in
    let nums = List.map int_of_string_opt parts in
    if parts <> [] && List.for_all Option.is_some nums then
      Some (List.filter_map Fun.id nums)
    else None

let notice ui msg = { ui with chat_buffer = ""; local_notice = Some msg }

let done_ui ui =
  { ui with chat_buffer = ""; focus = Viewport; local_notice = None }

(* shortcut: a player name is one word here; a multi-word name has to be the
   player id. *)
let parse_trade (state : View_state.t) ui rest =
  let named, rest =
    match rest with
    | "give" :: rest -> (None, rest)
    | name :: "give" :: rest -> (Some name, rest)
    | _ -> (None, [])
  in
  let bad = (notice ui usage, None) in
  match rest with
  | [ cash1; squares1; "for"; cash2; squares2 ] -> (
      match
        ( parse_cash cash1,
          parse_squares squares1,
          parse_cash cash2,
          parse_squares squares2 )
      with
      | ( Some offer_cash,
          Some offer_squares,
          Some request_cash,
          Some request_squares ) -> (
          let self = Option.value ui.local_player ~default:state.current in
          let target =
            match named with
            | Some token -> (
                match find_player state token with
                | None -> Error "That player is not in the game."
                | Some p when p.id = self -> Error "Trade with someone else."
                | Some p -> Ok p.id)
            | None -> (
                match
                  List.filter
                    (fun (p : View_state.player) -> p.id <> self)
                    state.players
                with
                | [ only ] -> Ok only.id
                | _ -> Error "Name the other player.")
          in
          match target with
          | Error msg -> (notice ui msg, None)
          | Ok to_player ->
              ( done_ui ui,
                Some
                  (View_state.Propose_trade
                     {
                       to_player;
                       offer_cash;
                       offer_squares;
                       request_cash;
                       request_squares;
                     }) ))
      | _ -> bad)
  | _ -> bad

let parse_slash state ui text =
  match words text with
  | [] -> (done_ui ui, None)
  | raw :: rest -> (
      match (String.lowercase_ascii raw, rest) with
      | "/board", [] -> (done_ui { ui with viewport = Board }, None)
      | "/cards", [] -> (done_ui { ui with viewport = Cards }, None)
      | "/table", [] -> (done_ui { ui with viewport = Table }, None)
      | "/roll", [] -> (done_ui ui, Some View_state.Roll)
      | "/buy", [] -> (done_ui ui, Some View_state.Buy)
      | "/pass", [] -> (done_ui ui, Some View_state.Pass)
      | "/pay", [] -> (done_ui ui, Some View_state.Pay)
      | "/accept", [] -> (done_ui ui, Some View_state.Accept_trade)
      | "/decline", [] -> (done_ui ui, Some View_state.Decline_trade)
      | "/cancel", [] -> (done_ui ui, Some View_state.Cancel_trade)
      | "/help", [] -> (notice { ui with focus = Chat } help, None)
      | "/trade", rest -> parse_trade state ui rest
      | _ -> (notice ui "Unknown command. Try /help.", None))

let submit_chat state ui =
  let text = String.trim ui.chat_buffer in
  if text = "" then ({ ui with chat_buffer = "" }, None)
  else if text.[0] = '/' then parse_slash state ui text
  else (done_ui ui, Some (View_state.Send_chat text))

let chat_update state ui ~scroll_limit = function
  | Escape | Tab -> ({ ui with focus = Viewport }, None)
  | Backspace -> ({ ui with chat_buffer = drop_last ui.chat_buffer }, None)
  | Enter -> submit_chat state ui
  | Arrow Up ->
      let last = scroll_limit () in
      ({ ui with chat_scroll = min last (ui.chat_scroll + 1) }, None)
  | Arrow Down -> ({ ui with chat_scroll = max 0 (ui.chat_scroll - 1) }, None)
  | Letter c ->
      let next = ui.chat_buffer ^ String.make 1 c in
      let chat_buffer =
        if String.length next > 200 then ui.chat_buffer else next
      in
      ({ ui with chat_buffer }, None)
  | _ -> (ui, None)

let prompt_update ui = function
  | Escape -> ({ ui with focus = Viewport }, None)
  | Tab -> ({ ui with focus = Chat }, None)
  | Arrow Left -> ({ ui with prompt_yes = true }, None)
  | Arrow Right -> ({ ui with prompt_yes = false }, None)
  | Enter ->
      ( { ui with focus = Viewport },
        Some
          (if ui.prompt_yes then View_state.Accept_trade
           else View_state.Decline_trade) )
  | Letter ('y' | 'Y') ->
      ({ ui with focus = Viewport }, Some View_state.Accept_trade)
  | Letter ('n' | 'N') ->
      ({ ui with focus = Viewport }, Some View_state.Decline_trade)
  | _ -> (ui, None)

let open_detail state ui =
  let detail =
    match ui.viewport with
    | Board -> Option.map (fun i -> Tile i) ui.tile
    | Table -> Option.map (fun id -> Player id) ui.player
    | Cards ->
        let items = inventory_items state ui in
        List.nth_opt items (View_panel.item_index items ui.card_index)
        |> Option.map (function
          | View_panel.Card card -> Held_card card
          | View_panel.Deed square -> Tile square.index)
  in
  { ui with detail; scroll = 0 }

let move_cards state ui direction =
  let items = inventory_items state ui in
  let step =
    match direction with
    | Left -> -1
    | Right -> 1
    | Up -> -2
    | Down -> 2
  in
  let index = View_panel.item_index items ui.card_index in
  { ui with card_index = View_panel.item_index items (index + step) }

let rec update state ui ~scroll_limit key =
  let stay ui = (ui, None) in
  if ui.detail = None && ui.focus = Chat then
    chat_update state ui ~scroll_limit key
  else if is_quit key then (ui, Some View_state.Quit)
  else if ui.detail = None && ui.focus = Prompt && answers_trade state ui then
    prompt_update ui key
  else if ui.detail = None && ui.focus = Prompt then
    update state { ui with focus = Viewport } ~scroll_limit key
  else
    match (ui.detail, key) with
    | Some _, Escape -> stay { ui with detail = None; scroll = 0 }
    | Some _, Arrow ((Up | Down) as direction) ->
        let last = scroll_limit () in
        let step = if direction = Up then -1 else 1 in
        stay { ui with scroll = max 0 (min last (min last ui.scroll + step)) }
    | Some _, _ -> stay ui
    | None, Letter key -> (
        match menu_command state key with
        | Some command -> (ui, Some command)
        | None when answers_trade state ui && (key = 'y' || key = 'Y') ->
            (ui, Some View_state.Accept_trade)
        | None -> (
            match key with
            | '1' -> stay { ui with viewport = Board }
            | '2' -> stay { ui with viewport = Cards }
            | '3' -> stay { ui with viewport = Table }
            | '/' ->
                stay
                  {
                    ui with
                    focus = Chat;
                    chat_buffer =
                      (if ui.chat_buffer = "" then "/" else ui.chat_buffer);
                  }
            | _ -> (ui, command_of_key state key)))
    | None, Tab ->
        let focus = if answers_trade state ui then Prompt else Chat in
        stay { ui with focus }
    | None, Enter -> stay (open_detail state ui)
    | None, Arrow direction -> (
        match ui.viewport with
        | Board -> stay { ui with tile = move_tile state ui.tile direction }
        | Table -> (
            match direction with
            | Up | Down ->
                let step = if direction = Up then -1 else 1 in
                stay { ui with player = move_player state ui.player step }
            | _ -> stay ui)
        | Cards -> stay (move_cards state ui direction))
    | None, (Escape | Backspace) -> stay ui

let arrow = function
  | 'A' -> Some (Arrow Up)
  | 'B' -> Some (Arrow Down)
  | 'C' -> Some (Arrow Right)
  | 'D' -> Some (Arrow Left)
  | _ -> None

let decode ~read_more = function
  | '\r' | '\n' -> Some Enter
  | '\t' -> Some Tab
  | '\127' | '\008' -> Some Backspace
  | '\027' -> (
      let rec sequence plain =
        match read_more () with
        | Some '[' when plain -> sequence false
        | Some c when c >= '@' && c <= '~' -> if plain then arrow c else None
        | Some _ -> sequence false
        | None -> None
      in
      let rec string_escape previous =
        match read_more () with
        | None | Some '\007' -> None
        | Some '\\' when previous = '\027' -> None
        | Some c -> string_escape c
      in
      let rec intermediate () =
        match read_more () with
        | Some c when c >= ' ' && c <= '/' -> intermediate ()
        | _ -> None
      in
      match read_more () with
      | None -> Some Escape
      | Some ('[' | 'O') -> sequence true
      | Some (']' | 'P' | '^' | '_') -> string_escape '\000'
      | Some c when c >= ' ' && c <= '/' -> intermediate ()
      | Some _ -> None)
  | c when c >= ' ' && c < '\127' -> Some (Letter c)
  | _ -> None
