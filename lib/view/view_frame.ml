(* Board is 89 columns, the gutter is 3, and the chat column needs 39. One
   column stays free so the cursor does not wrap. *)
let board_columns = 89
let gutter = 3
let chrome_rows = 4

let minimum_size =
  (board_columns + gutter + 39 + 1, View_board.height + chrome_rows)

let fits (columns, rows) =
  columns >= fst minimum_size && rows >= snd minimum_size

let sidebar_width columns = columns - 1 - board_columns - gutter

open View_input

let line = View_style.line
let title = View_style.title

let paged (item : View_state.menu_item) =
  match item.command with
  | View_state.Build _ | View_state.Sell _ | View_state.Mortgage _
  | View_state.Unmortgage _ ->
      item.key >= '1' && item.key <= '9'
  | _ -> false

let menu (state : View_state.t) =
  state.menu
  |> List.filter_map (fun (item : View_state.menu_item) ->
      if item.command = View_state.Quit || paged item then None
      else
        Some
          (Printf.sprintf "[%c] %s" (Char.uppercase_ascii item.key) item.label))
  |> String.concat "   "

let property_lines (state : View_state.t) (ui : View_input.t) =
  let visible, page, pages, total = View_input.property_page state ui in
  if total = 0 then []
  else
    List.map
      (fun (item : View_state.menu_item) ->
        line
          (Printf.sprintf "[%c] %s" (Char.uppercase_ascii item.key) item.label))
      visible
    @ (if pages > 1 then
         [
           line
             (Printf.sprintf "Properties %d/%d   [0] more" (page + 1) pages);
         ]
       else [])
    @ [ [] ]

let tile_summary (state : View_state.t) index =
  match View_state.square state index with
  | None -> []
  | Some sq when sq.group = View_state.None && sq.price = None -> []
  | Some sq ->
      let owner =
        match sq.owner with
        | None -> "Unowned"
        | Some id -> View_state.player_name state id
      in
      let money =
        match (sq.price, sq.rent) with
        | Some price, Some rent ->
            Printf.sprintf "Price %s  Rent %s" (View_state.money price)
              (View_state.money rent)
        | Some price, None -> "Price " ^ View_state.money price
        | None, _ -> ""
      in
      let built =
        if sq.mortgaged then "Mortgaged"
        else if sq.hotel then "Hotel"
        else if sq.houses > 0 then Printf.sprintf "%d houses" sq.houses
        else "Open"
      in
      let bits = List.filter (fun bit -> bit <> "") [ owner; money; built ] in
      [ line (String.concat "  |  " bits) ]

let waiting (state : View_state.t) =
  let actionable =
    List.exists
      (fun (item : View_state.menu_item) -> item.command <> View_state.Quit)
      state.menu
  in
  if (not (View_screens.on_board state.screen)) || actionable then []
  else
    [
      line
        ("Waiting for " ^ View_state.player_name state state.current ^ ".");
    ]

let recent (state : View_state.t) =
  state.log |> List.rev |> List.take 3 |> List.rev
  |> List.map (fun entry -> line ("Log: " ^ entry))

let preview_note = line "PREVIEW  |  Sample actions shown for illustration."

let wrap width doc =
  List.concat_map
    (fun row ->
      if View_style.line_width row <= width then [ row ]
      else View_style.text [ row ] |> View_style.wrap width |> List.map line)
    doc

let board_center state (ui : View_input.t) ~preview =
  let prompt = View_screens.render state in
  let actions = menu state in
  let selection =
    match ui.tile with
    | None -> []
    | Some index ->
        [
          line
            (Printf.sprintf "Tile %02d  |  %s" index
               (View_state.square_name state index));
        ]
        @ tile_summary state index
        @ [ [] ]
  in
  let properties = property_lines state ui in
  [ [] ] @ selection
  @ (if preview then [ preview_note; [] ] else [])
  @ waiting state
  @ (if prompt = [] && actions = "" && properties = [] then []
     else
       (title "TURN ACTION" :: prompt)
       @ (if actions = "" then [] else [ []; line actions ])
       @ (if properties = [] then [ [] ] else [] :: properties))
  @ (title "RECENT ACTIVITY" :: recent state)
  |> wrap (View_board.center_width - 4)
  |> List.map (fun row -> View_style.plain "  " :: row)

let board_view state ui ~preview =
  let selected =
    if ui.View_input.focus = Viewport && ui.viewport = Board then ui.tile
    else None
  in
  View_board.render ?selected ~center:(board_center state ui ~preview) state

let cards_view state (ui : View_input.t) =
  let selected =
    if ui.focus = Viewport && ui.viewport = Cards then Some ui.card_index
    else None
  in
  View_cards.render ~width:board_columns ~selected
    ~local:(Option.is_some ui.local_player)
    state
    (View_input.inventory_player state ui)

let table_view state (ui : View_input.t) =
  let selected =
    if ui.focus = Viewport && ui.viewport = Table then ui.player else None
  in
  View_table.render ~width:board_columns ~selected state

let off_board state ~preview =
  let body =
    [ [] ]
    @ (if preview then [ preview_note; [] ] else [])
    @ View_screens.render state
    @ [ []; line (menu state) ]
    |> wrap (board_columns - 2)
    |> List.map (fun row -> View_style.plain " " :: row)
  in
  body

let left_pane state ui ~preview =
  if not (View_screens.on_board state.View_state.screen) then
    off_board state ~preview
  else
    match ui.View_input.viewport with
    | Board -> board_view state ui ~preview
    | Cards -> cards_view state ui
    | Table -> table_view state ui

let pad_doc height doc =
  let doc = List.take height doc in
  doc @ List.init (height - List.length doc) (fun _ -> [])

let join sidebar_w left right =
  View_style.pad board_columns left
  @ [
      View_style.plain " ";
      View_style.glyph View_style.accent "│";
      View_style.plain " ";
    ]
  @ View_style.crop sidebar_w right

let header (state : View_state.t) (ui : View_input.t) =
  let where =
    if not (View_screens.on_board state.screen) then ""
    else
      match ui.viewport with
      | Board -> "BOARD"
      | Cards -> "CARDS"
      | Table -> "TABLE"
  in
  let last_roll =
    match state.last_dice with
    | None -> ""
    | Some d ->
        Printf.sprintf "  |  Last roll %d + %d = %d" d.die1 d.die2
          (d.die1 + d.die2)
  in
  title (if where = "" then "MONOPOLY" else "MONOPOLY  " ^ where)
  @ line
      (Printf.sprintf "   Turn %02d  |  %s to play%s" state.turn
         (View_state.player_name state state.current)
         last_roll)

let tab (ui : View_input.t) key label viewport =
  if ui.viewport = viewport then Printf.sprintf ">%s %s" key label
  else Printf.sprintf "[%s] %s" key label

let property_hint (state : View_state.t) (ui : View_input.t) =
  let _, _, pages, total = View_input.property_page state ui in
  if total = 0 then ""
  else
    let more = if pages > 1 then "  [0] More" else "" in
    if total = 1 then "[1] Property" ^ more
    else Printf.sprintf "[1-%d] Properties%s" (min 9 total) more

let bottom (state : View_state.t) (ui : View_input.t) ~demo =
  let on_board = View_screens.on_board state.screen in
  let tabs =
    if not on_board then ""
    else
      String.concat "   "
        [
          tab ui "Shift+1" "Board" Board;
          tab ui "Shift+2" "Cards" Cards;
          tab ui "Shift+3" "Table" Table;
        ]
  in
  let line1 =
    [ menu state; property_hint state ui; tabs ]
    |> List.filter (fun part -> part <> "")
    |> String.concat "  "
  in
  let pay_owns_yes =
    List.exists
      (fun (item : View_state.menu_item) ->
        Char.lowercase_ascii item.key = 'y' && item.command = View_state.Pay)
      state.menu
  in
  let line2 =
    match ui.focus with
    | Chat -> "[Enter] Send   [Esc] Board   [Up/Down] History"
    | Prompt ->
        "[Left/Right] Choose   [Enter] Confirm   [Y/N] Answer   [Tab] Chat   \
         [Esc] Board   [Q] Quit"
    | Viewport ->
        let answer =
          if not (View_input.answers_trade state ui) then ""
          else if pay_owns_yes then "[Tab] Trade, then chat   "
          else "[Y] Accept   [N] Decline   "
        in
        let chat =
          if View_input.answers_trade state ui && pay_owns_yes then ""
          else "[Tab] Chat   "
        in
        let browse = if demo then "[ and ] Browse   " else "" in
        answer ^ chat
        ^ "[/] Command   [Arrows] Move   [Enter] Inspect   " ^ browse
        ^ "[Q] Quit"
  in
  (line line1, line line2)

let inspector columns state = function
  | View_input.Tile index ->
      ( title "TILE"
        @ line
            (Printf.sprintf "   %02d  |  %s" index
               (View_state.square_name state index)),
        wrap (columns - 1) ([] :: View_panel.tile_details state index) )
  | Player id ->
      ( title "PLAYER" @ line ("   " ^ View_state.player_name state id),
        wrap (columns - 1) ([] :: View_panel.player_details state id) )
  | Held_card card ->
      ( title "HELD CARD" @ line ("   " ^ card.title),
        wrap (columns - 1)
          [
            [];
            line ("Deck: " ^ View_state.deck_name card.deck);
            [];
            line card.body;
          ] )

let content_rows rows = rows - chrome_rows

let scroll_limit ~size:(columns, rows) state (ui : View_input.t) =
  match ui.detail with
  | Some detail ->
      let _, body = inspector columns state detail in
      max 0 (List.length body - (rows - 2))
  | None when ui.focus = Chat ->
      View_sidebar.scroll_limit ~width:(sidebar_width columns)
        ~rows:(content_rows rows) ui state
  | None -> 0

let page rows heading body footer =
  let visible = List.take (rows - 2) body in
  let gap = List.init (rows - 2 - List.length visible) (fun _ -> []) in
  (heading :: visible) @ gap @ [ footer ]

let render ~size:((columns, rows) as size) ~preview ~demo (ui : View_input.t)
    (state : View_state.t) =
  let doc =
    if not (fits size) then
      [
        title
          (Printf.sprintf "Resize terminal: need %dx%d (current %dx%d)"
             (fst minimum_size) (snd minimum_size) columns rows);
        line "[Q] Quit";
      ]
    else
      match ui.detail with
      | Some detail ->
          let heading, body = inspector columns state detail in
          let length = List.length body in
          let offset = min ui.scroll (max 0 (length - (rows - 2))) in
          let scroll =
            if length > rows - 2 then
              Printf.sprintf "[Up/Down] Scroll  %d-%d/%d   " (offset + 1)
                (offset + rows - 2)
                length
            else ""
          in
          page rows heading (List.drop offset body)
            (line (scroll ^ "[Esc] Back   [Q] Quit"))
      | None ->
          let body_h = content_rows rows in
          let sidebar_w = sidebar_width columns in
          let left = pad_doc body_h (left_pane state ui ~preview) in
          let right =
            pad_doc body_h
              (View_sidebar.render ~width:sidebar_w ~rows:body_h ui state)
          in
          let paired = List.map2 (join sidebar_w) left right in
          let menu1, menu2 = bottom state ui ~demo in
          (header state ui :: paired)
          @ [ View_style.hrule (columns - 1); menu1; menu2 ]
  in
  doc |> List.take (max 0 rows) |> List.map (View_style.crop (columns - 1))
