let card_w = 42
let page_size = 4
let line = View_style.line
let plain = View_style.plain

let kind_label = function
  | View_panel.Card card -> "Card: " ^ card.title
  | View_panel.Deed square ->
      Printf.sprintf "Deed #%02d: %s" square.index square.name

let detail = function
  | View_panel.Card card -> View_state.deck_name card.deck
  | View_panel.Deed square -> (
      let built =
        if square.hotel then "Hotel"
        else if square.houses > 0 then
          Printf.sprintf "%d house%s" square.houses
            (if square.houses = 1 then "" else "s")
        else if square.mortgaged then "Mortgaged"
        else "Open"
      in
      let built = built ^ "  " ^ View_panel.group_name square.group in
      match square.price with
      | None -> built
      | Some n -> built ^ "  " ^ View_state.money n)

let deed_actions (state : View_state.t) = function
  | Some (View_panel.Deed square) ->
      let free key (command : View_state.command) =
        not
          (List.exists
             (fun (item : View_state.menu_item) ->
               Char.lowercase_ascii item.key = key && item.command <> command)
             state.menu)
      in
      let labels =
        List.filter_map
          (fun (item : View_state.menu_item) ->
            match item.command with
            | View_state.Build i when i = square.index && free 'b' item.command
              ->
                Some "[B] Build"
            | View_state.Sell i when i = square.index && free 's' item.command
              ->
                Some "[S] Sell"
            | View_state.Mortgage i
              when i = square.index && free 'm' item.command ->
                Some "[M] Mortgage"
            | View_state.Unmortgage i
              when i = square.index && free 'u' item.command ->
                Some "[U] Unmortgage"
            | _ -> None)
          state.menu
      in
      if labels = [] then [] else [ line (String.concat "   " labels) ]
  | _ -> []

let box_line style text =
  let inner = card_w - 2 in
  [
    View_style.glyph style "│";
    View_style.piece style (View_style.fit inner text);
    View_style.glyph style "│";
  ]

let card selected index item =
  let on = selected = Some index in
  let ink = if on then View_style.selected else View_style.none in
  let border = if on then View_style.selected else View_style.accent in
  let top, bottom =
    let span left right =
      View_style.glyph border left
      :: List.init (card_w - 2) (fun _ -> View_style.glyph border "─")
      @ [ View_style.glyph border right ]
    in
    (span "┌" "┐", span "└" "┘")
  in
  let mark = if on then ">" else " " in
  [
    top;
    box_line ink (mark ^ kind_label item);
    box_line ink (detail item);
    bottom;
  ]

let blank = List.init 4 (fun _ -> [ plain (String.make card_w ' ') ])

let rec zip left right =
  match (left, right) with
  | x :: xs, y :: ys -> (x @ [ plain " " ] @ y) :: zip xs ys
  | x :: xs, [] -> x :: zip xs []
  | [], y :: ys -> y :: zip [] ys
  | [], [] -> []

let pair selected start items =
  match items with
  | [ a; b ] -> zip (card selected start a) (card selected (start + 1) b)
  | [ a ] -> zip (card selected start a) blank
  | _ -> []

let render ~width:_ ~selected ~local state player =
  let heading = if local then "YOUR ITEMS" else "CURRENT PLAYER" in
  match player with
  | None -> [ View_style.title heading; line "Player unavailable." ]
  | Some (p : View_state.player) ->
      let items = View_panel.items state p in
      let total = List.length items in
      let index =
        match selected with
        | None -> 0
        | Some n -> if total = 0 then 0 else View_panel.item_index items n
      in
      let chosen =
        match selected with
        | None -> None
        | Some _ -> List.nth_opt items index
      in
      let start = if total = 0 then 0 else index / page_size * page_size in
      let page = items |> List.drop start |> List.take page_size in
      let grid =
        match page with
        | [] -> [ line "No cards or deeds." ]
        | a :: b :: rest -> (
            pair selected start [ a; b ]
            @
            match rest with
            | [] -> []
            | _ -> [] :: pair selected (start + 2) rest)
        | one -> pair selected start one
      in
      View_style.title heading
      :: View_panel.player_label state p
      :: line ("Cash: " ^ View_state.money p.cash)
      :: line
           (Printf.sprintf "Cards: %d  |  Deeds: %d" (List.length p.cards)
              (total - List.length p.cards))
      :: [] :: grid
      @
      (if total > page_size then
         [
           line
             (Printf.sprintf "Items %d-%d of %d" (start + 1)
                (start + List.length page)
                total);
         ]
       else [])
      @ deed_actions state chosen
