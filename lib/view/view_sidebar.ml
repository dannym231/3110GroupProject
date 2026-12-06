let line = View_style.line
let plain = View_style.plain

let deeds (state : View_state.t) id =
  List.length
    (List.filter
       (fun (sq : View_state.square) -> sq.owner = Some id)
       state.squares)

let wrap width text =
  (* shortcut: chat columns count bytes, same as the rest of the terminal. *)
  if width <= 1 then [ "" ] else View_style.wrap width text

let feed_lines width (state : View_state.t) =
  let activity =
    state.log |> List.rev |> List.take 12 |> List.rev
    |> List.concat_map (wrap width)
  in
  let chat =
    List.concat_map
      (fun (msg : View_state.chat_message) ->
        let text =
          match msg.kind with
          | View_state.Chat -> msg.author ^ ": " ^ msg.text
          | View_state.System -> msg.text
        in
        wrap width text)
      state.chat
  in
  match (activity, chat) with
  | [], chat -> chat
  | activity, [] -> activity
  | activity, chat -> activity @ [ "" ] @ chat

let property_names (state : View_state.t) squares =
  match squares with
  | [] -> "nothing"
  | squares ->
      String.concat ", " (List.map (View_state.square_name state) squares)

let offer_line (state : View_state.t) (side : View_state.trade_side) =
  Printf.sprintf "%s and %s"
    (View_state.money side.cash)
    (property_names state side.squares)

let prompt_block width yes (state : View_state.t) attention =
  let trade =
    match attention with
    | View_input.No_trade -> None
    | Answer trade | Waiting trade | Watching trade -> Some trade
  in
  match trade with
  | None -> []
  | Some trade ->
      let choice =
        match attention with
        | Answer _ -> if yes then "[> Yes]   [  No]" else "[  Yes]   [> No]"
        | Waiting _ -> "[/cancel] withdraws"
        | Watching _ | No_trade -> "Waiting on them"
      in
      let intro =
        match attention with
        | Answer _ ->
            View_state.player_name state trade.offer.player ^ " has offered you"
        | Waiting _ ->
            "Waiting on " ^ View_state.player_name state trade.request.player
        | Watching _ | No_trade ->
            View_state.player_name state trade.offer.player
            ^ " offered "
            ^ View_state.player_name state trade.request.player
      in
      let body =
        [
          intro;
          offer_line state trade.offer;
          "for " ^ offer_line state trade.request;
          choice;
        ]
        |> List.concat_map (wrap width)
      in
      [ View_style.hrule width ] @ List.map (fun text -> [ plain text ]) body

let flags (state : View_state.t) (p : View_state.player) =
  let tags =
    (if p.id = state.current then [ "TURN" ] else [])
    @ (if p.bankrupt then [ "OUT" ] else [])
    @ if p.in_jail then [ "JAIL" ] else []
  in
  match tags with
  | [] -> ""
  | tags -> "  " ^ String.concat " " tags

let status_block width (state : View_state.t) =
  let players = List.take 6 state.players in
  let rows =
    line
      (Printf.sprintf "Turn %02d  %s" state.turn
         (View_state.player_name state state.current))
    :: List.map
         (fun (p : View_state.player) ->
           let count = deeds state p.id in
           View_panel.player_label state p
           @ [
               plain (flags state p);
               plain
                 (Printf.sprintf "  %s  %d deed%s" (View_state.money p.cash)
                    count
                    (if count = 1 then "" else "s"));
             ])
         players
    @
    if List.length state.players > 6 then
      [ line (Printf.sprintf "%d more" (List.length state.players - 6)) ]
    else []
  in
  List.map (View_style.crop width) rows

let notice_block width = function
  | None -> []
  | Some text ->
      [ View_style.hrule width ]
      @ List.map
          (fun text -> [ View_style.piece View_style.muted text ])
          (wrap width text)

let composer width (ui : View_input.t) =
  let raw =
    match (ui.focus, ui.chat_buffer) with
    | Chat, _ -> "> " ^ ui.chat_buffer ^ " "
    | _, "" -> "> / or Tab to chat"
    | _, buffer -> "> " ^ buffer
  in
  let style =
    if ui.focus = Chat then View_style.selected else View_style.muted
  in
  [ [ View_style.piece style (View_style.fit width raw) ] ]

let layout ~width ~rows (ui : View_input.t) (state : View_state.t) =
  let attention = View_input.trade_attention state ui in
  let status = status_block width state in
  let prompt = prompt_block width ui.prompt_yes state attention in
  let notice = notice_block width ui.local_notice in
  let composer = composer width ui in
  let rule = [ View_style.hrule (max 0 width) ] in
  let fixed =
    List.length status + List.length rule + List.length prompt
    + List.length notice + List.length rule + List.length composer
  in
  let feed_h = max 0 (rows - fixed) in
  let lines = feed_lines width state in
  (lines, feed_h, status, rule, prompt, notice, composer)

let window lines feed_h scroll =
  let count = List.length lines in
  let scroll = min (max 0 scroll) (max 0 (count - max feed_h 1)) in
  let finish = count - scroll in
  let start = max 0 (finish - feed_h) in
  let visible = lines |> List.drop start |> List.take feed_h in
  visible @ List.init (feed_h - List.length visible) (fun _ -> "")

let render ~width ~rows ui state =
  let lines, feed_h, status, rule, prompt, notice, composer =
    layout ~width ~rows ui state
  in
  let feed =
    List.map line (window lines feed_h ui.chat_scroll)
    |> List.map (View_style.crop width)
  in
  let doc = status @ rule @ feed @ prompt @ notice @ rule @ composer in
  let extra = List.length doc - rows in
  if extra > 0 then List.drop extra doc
  else doc @ List.init (rows - List.length doc) (fun _ -> [])

let scroll_limit ~width ~rows ui state =
  let lines, feed_h, _, _, _, _, _ = layout ~width ~rows ui state in
  max 0 (List.length lines - max feed_h 1)
