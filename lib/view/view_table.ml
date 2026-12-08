let line = View_style.line

let deeds (state : View_state.t) id =
  List.length
    (List.filter
       (fun (sq : View_state.square) -> sq.owner = Some id)
       state.squares)

let status (state : View_state.t) (p : View_state.player) =
  let tags =
    (if p.id = state.current then [ "TURN" ] else [])
    @ (if p.bankrupt then [ "OUT" ] else [])
    @ if p.in_jail then [ "JAIL" ] else []
  in
  match tags with
  | [] -> ""
  | tags -> "  " ^ String.concat " " tags

let emphasize on line =
  if not on then line
  else
    List.map
      (fun (p : View_style.piece) ->
        { p with style = { p.style with inverse = true } })
      line

let seat state selected (p : View_state.player) =
  let on = selected = Some p.id in
  let mark = if on then ">" else " " in
  let count = deeds state p.id in
  emphasize on
    ((View_style.plain mark :: View_panel.player_label state p)
    @ [
        View_style.plain (status state p);
        View_style.plain
          (Printf.sprintf "   %s   %d deed%s" (View_state.money p.cash) count
             (if count = 1 then "" else "s"));
      ])

let render ~width:_ ~selected (state : View_state.t) =
  let players =
    let n = List.length state.players in
    let chosen =
      List.find_index
        (fun (p : View_state.player) -> Some p.id = selected)
        state.players
      |> Option.value ~default:0
    in
    let start = if n <= 8 then 0 else chosen / 8 * 8 in
    state.players |> List.drop start |> List.take 8
  in
  View_style.title "TABLE"
  :: line "The board is in the middle. You are looking around the table."
  :: line "                 +----------------------+"
  :: line "                 |      MONOPOLY       |"
  :: line "                 +----------------------+"
  :: []
  :: List.concat_map
       (fun (p : View_state.player) ->
         [
           seat state selected p;
           line ("    " ^ View_state.square_name state p.position);
           [];
         ])
       players
