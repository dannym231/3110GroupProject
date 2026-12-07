open View_input

type focus =
  | Editing
  | Starting

type t = {
  focus : focus;
  draft : string;
  error : string option;
}

type step =
  | Stay of t
  | Send of string
  | Start
  | Quit

let initial = { focus = Editing; draft = ""; error = None }
let report t message = { t with error = Some message }
let clear_draft t = { t with draft = ""; error = None }

let toggle = function
  | Editing -> Starting
  | Starting -> Editing

let update ~host t key =
  match key with
  | Escape -> Quit
  | Arrow (Left | Right) -> Stay t
  | Arrow Up | Arrow Down | Tab when host ->
      Stay { t with focus = toggle t.focus; error = None }
  | Arrow Up | Arrow Down | Tab -> Stay t
  | Enter when host && t.focus = Starting -> Start
  | Enter ->
      let text = String.trim t.draft in
      if text = "" then Stay t else Send text
  | Backspace when t.focus = Editing ->
      let draft =
        if t.draft = "" then ""
        else String.sub t.draft 0 (String.length t.draft - 1)
      in
      Stay { t with draft; error = None }
  | Letter c when t.focus = Editing ->
      Stay { t with draft = t.draft ^ String.make 1 c; error = None }
  | Backspace | Letter _ -> Stay t

let last n lines =
  let extra = List.length lines - n in
  if extra <= 0 then lines else List.drop extra lines

let chat_line (message : View_state.chat_message) =
  match message.kind with
  | View_state.System -> message.text
  | View_state.Chat -> message.author ^ ": " ^ message.text

let person you host (member : Room.member) =
  let tags =
    (if member.id = host then [ "host" ] else [])
    @ (if member.id = you then [ "you" ] else [])
    @ if member.connected then [] else [ "disconnected" ]
  in
  let suffix = if tags = [] then "" else "  " ^ String.concat " " tags in
  member.name ^ suffix

let row focused text =
  let style = if focused then View_style.selected else View_style.none in
  [ View_style.piece style text ]

let render ~port ~you (lobby : Room.lobby) t =
  let host = you = lobby.host in
  let roster =
    List.map
      (fun member -> View_style.line (person you lobby.host member))
      lobby.members
  in
  let chat =
    last 12 lobby.chat |> List.map (fun message -> View_style.line (chat_line message))
  in
  let hint =
    if host then "Type and Enter send   Tab moves to Start   Esc quits"
    else "Type and Enter send   Esc quits"
  in
  [ View_style.title "MONOPOLY"; View_style.line (Printf.sprintf "Port %d" port) ]
  @ roster
  @ [ View_style.line "" ]
  @ chat
  @ [
      View_style.line "";
      row (t.focus = Editing) ("> " ^ t.draft);
    ]
  @ (if host then [ row (t.focus = Starting) "Start" ] else [])
  @ [ View_style.line "" ]
  @ (match t.error with
    | None -> []
    | Some message -> [ View_style.line message ])
  @ [ View_style.line hint ]
