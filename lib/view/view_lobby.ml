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
      Stay { t with draft = View_input.drop_last t.draft; error = None }
  | Letter c when t.focus = Editing ->
      let draft = t.draft ^ String.make 1 c in
      if String.length draft > 200 then Stay t
      else Stay { t with draft; error = None }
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

let tail width text =
  if width <= 0 || String.length text <= width then text
  else
    let start = String.length text - width in
    let rec boundary i =
      if i >= String.length text then String.length text
      else if Char.code text.[i] land 0xc0 <> 0x80 then i
      else boundary (i + 1)
    in
    let start = boundary start in
    String.sub text start (String.length text - start)

let wrap_text width text =
  View_style.wrap width text |> List.map View_style.line

let render ?size ~port ~you (lobby : Room.lobby) t =
  let width =
    match size with
    | None -> 80
    | Some (columns, _) -> max 1 (columns - 1)
  in
  let host = you = lobby.host in
  let roster =
    List.concat_map
      (fun member -> wrap_text width (person you lobby.host member))
      lobby.members
  in
  let chat =
    last 12 lobby.chat
    |> List.concat_map (fun message -> wrap_text width (chat_line message))
  in
  let draft =
    let raw = if t.focus = Editing then "> " ^ t.draft ^ "_" else "> " ^ t.draft in
    if size = None then raw else tail width raw
  in
  let hint =
    if host then "Type and Enter send   Tab moves to Start   Esc quits"
    else "Type and Enter send   Esc quits"
  in
  let doc =
    [ View_style.title "MONOPOLY"; View_style.line (Printf.sprintf "Port %d" port) ]
    @ roster
    @ [ View_style.line "" ]
    @ chat
    @ [ View_style.line ""; row (t.focus = Editing) draft ]
    @ (if host then [ row (t.focus = Starting) "Start" ] else [])
    @ [ View_style.line "" ]
    @ (match t.error with
      | None -> []
      | Some message -> wrap_text width message)
    @ (wrap_text width hint)
  in
  let doc = List.map (View_style.crop width) doc in
  match size with
  | None -> doc
  | Some (_, rows) -> List.take (max 0 rows) doc
