open View_input

type launch =
  | Local of {
      names : string list;
      seed : int option;
    }
  | Host of {
      name : string;
      port : int;
      seed : int option;
    }
  | Join of {
      address : string;
      name : string;
      port : int;
    }

type mode =
  | Local
  | Host
  | Join

type field =
  | Mode
  | Count
  | Name of int
  | Address
  | Port
  | Seed
  | Start

type t = {
  mode : mode;
  focus : field;
  count : int;
  names : string array;
  address : string;
  port : string;
  seed : string;
  error : string option;
}

type step =
  | Stay of t
  | Launch of launch
  | Quit

let default_names =
  [| "Alex"; "Blake"; "Casey"; "Drew"; "Evan"; "Fran"; "Gray"; "Harper" |]

let initial ~port =
  {
    mode = Local;
    focus = Mode;
    count = 2;
    names = Array.copy default_names;
    address = "";
    port = string_of_int port;
    seed = "";
    error = None;
  }

let fields t =
  let players n = List.init n (fun i -> Name i) in
  match t.mode with
  | Local -> [ Mode; Count ] @ players t.count @ [ Seed; Start ]
  | Host -> [ Mode; Name 0; Port; Seed; Start ]
  | Join -> [ Mode; Address; Name 0; Port; Start ]

let keep t =
  if List.exists (( = ) t.focus) (fields t) then t
  else
    {
      t with
      focus =
        (match t.focus with
        | Name _ -> Count
        | _ -> Mode);
      error = None;
    }

let shift t delta =
  let rows = fields t in
  let index =
    match List.find_index (( = ) t.focus) rows with
    | None -> 0
    | Some i -> i
  in
  let n = List.length rows in
  { t with focus = List.nth rows ((index + delta + n) mod n); error = None }

let next_mode = function
  | Local -> Host
  | Host -> Join
  | Join -> Local

let prev_mode = function
  | Local -> Join
  | Host -> Local
  | Join -> Host

let choose t delta =
  match t.focus with
  | Mode ->
      let mode = if delta > 0 then next_mode t.mode else prev_mode t.mode in
      keep { t with mode; error = None }
  | Count ->
      keep { t with count = max 2 (min 8 (t.count + delta)); error = None }
  | Name _ | Address | Port | Seed | Start -> t

let map_text t f =
  match t.focus with
  | Name i ->
      let names = Array.copy t.names in
      names.(i) <- f names.(i);
      { t with names; error = None }
  | Address -> { t with address = f t.address; error = None }
  | Port -> { t with port = f t.port; error = None }
  | Seed -> { t with seed = f t.seed; error = None }
  | Mode | Count | Start -> t

let append t c = map_text t (fun text -> text ^ String.make 1 c)

let backspace t =
  map_text t (fun text ->
      if text = "" then "" else String.sub text 0 (String.length text - 1))

let name_error =
  "Enter a player name of 1 to 32 bytes without control characters."

let check_name raw =
  let name = String.trim raw in
  if
    name = ""
    || String.length name > 32
    || String.exists (fun c -> c < ' ' || c = '\127') name
  then Error name_error
  else Ok name

let check_names raws =
  let rec go seen = function
    | [] -> Ok (List.rev seen)
    | raw :: rest -> (
        match check_name raw with
        | Error _ as err -> err
        | Ok name when List.mem name seen ->
            Error "Each player needs a different name."
        | Ok name -> go (name :: seen) rest)
  in
  go [] raws

let check_port raw =
  match int_of_string_opt (String.trim raw) with
  | Some port when port > 0 && port <= 65535 -> Ok port
  | _ -> Error "Port must be from 1 to 65535."

let check_seed raw =
  let raw = String.trim raw in
  if raw = "" then Ok None
  else
    match int_of_string_opt raw with
    | Some n -> Ok (Some n)
    | None -> Error "Seed must be an integer."

let check_address raw =
  let address = String.trim raw in
  if address = "" then Error "Enter the host address." else Ok address

let used_names t n = Array.to_list (Array.sub t.names 0 n)

let submit t =
  let invalid msg = Stay { t with error = Some msg } in
  match t.mode with
  | Local -> (
      match (check_names (used_names t t.count), check_seed t.seed) with
      | Error msg, _ | _, Error msg -> invalid msg
      | Ok names, Ok seed -> Launch (Local { names; seed }))
  | Host -> (
      match (check_name t.names.(0), check_port t.port, check_seed t.seed) with
      | Error msg, _, _ | _, Error msg, _ | _, _, Error msg -> invalid msg
      | Ok name, Ok port, Ok seed -> Launch (Host { name; port; seed }))
  | Join -> (
      match
        (check_address t.address, check_name t.names.(0), check_port t.port)
      with
      | Error msg, _, _ | _, Error msg, _ | _, _, Error msg -> invalid msg
      | Ok address, Ok name, Ok port -> Launch (Join { address; name; port }))

let update t key =
  match key with
  | Escape -> Quit
  | Arrow Up -> Stay (shift t (-1))
  | Arrow Down | Tab -> Stay (shift t 1)
  | Arrow Left -> Stay (choose t (-1))
  | Arrow Right -> Stay (choose t 1)
  | Enter -> if t.focus = Start then submit t else Stay (shift t 1)
  | Backspace -> Stay (backspace t)
  | Letter c -> Stay (append t c)

let label t = function
  | Mode -> "Mode"
  | Count -> "Players"
  | Name _ when t.mode <> Local -> "Name"
  | Name i -> Printf.sprintf "Player %d" (i + 1)
  | Address -> "Address"
  | Port -> "Port"
  | Seed -> "Seed"
  | Start -> "Start"

let value t = function
  | Mode -> (
      match t.mode with
      | Local -> "Local"
      | Host -> "Host"
      | Join -> "Join")
  | Count -> string_of_int t.count
  | Name i -> t.names.(i)
  | Address -> t.address
  | Port -> t.port
  | Seed -> t.seed
  | Start -> ""

let row_text t = function
  | Start -> "Start"
  | field -> Printf.sprintf "%-10s%s" (label t field) (value t field)

let row t field =
  let style =
    if field = t.focus then View_style.selected else View_style.none
  in
  [ View_style.piece style (row_text t field) ]

let hint =
  "Up/Down move   Left/Right change   Type to edit   Enter start   Esc quit"

let render t =
  [ View_style.title "MONOPOLY"; View_style.line "" ]
  @ List.map (row t) (fields t)
  @ [ View_style.line "" ]
  @ (match t.error with
    | None -> []
    | Some msg -> [ View_style.line msg ])
  @ [ View_style.line hint ]
