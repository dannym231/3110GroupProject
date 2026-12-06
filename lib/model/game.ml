type player = {
  id : string;
  name : string;
  cash : int;
  position : int;
}

type phase =
  | Awaiting_roll
  | Awaiting_buy of int
  | Awaiting_rent of {
      square : int;
      owner : string;
      amount : int;
    }

type trade_offer = {
  from_player : string;
  to_player : string;
  offer_cash : int;
  offer_squares : int list;
  request_cash : int;
  request_squares : int list;
}

type t = {
  board : Board.t;
  players : player list;  (** in turn order *)
  current : int;  (** index into [players] *)
  turn : int;
  phase : phase;
  owners : (int * string) list;  (** square index -> owner id *)
  log : string list;  (** newest first *)
  last_dice : (int * int) option;
  pending_trade : trade_offer option;
}

let starting_cash = 1500
let go_salary = 200

let create board ids =
  if List.length ids < 2 then invalid_arg "Game.create: need two players";
  let unique = List.sort_uniq compare (List.map fst ids) in
  if List.length unique <> List.length ids then
    invalid_arg "Game.create: duplicate player id";
  let players =
    List.map
      (fun (id, name) -> { id; name; cash = starting_cash; position = 0 })
      ids
  in
  let first = List.hd players in
  {
    board;
    players;
    current = 0;
    turn = 1;
    phase = Awaiting_roll;
    owners = [];
    log = [ first.name ^ " to roll." ];
    last_dice = None;
    pending_trade = None;
  }

let board g = g.board
let players g = g.players
let current g = List.nth g.players g.current
let turn g = g.turn
let phase g = g.phase
let owner g i = List.assoc_opt i g.owners
let last_dice g = g.last_dice
let pending_trade g = g.pending_trade
let log g = List.rev g.log
let note msg g = { g with log = msg :: g.log }
let name_of g id = (List.find (fun p -> p.id = id) g.players).name

let update_player id f g =
  {
    g with
    players = List.map (fun p -> if p.id = id then f p else p) g.players;
  }

let add_cash id amount =
  update_player id (fun p -> { p with cash = p.cash + amount })

let square_name g i = (Board.square g.board i).name

let end_turn g =
  let next = (g.current + 1) mod List.length g.players in
  let g = { g with current = next; turn = g.turn + 1; phase = Awaiting_roll } in
  note ((current g).name ^ " to roll.") g

let resolve_landing g =
  let p = current g in
  let i = p.position in
  let sq = Board.square g.board i in
  match Board.price sq with
  | Some _ -> (
      match owner g i with
      | None -> { g with phase = Awaiting_buy i }
      | Some o when o = p.id ->
          end_turn (note (p.name ^ " owns " ^ sq.name ^ " already.") g)
      | Some o ->
          let dice_total =
            match g.last_dice with
            | Some (a, b) -> a + b
            | None -> 0
          in
          let amount = Board.rent g.board ~owner_of:(owner g) ~dice_total i in
          let g =
            note
              (Printf.sprintf "%s owes %s $%d rent." p.name (name_of g o) amount)
              g
          in
          { g with phase = Awaiting_rent { square = i; owner = o; amount } })
  | None ->
      let msg =
        match sq.kind with
        | Board.Tax _ -> Some "Taxes come in MS3."
        | Board.Chance | Board.Community_chest -> Some "Cards come in MS3."
        | Board.Go_to_jail -> Some "Jail comes in MS3."
        | _ -> None
      in
      let g =
        match msg with
        | Some m -> note m g
        | None -> g
      in
      end_turn g

let roll (d1, d2) g =
  if g.phase <> Awaiting_roll then Error "You can't roll right now."
  else if d1 < 1 || d1 > 6 || d2 < 1 || d2 > 6 then
    Error "Dice must be between 1 and 6."
  else
    let p = current g in
    let size = Board.size g.board in
    let raw = p.position + d1 + d2 in
    let position = raw mod size in
    let g = update_player p.id (fun p -> { p with position }) g in
    let g = { g with last_dice = Some (d1, d2) } in
    let g =
      note
        (Printf.sprintf "%s rolled %d + %d and landed on %s." p.name d1 d2
           (square_name g position))
        g
    in
    let g =
      if raw >= size then
        add_cash p.id go_salary g
        |> note
             (Printf.sprintf "%s collected $%d for passing Go." p.name go_salary)
      else g
    in
    Ok (resolve_landing g)

let buy g =
  match g.phase with
  | Awaiting_buy i ->
      let p = current g in
      let sq = Board.square g.board i in
      let price = Option.get (Board.price sq) in
      if p.cash < price then
        Error (Printf.sprintf "%s can't afford %s." p.name sq.name)
      else
        let g = add_cash p.id (-price) g in
        let g = { g with owners = (i, p.id) :: g.owners } in
        let g =
          note (Printf.sprintf "%s bought %s for $%d." p.name sq.name price) g
        in
        Ok (end_turn g)
  | _ -> Error "There's nothing to buy right now."

let pass g =
  match g.phase with
  | Awaiting_buy i ->
      let p = current g in
      Ok (end_turn (note (p.name ^ " passed on " ^ square_name g i ^ ".") g))
  | _ -> Error "There's nothing to pass on right now."

let pay g =
  match g.phase with
  | Awaiting_rent { owner; amount; _ } ->
      let p = current g in
      let g = add_cash p.id (-amount) g |> add_cash owner amount in
      let g =
        note
          (Printf.sprintf "%s paid %s $%d." p.name (name_of g owner) amount)
          g
      in
      Ok (end_turn g)
  | _ -> Error "There's no rent to pay right now."

let lookup g id = List.find_opt (fun p -> p.id = id) g.players

let duplicate squares =
  let rec go = function
    | a :: b :: rest -> a = b || go (b :: rest)
    | _ -> false
  in
  go (List.sort compare squares)

let list_names g = function
  | [] -> "nothing"
  | ids -> String.concat ", " (List.map (square_name g) ids)

let require_deeds g id squares =
  let rec go = function
    | [] -> Ok ()
    | i :: rest -> (
        if i < 0 || i >= Board.size g.board then
          Error (Printf.sprintf "Square %d is not on the board." i)
        else
          match owner g i with
          | Some o when o = id -> go rest
          | _ ->
              Error
                (Printf.sprintf "%s does not own %s." (name_of g id)
                   (square_name g i)))
  in
  go squares

let propose_trade offer g =
  match g.pending_trade with
  | Some _ -> Error "A trade is already on the table."
  | None -> (
      match (lookup g offer.from_player, lookup g offer.to_player) with
      | None, _ | _, None -> Error "That player is not in the game."
      | Some _, Some _ when offer.from_player = offer.to_player ->
          Error "Trade with someone else."
      | Some from_p, Some to_p -> (
          if
            offer.offer_cash = 0 && offer.request_cash = 0
            && offer.offer_squares = [] && offer.request_squares = []
          then Error "Offer something."
          else if offer.offer_cash < 0 || offer.request_cash < 0 then
            Error "Cash cannot be negative."
          else if
            duplicate offer.offer_squares || duplicate offer.request_squares
          then Error "Name each square once."
          else if offer.offer_cash > from_p.cash then
            Error
              (Printf.sprintf "%s can't offer $%d." from_p.name offer.offer_cash)
          else if offer.request_cash > to_p.cash then
            Error
              (Printf.sprintf "%s can't put up $%d." to_p.name
                 offer.request_cash)
          else
            match
              ( require_deeds g offer.from_player offer.offer_squares,
                require_deeds g offer.to_player offer.request_squares )
            with
            | Error msg, _ | _, Error msg -> Error msg
            | Ok (), Ok () ->
                let msg =
                  Printf.sprintf "%s offers %s $%d and %s for $%d and %s."
                    from_p.name to_p.name offer.offer_cash
                    (list_names g offer.offer_squares)
                    offer.request_cash
                    (list_names g offer.request_squares)
                in
                Ok (note msg { g with pending_trade = Some offer })))

let give_deeds id squares owners =
  List.fold_left
    (fun owners i -> (i, id) :: List.remove_assoc i owners)
    owners squares

let accept_trade ~by g =
  match g.pending_trade with
  | None -> Error "There's no trade to accept."
  | Some offer when by <> offer.to_player ->
      Error "Wait for the other player to answer."
  | Some offer -> (
      (* shortcut: Pay still uses the owner stored when the rent came due, even
         if this trade moves that deed first. Recompute rent when bankruptcy
         lands. *)
      match propose_trade offer { g with pending_trade = None } with
      | Error msg -> Error msg
      | Ok _ ->
          let g =
            add_cash offer.from_player (-offer.offer_cash) g
            |> add_cash offer.to_player offer.offer_cash
            |> add_cash offer.to_player (-offer.request_cash)
            |> add_cash offer.from_player offer.request_cash
          in
          let owners =
            g.owners
            |> give_deeds offer.to_player offer.offer_squares
            |> give_deeds offer.from_player offer.request_squares
          in
          let msg =
            Printf.sprintf "%s accepted %s's trade."
              (name_of g offer.to_player)
              (name_of g offer.from_player)
          in
          Ok (note msg { g with owners; pending_trade = None }))

let decline_trade ~by g =
  match g.pending_trade with
  | None -> Error "There's no trade to answer."
  | Some offer when by <> offer.to_player && by <> offer.from_player ->
      Error "This trade isn't yours."
  | Some offer ->
      let verb = if by = offer.from_player then "cancelled" else "declined" in
      let msg = Printf.sprintf "%s %s the trade." (name_of g by) verb in
      Ok (note msg { g with pending_trade = None })
