type player = {
  id : string;
  name : string;
  cash : int;
  position : int;
  bankrupt : bool;
  in_jail : bool;
  jail_turns : int;
}

type phase =
  | Awaiting_roll
  | Awaiting_buy of int
  | Awaiting_rent of {
      square : int;
      owner : string;
      amount : int;
    }
  | Awaiting_tax of {
      square : int;
      amount : int;
    }
  | Awaiting_jail
  | Game_over of string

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
  doubles : int;  (** doubles rolled in a row this turn *)
}

let starting_cash = 1500
let go_salary = 200
let jail_fine = 50
let max_jail_turns = 3

let create board ids =
  if List.length ids < 2 then invalid_arg "Game.create: need two players";
  let unique = List.sort_uniq compare (List.map fst ids) in
  if List.length unique <> List.length ids then
    invalid_arg "Game.create: duplicate player id";
  let players =
    List.map
      (fun (id, name) ->
        {
          id;
          name;
          cash = starting_cash;
          position = 0;
          bankrupt = false;
          in_jail = false;
          jail_turns = 0;
        })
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
    doubles = 0;
  }

let board g = g.board
let players g = g.players
let current g = List.nth g.players g.current
let turn g = g.turn
let phase g = g.phase
let owner g i = List.assoc_opt i g.owners
let last_dice g = g.last_dice
let pending_trade g = g.pending_trade

let winner g =
  match g.phase with
  | Game_over id -> Some id
  | _ -> None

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

(* The next player after [g.current] who is still in the game. Only called
   while at least two players are left, so the search always stops. *)
let next_active g =
  let n = List.length g.players in
  let rec go i =
    if (List.nth g.players i).bankrupt then go ((i + 1) mod n) else i
  in
  go ((g.current + 1) mod n)

let end_turn g =
  let g = { g with current = next_active g; turn = g.turn + 1; doubles = 0 } in
  let p = current g in
  if p.in_jail then
    note
      (Printf.sprintf "%s is in jail: roll doubles or pay $%d." p.name
         jail_fine)
      { g with phase = Awaiting_jail }
  else note (p.name ^ " to roll.") { g with phase = Awaiting_roll }

(* The current player's action is done. After doubles they roll again, unless
   the turn sent them to jail. *)
let end_action g =
  let p = current g in
  if g.doubles > 0 && not p.in_jail then
    note
      (p.name ^ " rolled doubles and rolls again.")
      { g with phase = Awaiting_roll }
  else end_turn g

let jail_square g =
  List.find_opt
    (fun i -> (Board.square g.board i).kind = Board.Jail)
    (List.init (Board.size g.board) Fun.id)

let leave_jail id =
  update_player id (fun p -> { p with in_jail = false; jail_turns = 0 })

(* Send the current player to jail and end their turn. No Go salary. *)
let send_to_jail why g =
  let p = current g in
  match jail_square g with
  | None -> end_turn (note (why ^ " This board has no jail.") g)
  | Some j ->
      let g =
        update_player p.id
          (fun p -> { p with position = j; in_jail = true; jail_turns = 0 })
          g
      in
      end_turn (note (Printf.sprintf "%s %s goes to jail." why p.name) g)

let dice_total g =
  match g.last_dice with
  | Some (a, b) -> a + b
  | None -> 0

let rent_due g i =
  Board.rent g.board ~owner_of:(owner g) ~dice_total:(dice_total g) i

let rent_phase g i owner =
  Awaiting_rent { square = i; owner; amount = rent_due g i }

let resolve_landing g =
  let p = current g in
  let i = p.position in
  let sq = Board.square g.board i in
  match (Board.price sq, sq.kind) with
  | Some _, _ -> (
      match owner g i with
      | None -> { g with phase = Awaiting_buy i }
      | Some o when o = p.id ->
          end_action (note (p.name ^ " owns " ^ sq.name ^ " already.") g)
      | Some o ->
          let msg =
            Printf.sprintf "%s owes %s $%d rent." p.name (name_of g o)
              (rent_due g i)
          in
          { (note msg g) with phase = rent_phase g i o })
  | None, Board.Tax { amount } ->
      let msg = Printf.sprintf "%s owes $%d %s." p.name amount sq.name in
      { (note msg g) with phase = Awaiting_tax { square = i; amount } }
  | None, Board.Go_to_jail ->
      send_to_jail (p.name ^ " landed on " ^ sq.name ^ ".") g
  | None, kind ->
      let g =
        match kind with
        | Board.Chance | Board.Community_chest -> note "Cards come in MS3." g
        | _ -> g
      in
      end_action g

(* Move the current player by the dice, paying Go salary on the way. *)
let move_by (d1, d2) g =
  let p = current g in
  let size = Board.size g.board in
  let raw = p.position + d1 + d2 in
  let position = raw mod size in
  let g = update_player p.id (fun p -> { p with position }) g in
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
  resolve_landing g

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
        Ok (end_action g)
  | _ -> Error "There's nothing to buy right now."

let pass g =
  match g.phase with
  | Awaiting_buy i ->
      let p = current g in
      Ok (end_action (note (p.name ^ " passed on " ^ square_name g i ^ ".") g))
  | _ -> Error "There's nothing to pass on right now."

let list_names g = function
  | [] -> "nothing"
  | ids -> String.concat ", " (List.map (square_name g) ids)

let involves id (t : trade_offer) = t.from_player = id || t.to_player = id

(* [p] owes [amount] to [creditor] (the bank if [None]) and can't cover it.
   They hand over everything they have and leave the game. *)
let go_bankrupt p ~creditor ~amount g =
  let left = max 0 p.cash in
  let deeds = List.filter (fun (_, o) -> o = p.id) g.owners |> List.map fst in
  let g =
    match creditor with
    | Some c -> add_cash c left g
    | None -> g
  in
  let owners =
    match creditor with
    | Some c -> List.map (fun (i, o) -> (i, if o = p.id then c else o)) g.owners
    | None -> List.filter (fun (_, o) -> o <> p.id) g.owners
  in
  let g =
    update_player p.id
      (fun p -> { p with cash = 0; bankrupt = true; in_jail = false })
      g
  in
  let pending_trade =
    match g.pending_trade with
    | Some t when involves p.id t -> None
    | t -> t
  in
  let to_whom =
    match creditor with
    | Some c -> name_of g c
    | None -> "the bank"
  in
  let msg =
    Printf.sprintf "%s can't pay $%d and is bankrupt. %s gets $%d and %s."
      p.name amount to_whom left (list_names g (List.rev deeds))
  in
  let g = note msg { g with owners; pending_trade } in
  match List.filter (fun q -> not q.bankrupt) g.players with
  | [ last ] -> note (last.name ^ " wins!") { g with phase = Game_over last.id }
  | _ -> end_turn g

let settle ~creditor ~amount g =
  let p = current g in
  if p.cash < amount then go_bankrupt p ~creditor ~amount g
  else
    let g = add_cash p.id (-amount) g in
    let g, msg =
      match creditor with
      | Some c ->
          ( add_cash c amount g,
            Printf.sprintf "%s paid %s $%d." p.name (name_of g c) amount )
      | None -> (g, Printf.sprintf "%s paid $%d in tax." p.name amount)
    in
    end_action (note msg g)

let pay g =
  match g.phase with
  | Awaiting_rent { owner; amount; _ } ->
      Ok (settle ~creditor:(Some owner) ~amount g)
  | Awaiting_tax { amount; _ } -> Ok (settle ~creditor:None ~amount g)
  | _ -> Error "There's nothing to pay right now."

let valid_die d = d >= 1 && d <= 6

let roll_from_jail (d1, d2) g =
  let p = current g in
  if d1 = d2 then
    let g =
      note
        (Printf.sprintf "%s rolled %d + %d, doubles, and leaves jail." p.name d1
           d2)
        (leave_jail p.id g)
    in
    (* No extra roll: doubles that free you from jail don't count. *)
    move_by (d1, d2) g
  else if p.jail_turns + 1 < max_jail_turns then
    let g =
      update_player p.id (fun p -> { p with jail_turns = p.jail_turns + 1 }) g
    in
    end_turn
      (note
         (Printf.sprintf "%s rolled %d + %d and stays in jail." p.name d1 d2)
         g)
  else if p.cash < jail_fine then
    go_bankrupt p ~creditor:None ~amount:jail_fine
      (note (p.name ^ " missed doubles a third time and owes the fine.") g)
  else
    let g =
      add_cash p.id (-jail_fine) (leave_jail p.id g)
      |> note
           (Printf.sprintf
              "%s missed doubles a third time, paid $%d, and leaves jail."
              p.name jail_fine)
    in
    move_by (d1, d2) g

let roll (d1, d2) g =
  if not (valid_die d1 && valid_die d2) then
    Error "Dice must be between 1 and 6."
  else
    let g' = { g with last_dice = Some (d1, d2) } in
    match g.phase with
    | Awaiting_roll when d1 <> d2 -> Ok (move_by (d1, d2) { g' with doubles = 0 })
    | Awaiting_roll ->
        let g' = { g' with doubles = g.doubles + 1 } in
        if g'.doubles >= 3 then
          let p = current g in
          Ok
            (send_to_jail
               (Printf.sprintf "%s rolled %d + %d, doubles three times in a row."
                  p.name d1 d2)
               g')
        else Ok (move_by (d1, d2) g')
    | Awaiting_jail -> Ok (roll_from_jail (d1, d2) g')
    | _ -> Error "You can't roll right now."

let pay_fine g =
  match g.phase with
  | Awaiting_jail ->
      let p = current g in
      if p.cash < jail_fine then
        Error (Printf.sprintf "%s can't afford the $%d fine." p.name jail_fine)
      else
        let g = add_cash p.id (-jail_fine) (leave_jail p.id g) in
        let g =
          note (Printf.sprintf "%s paid $%d to leave jail." p.name jail_fine) g
        in
        Ok { g with phase = Awaiting_roll }
  | _ -> Error "You're not in jail."

let lookup g id = List.find_opt (fun p -> p.id = id) g.players

let duplicate squares =
  let rec go = function
    | a :: b :: rest -> a = b || go (b :: rest)
    | _ -> false
  in
  go (List.sort compare squares)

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
  match (g.phase, g.pending_trade) with
  | Game_over _, _ -> Error "The game is over."
  | _, Some _ -> Error "A trade is already on the table."
  | _, None -> (
      match (lookup g offer.from_player, lookup g offer.to_player) with
      | None, _ | _, None -> Error "That player is not in the game."
      | Some p, _ when p.bankrupt -> Error (p.name ^ " is bankrupt.")
      | _, Some p when p.bankrupt -> Error (p.name ^ " is bankrupt.")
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

(* A trade can move the deed the current player owes rent on, or complete a
   color set. Recompute what is owed, and to whom, from the new owners. *)
let refresh_rent g =
  match g.phase with
  | Awaiting_rent { square; _ } -> (
      let p = current g in
      match owner g square with
      | Some o when o <> p.id -> { g with phase = rent_phase g square o }
      | _ ->
          end_action
            (note
               (Printf.sprintf "%s no longer owes rent on %s." p.name
                  (square_name g square))
               g))
  | _ -> g

let accept_trade ~by g =
  match g.pending_trade with
  | None -> Error "There's no trade to accept."
  | Some offer when by <> offer.to_player ->
      Error "Wait for the other player to answer."
  | Some offer -> (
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
          let g = note msg { g with owners; pending_trade = None } in
          Ok (refresh_rent g))

let decline_trade ~by g =
  match g.pending_trade with
  | None -> Error "There's no trade to answer."
  | Some offer when by <> offer.to_player && by <> offer.from_player ->
      Error "This trade isn't yours."
  | Some offer ->
      let verb = if by = offer.from_player then "cancelled" else "declined" in
      let msg = Printf.sprintf "%s %s the trade." (name_of g by) verb in
      Ok (note msg { g with pending_trade = None })
