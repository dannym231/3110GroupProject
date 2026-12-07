type card_deck =
  | Chance
  | Community

type player = {
  id : string;
  name : string;
  cash : int;
  position : int;
  bankrupt : bool;
  in_jail : bool;
  jail_turns : int;
}

type due = {
  amount : int;
  payee : string option;
  reason : string;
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
  | Awaiting_card of {
      deck : card_deck;
      card : Deck.card;
    }
  | Awaiting_dues of due
  | Awaiting_jail
  | Game_over of string

type held = {
  owner : string;
  deck : card_deck;
  card : Deck.card;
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
  houses : (int * int) list;  (** square -> 0-4 houses, or 5 for a hotel *)
  mortgaged : int list;
  held : held list;
  chance : Deck.t option;
  community : Deck.t option;
  dues : due list;  (** payments waiting behind the current one *)
  doubles_streak : int;
  doubles_pending : bool;
  log : string list;  (** newest first *)
  last_dice : (int * int) option;
  pending_trade : trade_offer option;
}

let starting_cash = 1500
let go_salary = 200
let jail_fine = 50
let max_jail_turns = 3

let prepare_decks decks seed =
  match (decks, seed) with
  | None, _ -> (None, None)
  | Some (chance, community), None -> (Some chance, Some community)
  | Some (chance, community), Some seed ->
      ( Some (Deck.shuffle ~seed chance),
        Some (Deck.shuffle ~seed:(seed + 1) community) )

let create ?decks ?seed board ids =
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
  let chance, community = prepare_decks decks seed in
  {
    board;
    players;
    current = 0;
    turn = 1;
    phase = Awaiting_roll;
    owners = [];
    houses = [];
    mortgaged = [];
    held = [];
    chance;
    community;
    dues = [];
    doubles_streak = 0;
    doubles_pending = false;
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
let houses_at g i = Option.value (List.assoc_opt i g.houses) ~default:0
let is_mortgaged g i = List.mem i g.mortgaged

let held_cards g id =
  List.filter_map
    (fun h -> if h.owner = id then Some (h.deck, h.card.text) else None)
    g.held

let winner g =
  match g.phase with
  | Game_over id -> Some id
  | _ -> None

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
let indices g = List.init (Board.size g.board) (fun i -> i)

let player_index g id =
  let rec go i = function
    | [] -> 0
    | p :: _ when p.id = id -> i
    | _ :: rest -> go (i + 1) rest
  in
  go 0 g.players

let lookup g id = List.find_opt (fun p -> p.id = id) g.players

let group_of g i =
  match (Board.square g.board i).kind with
  | Property { group; _ } -> Some group
  | _ -> None

let group_squares g i =
  match group_of g i with
  | None -> [ i ]
  | Some group -> Board.group_members g.board group

let set_houses g i n =
  let houses = List.remove_assoc i g.houses in
  { g with houses = (if n = 0 then houses else (i, n) :: houses) }

let rent_of g i =
  if is_mortgaged g i then 0
  else
    let dice_total =
      match g.last_dice with
      | Some (a, b) -> a + b
      | None -> 0
    in
    Board.rent g.board ~owner_of:(owner g) ~houses_of:(houses_at g) ~dice_total i

let can_raise g id =
  List.exists (fun (i, n) -> n > 0 && owner g i = Some id) g.houses
  || List.exists
       (fun (i, o) -> o = id && not (is_mortgaged g i))
       g.owners

let houses_clear g i =
  List.for_all (fun j -> houses_at g j = 0) (group_squares g i)

let jail_square g =
  let rec go i =
    if i >= Board.size g.board then None
    else
      match (Board.square g.board i).kind with
      | Jail -> Some i
      | _ -> go (i + 1)
  in
  go 0

let return_card g which card =
  let put = function
    | None -> None
    | Some deck -> Some (Deck.return_card card deck)
  in
  match which with
  | Chance -> { g with chance = put g.chance }
  | Community -> { g with community = put g.community }

let release_cards g id =
  let mine, rest = List.partition (fun h -> h.owner = id) g.held in
  List.fold_left
    (fun g h -> return_card g h.deck h.card)
    { g with held = rest } mine

let others g =
  let n = List.length g.players in
  List.init (n - 1) (fun k -> List.nth g.players ((g.current + 1 + k) mod n))
  |> List.filter (fun p -> not p.bankrupt)

let over g =
  match g.phase with
  | Game_over _ -> Error "The game is over."
  | _ -> Ok ()

let rec win g id =
  note
    (name_of g id ^ " wins.")
    {
      g with
      phase = Game_over id;
      current = player_index g id;
      doubles_pending = false;
      doubles_streak = 0;
      dues = [];
    }

and end_turn g =
  let n = List.length g.players in
  let rec next i left =
    if left = 0 then g
    else
      let i = (i + 1) mod n in
      let p = List.nth g.players i in
      if p.bankrupt then next i (left - 1)
      else
        let phase = if p.in_jail then Awaiting_jail else Awaiting_roll in
        let g =
          {
            g with
            current = i;
            turn = g.turn + 1;
            phase;
            doubles_streak = 0;
            doubles_pending = false;
          }
        in
        note ((if p.in_jail then p.name ^ " is in jail." else p.name ^ " to roll.")) g
  in
  match List.filter (fun p -> not p.bankrupt) g.players with
  | [ p ] -> win g p.id
  | _ -> next g.current n

and finish g =
  match g.phase with
  | Game_over _ -> g
  | _ -> (
      match List.filter (fun p -> not p.bankrupt) g.players with
      | [ p ] -> win g p.id
      | _
        when g.doubles_pending && not (current g).bankrupt
             && not (current g).in_jail ->
          note
            ((current g).name ^ " rolled doubles and rolls again.")
            { g with phase = Awaiting_roll; doubles_pending = false }
      | _ -> end_turn g)

and eliminate g ~debtor ~creditor ~reason =
  let p = List.find (fun p -> p.id = debtor) g.players in
  let g =
    update_player debtor
      (fun p ->
        { p with cash = 0; bankrupt = true; in_jail = false; jail_turns = 0 })
      g
  in
  let g =
    match creditor with
    | None -> g
    | Some id -> add_cash id p.cash g
  in
  let owned i = owner g i = Some debtor in
  let houses = List.filter (fun (i, _) -> not (owned i)) g.houses in
  let owners, mortgaged =
    match creditor with
    | None ->
        ( List.filter (fun (i, o) -> o <> debtor) g.owners,
          List.filter (fun i -> not (owned i)) g.mortgaged )
    | Some id ->
        ( List.map (fun (i, o) -> if o = debtor then (i, id) else (i, o)) g.owners,
          g.mortgaged )
  in
  let pending_trade =
    match g.pending_trade with
    | Some offer
      when offer.from_player = debtor || offer.to_player = debtor ->
        None
    | other -> other
  in
  let g =
    release_cards
      {
        g with
        houses;
        owners;
        mortgaged;
        pending_trade;
        dues = [];
        doubles_pending = false;
      }
      debtor
  in
  let g = note (Printf.sprintf "%s is bankrupt: %s" p.name reason) g in
  match List.filter (fun q -> not q.bankrupt) g.players with
  | [ winner ] -> win g winner.id
  | _ when (current g).id = debtor -> end_turn g
  | _ -> g

and send_to_jail g =
  let g = { g with doubles_pending = false; doubles_streak = 0 } in
  let p = current g in
  match jail_square g with
  | None -> finish (note (p.name ^ " had nowhere to go to jail.") g)
  | Some j ->
      let g =
        update_player p.id
          (fun p -> { p with position = j; in_jail = true; jail_turns = 0 })
          g
      in
      end_turn (note (p.name ^ " went to jail.") g)

and pass_go g id =
  add_cash id go_salary g
  |> note (Printf.sprintf "%s collected $%d for passing Go." (name_of g id) go_salary)

and place g id position ~passed_go =
  let g = update_player id (fun p -> { p with position }) g in
  if passed_go then pass_go g id else g

and continue g =
  match g.dues with
  | next :: rest -> { g with phase = Awaiting_dues next; dues = rest }
  | [] -> finish g

and demand g due =
  let p = current g in
  if due.amount <= 0 then continue (note (p.name ^ " owed nothing.") g)
  else if p.cash >= due.amount then
    let g = add_cash p.id (-due.amount) g in
    let g =
      match due.payee with
      | None -> g
      | Some id -> add_cash id due.amount g
    in
    let msg =
      match due.payee with
      | None -> Printf.sprintf "%s paid $%d." p.name due.amount
      | Some id ->
          Printf.sprintf "%s paid %s $%d." p.name (name_of g id) due.amount
    in
    continue (note msg g)
  else if can_raise g p.id then { g with phase = Awaiting_dues due }
  else eliminate g ~debtor:p.id ~creditor:due.payee ~reason:due.reason

and resolve_landing g =
  let p = current g in
  let i = p.position in
  let sq = Board.square g.board i in
  match sq.kind with
  | Go_to_jail -> send_to_jail g
  | Tax { amount } ->
      note
        (Printf.sprintf "%s owes $%d tax for %s." p.name amount sq.name)
        { g with phase = Awaiting_tax { square = i; amount } }
  | Chance -> draw_card g Chance
  | Community_chest -> draw_card g Community
  | _ -> (
      match Board.price sq with
      | Some _ -> (
          match owner g i with
          | None -> { g with phase = Awaiting_buy i }
          | Some o when o = p.id ->
              finish (note (p.name ^ " owns " ^ sq.name ^ " already.") g)
          | Some o ->
              let amount = rent_of g i in
              if amount = 0 then
                finish
                  (note
                     (Printf.sprintf "%s landed on mortgaged %s." p.name sq.name)
                     g)
              else
                note
                  (Printf.sprintf "%s owes %s $%d rent." p.name (name_of g o)
                     amount)
                  { g with phase = Awaiting_rent { square = i; owner = o; amount } }
          )
      | None -> finish g)

and draw_card g which =
  let deck =
    match which with
    | Chance -> g.chance
    | Community -> g.community
  in
  let p = current g in
  match deck with
  | None -> finish (note (p.name ^ " found no cards.") g)
  | Some deck when Deck.size deck = 0 ->
      finish (note (p.name ^ " found no cards.") g)
  | Some deck ->
      let card, deck = Deck.draw deck in
      let g =
        match which with
        | Chance -> { g with chance = Some deck }
        | Community -> { g with community = Some deck }
      in
      note
        (p.name ^ " drew a card.")
        { g with phase = Awaiting_card { deck = which; card } }

and move_steps g steps ~doubles =
  let p = current g in
  let size = Board.size g.board in
  let raw = p.position + steps in
  let position = raw mod size in
  let g = update_player p.id (fun q -> { q with position }) g in
  let g =
    note (Printf.sprintf "%s landed on %s." p.name (square_name g position)) g
  in
  let g = if raw >= size then pass_go g p.id else g in
  let g = if doubles then { g with doubles_pending = true } else g in
  resolve_landing g

and find_ahead g ~from pred =
  let size = Board.size g.board in
  let rec go n =
    if n > size then None
    else
      let i = (from + n) mod size in
      if pred i then Some i else go (n + 1)
  in
  go 1

and apply_card ~dice g which card =
  let p = current g in
  match card.Deck.action with
  | Collect amount ->
      continue
        (note
           (Printf.sprintf "%s collected $%d." p.name amount)
           (add_cash p.id amount g))
  | Pay amount -> demand g { amount; payee = None; reason = "a card" }
  | Get_out_of_jail_free ->
      finish
        (note
           (p.name ^ " kept a Get Out of Jail Free card.")
           { g with held = { owner = p.id; deck = which; card } :: g.held })
  | Go_to_jail -> send_to_jail g
  | Move_to target ->
      let passed_go = target < p.position in
      let g =
        place g p.id target ~passed_go
        |> note (Printf.sprintf "%s moved to %s." p.name (square_name g target))
      in
      resolve_landing g
  | Move_by delta ->
      let size = Board.size g.board in
      let raw = p.position + delta in
      let position = (raw mod size) + if raw < 0 then size else 0 in
      let position = position mod size in
      let passed_go = delta > 0 && raw >= size in
      let g =
        place g p.id position ~passed_go
        |> note (Printf.sprintf "%s moved to %s." p.name (square_name g position))
      in
      resolve_landing g
  | Nearest target -> (
      let pred i =
        match ((Board.square g.board i).kind, target) with
        | Railroad _, Deck.Nearest_railroad -> true
        | Utility _, Deck.Nearest_utility -> true
        | _ -> false
      in
      match find_ahead g ~from:p.position pred with
      | None -> finish (note (p.name ^ " found nothing ahead.") g)
      | Some i -> (
          let g =
            place g p.id i ~passed_go:(i < p.position)
            |> note (Printf.sprintf "%s moved to %s." p.name (square_name g i))
          in
          match owner g i with
          | Some o when o = (current g).id ->
              finish (note ((current g).name ^ " already owns it.") g)
          | None -> resolve_landing g
          | Some o ->
              let amount, g =
                match target with
                | Deck.Nearest_railroad -> (rent_of g i * 2, g)
                | Deck.Nearest_utility ->
                    let d1, d2 = dice () in
                    let g = { g with last_dice = Some (d1, d2) } in
                    (10 * (d1 + d2), g)
              in
              if amount <= 0 then finish g
              else
                demand
                  (note
                     (Printf.sprintf "%s owes %s $%d." (current g).name
                        (name_of g o) amount)
                     g)
                  { amount; payee = Some o; reason = "rent" }))
  | Repairs { per_house; per_hotel } ->
      let amount =
        List.fold_left
          (fun sum i ->
            if owner g i <> Some p.id then sum
            else
              let n = houses_at g i in
              if n >= 5 then sum + per_hotel else sum + (n * per_house))
          0 (indices g)
      in
      demand g { amount; payee = None; reason = "repairs" }
  | Pay_each amount -> pay_each g amount (others g)
  | Collect_from_each amount -> collect_from g amount (others g)

and pay_each g amount = function
  | [] -> finish g
  | p :: rest ->
      let me = current g in
      if me.cash >= amount then
        let g =
          add_cash me.id (-amount) g
          |> add_cash p.id amount
          |> note
               (Printf.sprintf "%s paid %s $%d." me.name p.name amount)
        in
        pay_each g amount rest
      else if can_raise g me.id then
        {
          g with
          phase = Awaiting_dues { amount; payee = Some p.id; reason = "a card" };
          dues =
            List.map
              (fun q -> { amount; payee = Some q.id; reason = "a card" })
              rest;
        }
      else eliminate g ~debtor:me.id ~creditor:(Some p.id) ~reason:"a card"

and collect_from g amount = function
  | [] -> finish g
  | _ when (match g.phase with Game_over _ -> true | _ -> false) -> g
  | p :: rest when p.bankrupt -> collect_from g amount rest
  | p :: rest ->
      (* Other players cannot mortgage during this turn. *)
      if p.cash >= amount then
        let g =
          add_cash p.id (-amount) g
          |> add_cash (current g).id amount
          |> note
               (Printf.sprintf "%s paid %s $%d." p.name (current g).name amount)
        in
        collect_from g amount rest
      else
        let g =
          eliminate g ~debtor:p.id
            ~creditor:(Some (current g).id)
            ~reason:"a card"
        in
        collect_from g amount rest

let jail_roll (d1, d2) g =
  let p = current g in
  let g =
    note
      (Printf.sprintf "%s rolled %d + %d." p.name d1 d2)
      { g with last_dice = Some (d1, d2) }
  in
  if d1 = d2 then
    let g =
      update_player p.id (fun p -> { p with in_jail = false; jail_turns = 0 }) g
    in
    move_steps
      { g with doubles_pending = false; doubles_streak = 0 }
      (d1 + d2) ~doubles:false
  else
    let turns = p.jail_turns + 1 in
    let g = update_player p.id (fun p -> { p with jail_turns = turns }) g in
    if turns < max_jail_turns then
      end_turn (note (p.name ^ " is still in jail.") g)
    else if p.cash < jail_fine then
      eliminate g ~debtor:p.id ~creditor:None ~reason:"the jail fine"
    else
      let g = add_cash p.id (-jail_fine) g in
      let g =
        update_player p.id (fun p -> { p with in_jail = false; jail_turns = 0 }) g
      in
      move_steps
        (note (Printf.sprintf "%s paid the $%d fine." p.name jail_fine) g)
        (d1 + d2) ~doubles:false

let free_roll (d1, d2) g =
  let p = current g in
  let streak = g.doubles_streak in
  let g =
    note
      (Printf.sprintf "%s rolled %d + %d." p.name d1 d2)
      { g with last_dice = Some (d1, d2) }
  in
  if d1 = d2 && streak >= 2 then
    send_to_jail (note (p.name ^ " rolled doubles a third time.") g)
  else
    move_steps
      { g with doubles_streak = (if d1 = d2 then streak + 1 else 0) }
      (d1 + d2) ~doubles:(d1 = d2)

let roll (d1, d2) g =
  if d1 < 1 || d1 > 6 || d2 < 1 || d2 > 6 then
    Error "Dice must be between 1 and 6."
  else
    match g.phase with
    | Game_over _ -> Error "The game is over."
    | Awaiting_jail -> Ok (jail_roll (d1, d2) g)
    | Awaiting_roll -> Ok (free_roll (d1, d2) g)
    | _ -> Error "You can't roll right now."

let buy g =
  match g.phase with
  | Game_over _ -> Error "The game is over."
  | Awaiting_buy i -> (
      let p = current g in
      let sq = Board.square g.board i in
      match Board.price sq with
      | None -> Error "There's nothing to buy right now."
      | Some price when p.cash < price ->
          Error (Printf.sprintf "%s can't afford %s." p.name sq.name)
      | Some price ->
          let g = add_cash p.id (-price) g in
          let g = { g with owners = (i, p.id) :: List.remove_assoc i g.owners } in
          Ok
            (finish
               (note
                  (Printf.sprintf "%s bought %s for $%d." p.name sq.name price)
                  g)))
  | _ -> Error "There's nothing to buy right now."

let pass g =
  match g.phase with
  | Game_over _ -> Error "The game is over."
  | Awaiting_buy i ->
      Ok
        (finish
           (note ((current g).name ^ " passed on " ^ square_name g i ^ ".") g))
  | _ -> Error "There's nothing to pass on right now."

let bill g =
  match g.phase with
  | Awaiting_rent { square; _ } -> (
      match owner g square with
      | Some o when o <> (current g).id ->
          let amount = rent_of g square in
          if amount <= 0 then `Clear
          else `Due { amount; payee = Some o; reason = "rent" }
      | _ -> `Clear)
  | Awaiting_tax { amount; _ } -> `Due { amount; payee = None; reason = "tax" }
  | Awaiting_dues due -> `Due due
  | _ -> `None

let pay g =
  match bill g with
  | `None -> (
      match g.phase with
      | Game_over _ -> Error "The game is over."
      | _ -> Error "There's nothing to pay right now.")
  | `Clear -> Ok (finish (note "The debt was cleared." g))
  | `Due due ->
      let p = current g in
      if p.cash < due.amount && can_raise g p.id then
        Error "Raise cash by selling a house or mortgaging a deed."
      else Ok (demand g due)

let ack_card ~dice g =
  match g.phase with
  | Game_over _ -> Error "The game is over."
  | Awaiting_card { deck; card } -> Ok (apply_card ~dice g deck card)
  | _ -> Error "There's no card to acknowledge."

let leave_jail g =
  let p = current g in
  let g =
    update_player p.id (fun p -> { p with in_jail = false; jail_turns = 0 }) g
  in
  { g with phase = Awaiting_roll; doubles_streak = 0; doubles_pending = false }

let pay_fine g =
  match g.phase with
  | Game_over _ -> Error "The game is over."
  | Awaiting_jail ->
      let p = current g in
      if p.cash < jail_fine then Error "You can't afford the fine."
      else
        Ok
          (note
             (Printf.sprintf "%s paid the $%d fine." p.name jail_fine)
             (leave_jail (add_cash p.id (-jail_fine) g)))
  | _ -> Error "You aren't in jail."

let take_card g id =
  let rec go acc = function
    | [] -> None
    | h :: rest when h.owner = id -> Some (h, List.rev_append acc rest)
    | h :: rest -> go (h :: acc) rest
  in
  go [] g.held

let use_jail_card g =
  match g.phase with
  | Game_over _ -> Error "The game is over."
  | Awaiting_jail -> (
      match take_card g (current g).id with
      | None -> Error "You don't have a Get Out of Jail Free card."
      | Some (h, held) ->
          let g = return_card { g with held } h.deck h.card in
          Ok
            (note
               ((current g).name ^ " used a Get Out of Jail Free card.")
               (leave_jail g)))
  | _ -> Error "You aren't in jail."

let owns_all g id squares =
  List.for_all (fun j -> owner g j = Some id) squares

let builds g =
  let id = (current g).id in
  List.filter_map
    (fun (i, o) ->
      if o <> id then None
      else
        match (group_of g i, Board.house_cost (Board.square g.board i)) with
        | _, None | None, _ -> None
        | Some _, Some cost ->
            let members = group_squares g i in
            if (not (owns_all g id members)) || List.exists (is_mortgaged g) members
            then None
            else
              let min_h =
                List.fold_left min 5 (List.map (houses_at g) members)
              in
              let h = houses_at g i in
              if h = min_h && h < 5 then Some (i, cost) else None)
    g.owners

let sales g =
  let id = (current g).id in
  List.filter_map
    (fun (i, o) ->
      if o <> id then None
      else
        match Board.house_cost (Board.square g.board i) with
        | None -> None
        | Some cost ->
            let members = group_squares g i in
            let max_h =
              List.fold_left max 0 (List.map (houses_at g) members)
            in
            let h = houses_at g i in
            if h > 0 && h = max_h then Some (i, cost / 2) else None)
    g.owners

let mortgages g =
  let id = (current g).id in
  List.filter_map
    (fun (i, o) ->
      if o <> id || is_mortgaged g i || not (houses_clear g i) then None
      else
        match Board.price (Board.square g.board i) with
        | None -> None
        | Some price -> Some (i, price / 2))
    g.owners

let unmortgages g =
  let id = (current g).id in
  List.filter_map
    (fun i ->
      match (owner g i, Board.price (Board.square g.board i)) with
      | Some o, Some price when o = id ->
          let value = price / 2 in
          Some (i, value + (value / 10))
      | _ -> None)
    g.mortgaged

type choice =
  | Build of int * int
  | Sell of int * int
  | Mortgage of int * int
  | Unmortgage of int * int

let choices g =
  match g.phase with
  | Game_over _ -> []
  | _ ->
      List.map (fun (i, n) -> Sell (i, n)) (sales g)
      @ List.map (fun (i, n) -> Mortgage (i, n)) (mortgages g)
      @ List.map (fun (i, n) -> Unmortgage (i, n)) (unmortgages g)
      @ List.map (fun (i, n) -> Build (i, n)) (builds g)

let afford g cost = (current g).cash >= cost

let build i g =
  match g.phase with
  | Game_over _ -> Error "The game is over."
  | _ -> (
      match List.find_opt (fun (j, _) -> j = i) (builds g) with
      | None -> Error "You can't build there."
      | Some (_, cost) when not (afford g cost) -> Error "You can't afford that."
      | Some (_, cost) ->
          let p = current g in
          Ok
            (note
               (Printf.sprintf "%s built on %s for $%d." p.name (square_name g i)
                  cost)
               (set_houses (add_cash p.id (-cost) g) i (houses_at g i + 1))))

let sell i g =
  match g.phase with
  | Game_over _ -> Error "The game is over."
  | _ -> (
      match List.find_opt (fun (j, _) -> j = i) (sales g) with
      | None -> Error "You can't sell a house there."
      | Some (_, refund) ->
          let p = current g in
          Ok
            (note
               (Printf.sprintf "%s sold a house on %s for $%d." p.name
                  (square_name g i) refund)
               (set_houses (add_cash p.id refund g) i (houses_at g i - 1))))

let mortgage i g =
  match g.phase with
  | Game_over _ -> Error "The game is over."
  | _ -> (
      match List.find_opt (fun (j, _) -> j = i) (mortgages g) with
      | None -> Error "You can't mortgage that."
      | Some (_, value) ->
          let p = current g in
          Ok
            (note
               (Printf.sprintf "%s mortgaged %s for $%d." p.name (square_name g i)
                  value)
               (add_cash p.id value { g with mortgaged = i :: g.mortgaged })))

let unmortgage i g =
  match g.phase with
  | Game_over _ -> Error "The game is over."
  | _ -> (
      match List.find_opt (fun (j, _) -> j = i) (unmortgages g) with
      | None -> Error "That isn't mortgaged."
      | Some (_, cost) when not (afford g cost) ->
          Error "You can't afford to unmortgage that."
      | Some (_, cost) ->
          let p = current g in
          Ok
            (note
               (Printf.sprintf "%s unmortgaged %s for $%d." p.name
                  (square_name g i) cost)
               (add_cash p.id (-cost)
                  { g with mortgaged = List.filter (( <> ) i) g.mortgaged })))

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

let developed g squares = List.exists (fun i -> not (houses_clear g i)) squares

let propose_trade offer g =
  match g.phase with
  | Game_over _ -> Error "The game is over."
  | _ -> (
      match g.pending_trade with
      | Some _ -> Error "A trade is already on the table."
      | None -> (
          match (lookup g offer.from_player, lookup g offer.to_player) with
          | None, _ | _, None -> Error "That player is not in the game."
          | Some from_p, _ when from_p.bankrupt ->
              Error "That player is bankrupt."
          | _, Some to_p when to_p.bankrupt -> Error "That player is bankrupt."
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
                  (Printf.sprintf "%s can't offer $%d." from_p.name
                     offer.offer_cash)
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
                | Ok (), Ok ()
                  when developed g
                         (offer.offer_squares @ offer.request_squares) ->
                    Error "Sell the houses before trading."
                | Ok (), Ok () ->
                    let msg =
                      Printf.sprintf "%s offers %s $%d and %s for $%d and %s."
                        from_p.name to_p.name offer.offer_cash
                        (list_names g offer.offer_squares)
                        offer.request_cash
                        (list_names g offer.request_squares)
                    in
                    Ok (note msg { g with pending_trade = Some offer }))))

let give_deeds id squares owners =
  List.fold_left
    (fun owners i -> (i, id) :: List.remove_assoc i owners)
    owners squares

let refresh_rent g =
  match g.phase with
  | Awaiting_rent { square; _ } -> (
      match owner g square with
      | Some o when o <> (current g).id ->
          let amount = rent_of g square in
          if amount = 0 then finish (note "No rent is due." g)
          else { g with phase = Awaiting_rent { square; owner = o; amount } }
      | _ -> finish (note "The rent is no longer owed." g))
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
          Ok (refresh_rent (note msg { g with owners; pending_trade = None })))

let decline_trade ~by g =
  match g.pending_trade with
  | None -> Error "There's no trade to answer."
  | Some offer when by <> offer.to_player && by <> offer.from_player ->
      Error "This trade isn't yours."
  | Some offer ->
      let verb = if by = offer.from_player then "cancelled" else "declined" in
      let msg = Printf.sprintf "%s %s the trade." (name_of g by) verb in
      Ok (note msg { g with pending_trade = None })
