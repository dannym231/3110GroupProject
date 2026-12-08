let item key label command = { View_state.key; label; command }
let quit = item 'q' "Quit" View_state.Quit

let group_of (sq : Board.square) =
  match sq.kind with
  | Property { group; _ } -> (
      match group with
      | "brown" -> View_state.Brown
      | "light_blue" -> View_state.Light_blue
      | "pink" -> View_state.Pink
      | "orange" -> View_state.Orange
      | "red" -> View_state.Red
      | "yellow" -> View_state.Yellow
      | "green" -> View_state.Green
      | "dark_blue" -> View_state.Dark_blue
      | _ -> View_state.None)
  | Railroad _ -> View_state.Railroad
  | Utility _ -> View_state.Utility
  | _ -> View_state.None

let base_rent (sq : Board.square) =
  match sq.kind with
  | Property { rent; _ } -> Some rent
  | Railroad _ -> Some 25
  | _ -> None

let dice_total g =
  match Game.last_dice g with
  | Some (a, b) -> a + b
  | None -> 0

let offered_rent g i =
  let buyer = (Game.current g).id in
  let owner_of j = if j = i then Some buyer else Game.owner g j in
  Board.rent (Game.board g) ~owner_of ~houses_of:(Game.houses_at g)
    ~dice_total:(dice_total g) i

let square_view g i =
  let sq = Board.square (Game.board g) i in
  let buildings = Game.houses_at g i in
  {
    View_state.index = i;
    name = sq.name;
    group = group_of sq;
    price = Board.price sq;
    rent = base_rent sq;
    owner = Game.owner g i;
    houses = (if buildings >= 5 then 0 else buildings);
    hotel = buildings >= 5;
    mortgaged = Game.is_mortgaged g i;
  }

let player_view g (p : Game.player) =
  {
    View_state.id = p.id;
    name = p.name;
    token = "";
    cash = p.cash;
    position = p.position;
    in_jail = p.in_jail;
    bankrupt = p.bankrupt;
    cards =
      List.map
        (fun (deck, body) ->
          {
            View_state.deck =
              (match deck with
              | Game.Chance -> View_state.Chance
              | Game.Community -> View_state.Community);
            title = "Get Out of Jail Free";
            body;
          })
        (Game.held_cards g p.id);
  }

let square_name g i = (Board.square (Game.board g) i).name

let can_afford g = function
  | Game.Build (_, cost) | Game.Unmortgage (_, cost) ->
      (Game.current g).cash >= cost
  | Game.Sell _ | Game.Mortgage _ -> true

let property_menu g =
  let label_of = function
    | Game.Sell (i, refund) ->
        ( Printf.sprintf "Sell %s ($%d)" (square_name g i) refund,
          View_state.Sell i )
    | Game.Mortgage (i, value) ->
        ( Printf.sprintf "Mortgage %s ($%d)" (square_name g i) value,
          View_state.Mortgage i )
    | Game.Unmortgage (i, cost) ->
        ( Printf.sprintf "Unmortgage %s ($%d)" (square_name g i) cost,
          View_state.Unmortgage i )
    | Game.Build (i, cost) ->
        ( Printf.sprintf "Build %s ($%d)" (square_name g i) cost,
          View_state.Build i )
  in
  List.mapi
    (fun i choice ->
      let key = Char.chr (Char.code '1' + (i mod 9)) in
      let label, command = label_of choice in
      item key label command)
    (List.filter (can_afford g) (Game.choices g))

let payment ~kind ~payer ~amount ~payee ~square menu =
  ( View_state.Payment { kind; payer; amount; payee; square },
    (item 'y' "Pay" View_state.Pay :: menu) @ [ quit ] )

let screen_and_menu g =
  let extra = property_menu g in
  let id = (Game.current g).id in
  match Game.phase g with
  | Awaiting_roll ->
      (View_state.Overview, (item 'r' "Roll" View_state.Roll :: extra) @ [ quit ])
  | Awaiting_buy i ->
      let price =
        Option.value (Board.price (Board.square (Game.board g) i)) ~default:0
      in
      ( View_state.Buy_or_pass { square = i; price; rent = offered_rent g i },
        [ item 'b' "Buy" View_state.Buy; item 'p' "Pass" View_state.Pass ]
        @ extra @ [ quit ] )
  | Awaiting_rent { square; owner; amount } ->
      payment ~kind:Rent ~payer:id ~amount ~payee:(Some owner)
        ~square:(Some square) extra
  | Awaiting_tax { square; amount } ->
      payment ~kind:Tax ~payer:id ~amount ~payee:None ~square:(Some square) extra
  | Awaiting_dues { amount; payee; _ } ->
      payment
        ~kind:(match payee with None -> Tax | Some _ -> Rent)
        ~payer:id ~amount ~payee ~square:None extra
  | Awaiting_card { deck; card } ->
      ( View_state.Card
          {
            deck =
              (match deck with
              | Game.Chance -> View_state.Chance
              | Game.Community -> View_state.Community);
            body = card.text;
          },
        (item 'k' "Acknowledge" View_state.Ack_card :: extra) @ [ quit ] )
  | Awaiting_jail ->
      let p = Game.current g in
      let use =
        if Game.held_cards g p.id = [] then []
        else [ item 'c' "Use card" View_state.Use_jail_card ]
      in
      ( View_state.Jail
          {
            player = p.id;
            turns_left = Game.max_jail_turns - p.jail_turns;
            fine = Game.jail_fine;
            has_card = use <> [];
          },
        [ item 'p' "Pay $50" View_state.Pay_jail ]
        @ use
        @ [ item 'r' "Roll for doubles" View_state.Roll_doubles ]
        @ extra @ [ quit ] )
  | Game_over id -> (View_state.Winner { player = id }, [ quit ])

let snapshot g =
  let screen, menu = screen_and_menu g in
  {
    View_state.squares = List.init (Board.size (Game.board g)) (square_view g);
    players = List.map (player_view g) (Game.players g);
    current = (Game.current g).id;
    turn = Game.turn g;
    screen;
    menu;
    log = Game.log g;
    last_dice =
      Option.map
        (fun (die1, die2) -> { View_state.die1; die2 })
        (Game.last_dice g);
    chat = [];
    pending_trade =
      Option.map
        (fun (t : Game.trade_offer) ->
          {
            View_state.offer =
              {
                player = t.from_player;
                cash = t.offer_cash;
                squares = t.offer_squares;
              };
            request =
              {
                player = t.to_player;
                cash = t.request_cash;
                squares = t.request_squares;
              };
          })
        (Game.pending_trade g);
  }

let turn_command ~roll cmd g =
  match cmd with
  | View_state.Roll ->
      let dice =
        match Game.phase g with
        | Awaiting_roll | Awaiting_jail -> roll ()
        | _ -> (1, 1)
      in
      Game.roll dice g
  | Roll_doubles -> (
      match Game.phase g with
      | Awaiting_jail -> Game.roll (roll ()) g
      | _ -> Error "You can't roll right now.")
  | Buy -> Game.buy g
  | Pass -> Game.pass g
  | Pay -> (
      match Game.phase g with
      | Awaiting_jail -> Game.pay_fine g
      | _ -> Game.pay g)
  | Ack_card -> Game.ack_card ~dice:roll g
  | Pay_jail -> Game.pay_fine g
  | Use_jail_card -> Game.use_jail_card g
  | Build i -> Game.build i g
  | Sell i -> Game.sell i g
  | Mortgage i -> Game.mortgage i g
  | Unmortgage i -> Game.unmortgage i g
  | _ -> Error "That action is not part of this game yet."

let turn_action = function
  | View_state.Roll | Buy | Pass | Pay | Ack_card | Pay_jail | Use_jail_card
  | Roll_doubles | Build _ | Sell _ | Mortgage _ | Unmortgage _ ->
      true
  | _ -> false

let try_apply_as ~actor ~roll cmd g =
  match cmd with
  | View_state.Propose_trade
      { to_player; offer_cash; offer_squares; request_cash; request_squares } ->
      Game.propose_trade
        {
          from_player = actor;
          to_player;
          offer_cash;
          offer_squares;
          request_cash;
          request_squares;
        }
        g
  | View_state.Accept_trade -> Game.accept_trade ~by:actor g
  | View_state.Decline_trade | View_state.Cancel_trade ->
      Game.decline_trade ~by:actor g
  | cmd when turn_action cmd ->
      if actor <> (Game.current g).id then Error "Wait for your turn."
      else turn_command ~roll cmd g
  | _ -> Error "That action is not part of this game yet."

let try_apply ~roll cmd g = try_apply_as ~actor:(Game.current g).id ~roll cmd g

let apply ~roll cmd g =
  match cmd with
  | View_state.Quit | Next | Prev | Send_chat _ -> g
  | _ -> (
      match try_apply ~roll cmd g with
      | Ok g -> g
      | Error msg -> Game.note msg g)
