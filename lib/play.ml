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
  match (Board.square (Game.board g) i).kind with
  | Property { rent; _ } -> rent
  | Railroad _ -> 25
  | Utility _ -> 4 * dice_total g
  | _ -> 0

let square_view g i =
  let sq = Board.square (Game.board g) i in
  {
    View_state.index = i;
    name = sq.name;
    group = group_of sq;
    price = Board.price sq;
    rent = base_rent sq;
    owner = Game.owner g i;
    houses = 0;
    hotel = false;
    mortgaged = false;
  }

let player_view (p : Game.player) =
  {
    View_state.id = p.id;
    name = p.name;
    token = "";
    cash = p.cash;
    position = p.position;
    in_jail = p.in_jail;
    bankrupt = p.bankrupt;
    cards = [];
  }

(* Pressing pay without enough cash declares bankruptcy, so say so. *)
let pay_item g amount =
  let label =
    if (Game.current g).cash < amount then "Declare bankruptcy" else "Pay"
  in
  item 'y' label View_state.Pay

let screen_and_menu g =
  match Game.phase g with
  | Awaiting_roll ->
      (View_state.Overview, [ item 'r' "Roll" View_state.Roll; quit ])
  | Awaiting_buy i ->
      let price =
        Option.value (Board.price (Board.square (Game.board g) i)) ~default:0
      in
      ( View_state.Buy_or_pass { square = i; price; rent = offered_rent g i },
        [ item 'b' "Buy" View_state.Buy; item 'p' "Pass" View_state.Pass; quit ]
      )
  | Awaiting_rent { square; owner; amount } ->
      ( View_state.Payment
          {
            kind = Rent;
            payer = (Game.current g).id;
            amount;
            payee = Some owner;
            square = Some square;
          },
        [ pay_item g amount; quit ] )
  | Awaiting_tax { square; amount } ->
      ( View_state.Payment
          {
            kind = Tax;
            payer = (Game.current g).id;
            amount;
            payee = None;
            square = Some square;
          },
        [ pay_item g amount; quit ] )
  | Awaiting_jail ->
      let p = Game.current g in
      let pay =
        if p.cash >= Game.jail_fine then
          [
            item 'p'
              (Printf.sprintf "Pay $%d" Game.jail_fine)
              View_state.Pay_jail;
          ]
        else []
      in
      ( View_state.Jail
          {
            player = p.id;
            turns_left = Game.max_jail_turns - p.jail_turns;
            fine = Game.jail_fine;
            has_card = false;
          },
        pay @ [ item 'r' "Roll for doubles" View_state.Roll_doubles; quit ] )
  | Game_over winner -> (View_state.Winner { player = winner }, [ quit ])

let snapshot g =
  let screen, menu = screen_and_menu g in
  {
    View_state.squares = List.init (Board.size (Game.board g)) (square_view g);
    players = List.map player_view (Game.players g);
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
  | View_state.Roll | Roll_doubles ->
      let dice =
        match Game.phase g with
        | Awaiting_roll | Awaiting_jail -> roll ()
        | _ -> (1, 1)
      in
      Game.roll dice g
  | Pay_jail -> Game.pay_fine g
  | Buy -> Game.buy g
  | Pass -> Game.pass g
  | Pay -> Game.pay g
  | _ -> Error "That action is not part of this game yet."

let try_apply_as ~actor ~roll cmd g =
  match cmd with
  | View_state.Roll | Roll_doubles | Pay_jail | Buy | Pass | Pay ->
      if actor <> (Game.current g).id then Error "Wait for your turn."
      else turn_command ~roll cmd g
  | Propose_trade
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
  | Accept_trade -> Game.accept_trade ~by:actor g
  | Decline_trade | Cancel_trade -> Game.decline_trade ~by:actor g
  | _ -> Error "That action is not part of this game yet."

let try_apply ~roll cmd g = try_apply_as ~actor:(Game.current g).id ~roll cmd g

let apply ~roll cmd g =
  match cmd with
  | View_state.Quit | Next | Prev | Send_chat _ -> g
  | _ -> (
      match try_apply ~roll cmd g with
      | Ok g -> g
      | Error msg -> Game.note msg g)
