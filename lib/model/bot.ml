type move =
  | Roll
  | Buy
  | Pass
  | Pay
  | Pay_fine
  | Decline_trade

let reserve = 200

(* Would buying square [i] give [id] every street in its color group? *)
let completes_set g id i =
  match (Board.square (Game.board g) i).kind with
  | Board.Property { group; _ } ->
      Board.group_members (Game.board g) group
      |> List.for_all (fun j -> j = i || Game.owner g j = Some id)
  | _ -> false

let choose g id =
  let me = List.find_opt (fun (p : Game.player) -> p.id = id) (Game.players g) in
  match (me, Game.pending_trade g) with
  | None, _ -> None
  | Some p, _ when p.bankrupt -> None
  | Some _, Some t when t.to_player = id -> Some Decline_trade
  | Some p, _ -> (
      if (Game.current g).id <> id then None
      else
        match Game.phase g with
        | Game.Awaiting_roll -> Some Roll
        | Awaiting_buy i ->
            let price =
              Option.value ~default:max_int
                (Board.price (Board.square (Game.board g) i))
            in
            if p.cash - price >= reserve then Some Buy
            else if p.cash >= price && completes_set g id i then Some Buy
            else Some Pass
        | Awaiting_rent _ | Awaiting_tax _ -> Some Pay
        | Awaiting_jail ->
            if p.cash - Game.jail_fine >= reserve then Some Pay_fine
            else Some Roll
        | Game_over _ -> None)

let act ~roll g id =
  let step = function
    | Roll -> Game.roll (roll ()) g
    | Buy -> Game.buy g
    | Pass -> Game.pass g
    | Pay -> Game.pay g
    | Pay_fine -> Game.pay_fine g
    | Decline_trade -> Game.decline_trade ~by:id g
  in
  match choose g id with
  | None -> None
  | Some move -> (
      match step move with
      | Ok g -> Some g
      | Error _ -> None)
