open OUnit2
open Monopoly

let contains hay needle =
  let n = String.length needle in
  let rec go i =
    if i + n > String.length hay then false
    else if String.sub hay i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let assert_has hay needle =
  assert_bool ("missing `" ^ needle ^ "` in:\n" ^ hay) (contains hay needle)

let assert_lacks hay needle =
  assert_bool
    ("unexpected `" ^ needle ^ "` in:\n" ^ hay)
    (not (contains hay needle))

let show form = View.plain (View_setup.render form)
let start () = View_setup.initial ~port:3110
let down = View.Arrow View.Down
let up = View.Arrow View.Up
let left = View.Arrow View.Left
let right = View.Arrow View.Right
let enter = View.Enter
let back = View.Backspace
let ch c = View.Letter c
let chars text = String.fold_left (fun keys c -> keys @ [ ch c ]) [] text
let backs n = List.init n (fun _ -> back)

let rec press form = function
  | [] -> `Stay form
  | key :: keys -> (
      match View_setup.update form key with
      | Stay form -> press form keys
      | Launch launch -> `Launch launch
      | Quit -> `Quit)

let form_after form keys =
  match press form keys with
  | `Stay form -> form
  | `Launch _ -> failwith "launched"
  | `Quit -> failwith "quit"

let rec until_launch form fuel =
  if fuel = 0 then failwith "did not launch"
  else
    match View_setup.update form enter with
    | Stay form -> until_launch form (fuel - 1)
    | Launch launch -> launch
    | Quit -> failwith "quit"

let launch_text = function
  | View_setup.Local { names; seed; bots } ->
      Printf.sprintf "local [%s] seed=%s bots=[%s]" (String.concat "," names)
        (seed |> Option.map string_of_int |> Option.value ~default:"none")
        (String.concat "," bots)
  | Host { name; port; seed } ->
      Printf.sprintf "host %s:%d seed=%s" name port
        (seed |> Option.map string_of_int |> Option.value ~default:"none")
  | Join { address; name; port } ->
      Printf.sprintf "join %s %s:%d" name address port

let assert_launch expected got = assert_equal ~printer:launch_text expected got

let assert_stays keys needle =
  match press (start ()) keys with
  | `Stay form -> assert_has (show form) needle
  | `Launch launch -> assert_failure ("launched " ^ launch_text launch)
  | `Quit -> assert_failure "quit"

let tests =
  "setup"
  >::: [
         ( "local rows hide the join address" >:: fun _ ->
           let text = show (start ()) in
           assert_has text "Local";
           assert_has text "Players";
           assert_has text "Seed";
           assert_has text "Alex";
           assert_lacks text "Address" );
         ( "host rows hide the player count and address" >:: fun _ ->
           let text = show (form_after (start ()) [ right ]) in
           assert_has text "Host";
           assert_has text "Port";
           assert_has text "Seed";
           assert_lacks text "Players";
           assert_lacks text "Address" );
         ( "join rows hide the player count and seed" >:: fun _ ->
           let text = show (form_after (start ()) [ right; right ]) in
           assert_has text "Join";
           assert_has text "Address";
           assert_has text "Port";
           assert_lacks text "Players";
           assert_lacks text "Seed" );
         ( "player count stops at 2 and 8" >:: fun _ ->
           let at_two = form_after (start ()) [ down; left ] in
           assert_lacks (show at_two) "Player 3";
           let at_eight =
             form_after (start ()) (down :: List.init 7 (fun _ -> right))
           in
           assert_launch
             (View_setup.Local
                {
                  names =
                    [
                      "Alex";
                      "Blake";
                      "Casey";
                      "Drew";
                      "Evan";
                      "Fran";
                      "Gray";
                      "Harper";
                    ];
                  seed = None;
                  bots = [];
                })
             (until_launch at_eight 20) );
         ( "a lowered count keeps the hidden name" >:: fun _ ->
           let edited =
             form_after (start ())
               ([ down; right; down; down; down ] @ backs 5 @ chars "Zed")
           in
           let hidden = form_after edited [ up; up; up; left ] in
           assert_lacks (show hidden) "Zed";
           assert_has (show (form_after hidden [ right ])) "Zed" );
         ( "backspace and typing edit the focused name" >:: fun _ ->
           let text =
             show (form_after (start ()) [ down; down; back; ch 'z' ])
           in
           assert_has text "Alez";
           assert_lacks text "Alex" );
         ( "enter on start with defaults launches Alex and Blake" >:: fun _ ->
           assert_launch
             (View_setup.Local
                { names = [ "Alex"; "Blake" ]; seed = None; bots = [] })
             (until_launch (start ()) 10) );
         ( "a typed seed is passed through" >:: fun _ ->
           let form =
             form_after (start ()) (List.init 4 (fun _ -> down) @ chars "42")
           in
           assert_launch
             (View_setup.Local
                { names = [ "Alex"; "Blake" ]; seed = Some 42; bots = [] })
             (until_launch form 5) );
         ( "a blank name stays on the form" >:: fun _ ->
           assert_stays
             ([ down; down ] @ backs 4 @ [ enter; enter; enter; enter ])
             "1 to 32" );
         ( "a duplicate name stays on the form" >:: fun _ ->
           assert_stays
             ([ down; down; down ] @ backs 5 @ chars "Alex"
            @ [ enter; enter; enter ])
             "different name" );
         ( "a 33-byte name stays on the form" >:: fun _ ->
           assert_stays
             ([ down; down ] @ backs 4
             @ List.init 33 (fun _ -> ch 'a')
             @ [ enter; enter; enter; enter ])
             "1 to 32" );
         ( "a bad port stays on the form" >:: fun _ ->
           assert_stays
             [ right; down; down; ch 'x'; enter; enter; enter ]
             "1 to 65535" );
         ( "a non-numeric seed stays on the form" >:: fun _ ->
           assert_stays
             (List.init 4 (fun _ -> down) @ chars "nope" @ [ enter; enter ])
             "integer" );
         ( "join with an empty address stays on the form" >:: fun _ ->
           assert_stays
             [ right; right; enter; enter; enter; enter; enter ]
             "host address" );
         ( "a valid host returns the name, port, and seed" >:: fun _ ->
           assert_launch
             (View_setup.Host { name = "Alex"; port = 3110; seed = None })
             (until_launch (form_after (start ()) [ right ]) 10) );
         ( "a valid join returns the address, name, and port" >:: fun _ ->
           let form =
             form_after (start ()) ([ right; right; down ] @ chars "localhost")
           in
           assert_launch
             (View_setup.Join
                { address = "localhost"; name = "Alex"; port = 3110 })
             (until_launch form 10) );
         ( "escape quits without launching" >:: fun _ ->
           assert_equal `Quit (press (start ()) [ View.Escape ]) );
         ( "left or right on a name toggles a bot" >:: fun _ ->
           let form = form_after (start ()) [ down; down; right ] in
           assert_has (show form) "Alex  bot";
           assert_launch
             (View_setup.Local
                {
                  names = [ "Alex"; "Blake" ];
                  seed = None;
                  bots = [ "Alex" ];
                })
             (until_launch form 10) );
       ]

let () = run_test_tt_main tests
