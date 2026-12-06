# MS2 Report

Team name: Team 21 - Team Happy

Members and NetIDs: Daniel McCance (drm329), Charlie Foley (clf89), Luca Occhipinti (lo225), Jaiden Grimminck (jg2575)

Project title: Monopoly

Repository: https://github.com/dannym231/3110GroupProject

## What works so far

Our intended project is a terminal Monopoly game with the classic rules. One machine hosts a game, other players join over the local network, and the same rules also run with everyone at one keyboard. We care more about a game that finishes cleanly than about extra features. Trading and auctions stay stretch goals until the core loop is solid.

Since MS1 we built the first slice we named there: two or more players on one machine, a board loaded from JSON, rolling, moving, passing Go, buying or passing, and paying rent, with the terminal showing position, money, and ownership. We also built a larger display than that slice needs. It can draw cards, jail, building, mortgages, trades, bankruptcy, a winner, and a host/join screen from hand-written frames. Those frames do not change the rules. The LAN socket prototype from MS1 is not in the repository. Taxes, cards, jail, doubles, houses, hotels, mortgages, bankruptcy, an AI player, and networking are still ahead. Until bankruptcy exists, paying rent is allowed to drive cash below zero (`lib/model/game.mli`).

With the submitted version, a person opens a terminal at least 120 columns by 47 rows and runs `dune exec ./bin/main.exe`. Alex and Blake start on Go with $1500. Extra names on the command line replace those two, and `--seed N` fixes the dice. **R** rolls. On an unowned street, railroad, or utility, **B** buys and **P** passes. On someone else’s property, **Y** pays the rent `Board.rent` computes, and the turn advances. Passing or landing on Go adds $200. Tab, the arrows, and Enter inspect the board, the roster, and deeds. **Q** quits. Landing on tax, Chance, Community Chest, or Go to Jail writes a log line that the rule arrives in MS3 and ends the turn without taking money. `dune exec ./bin/main.exe -- --tour` browses scripted scenes with **[** and **]**. `dune exec ./bin/main.exe -- --dump` prints those scenes as plain text.

The pieces that cooperate on a real turn are `bin/main.ml`, `Board`, `Dice`, `Game`, `Play`, and `View`. `main` loads `data/board.json` with `Board.load`, rejects a board that is not 40 squares, and starts `Game.create`. Each keystroke becomes a `View_state.command` in `View.update`. `Play.apply` calls `Game.roll`, `Game.buy`, `Game.pass`, or `Game.pay`. `Dice.roller` is called only when the phase is `Awaiting_roll`. `Play.snapshot` fills a `View_state.t`, and `View.render` draws it. A rejected action becomes a log line and leaves the phase unchanged.

What is still to build is the rest of the rules behind the screens the tour already draws, plus a socket and a simple computer player. `Play.apply` answers `Ack_card`, `Pay_jail`, `Use_jail_card`, `Roll_doubles`, `Build`, `Mortgage`, `Unmortgage`, `Accept_trade`, `Decline_trade`, `Host`, and `Join` with “That action is not part of this game yet.”

Code and tests that support this account:

- Board and data: `lib/model/board.ml`, `lib/model/board.mli`, `data/board.json`
- Turn engine and dice: `lib/model/game.ml`, `lib/model/game.mli`, `lib/model/dice.ml`, `lib/model/dice.mli`
- Adapter and program: `lib/play.ml`, `lib/play.mli`, `bin/main.ml`
- Terminal: `lib/view/view.ml`, `lib/view/view_state.ml`, `lib/view/view_input.ml`, `lib/view/view_frame.ml`, `lib/view/view_board.ml`, `lib/view/view_panel.ml`, `lib/view/view_screens.ml`, `lib/view/view_style.ml`, `lib/view/view_dummy.ml`
- Tests: `test/test_game.ml`, `test/test_monopoly.ml`, `test/test_view.ml`, `test/dump.t`

`dune test` passes on this tree.

## Our design

```
data/board.json
    Board.load / Board.of_string
        Game.create, Game.roll, Game.buy, Game.pass, Game.pay
            Play.snapshot / Play.apply
                View_state.t
                    View_input, View_frame, View_board, View_panel, View_screens
bin/main.ml holds the loop, the seed, and the terminal
View_dummy holds scripted View_state values for the tour and the view tests
```

`Board` owns squares and rent. It does not know whose turn it is. `rent` receives an `owner_of` function and the dice total. `Dice.roller` returns two dice in 1..6; the same seed repeats the same sequence. `Game` is an immutable snapshot. Each action returns a new snapshot or a string explaining why it is illegal. The live phases are `Awaiting_roll`, `Awaiting_buy of int`, and `Awaiting_rent`. `Play` is the only module that sees both `Game` and `View_state`. The view modules read `View_state` and never import `Game`, so they can be tested with no rules running. `View_dummy.apply` jumps from one canned frame to another. It does not update cash or ownership itself. `main` parses arguments, puts the terminal in raw mode, and loops on read, update, apply, and render.

Implemented interfaces, in the `.mli` files:

- `Board.of_string`, `load`, `size`, `square`, `price`, `group_members`, `rent` (`lib/model/board.mli`). `of_string` returns `Error` for invalid JSON, a missing field, an unknown kind, a negative price, rent, or tax, an empty board, or a square 0 that is not Go.
- `Dice.roller` (`lib/model/dice.mli`).
- `Game.create`, `roll`, `buy`, `pass`, `pay`, and the accessors (`lib/model/game.mli`). `create` raises `Invalid_argument` for fewer than two players or a repeated id.
- `Play.snapshot` and `Play.apply` for `Roll`, `Buy`, `Pass`, `Pay`, and `Quit` (`lib/play.mli`).
- `View.initial`, `update`, `render`, `read_event`, `with_terminal` (`lib/view/view.mli`).
- The screens the live snapshot actually produces: `Overview`, `Buy_or_pass`, and `Payment` with `kind = Rent`.

Proposed interfaces. The types are already in `lib/view/view_state.mli`. `Game` does not produce them, and `Play.snapshot` fills the matching fields with zeros, `false`, and empty lists (`houses`, `hotel`, `mortgaged`, `in_jail`, `bankrupt`, `cards` in `lib/play.ml`).

- Commands: `Ack_card`, `Pay_jail`, `Use_jail_card`, `Roll_doubles`, `Build`, `Mortgage`, `Unmortgage`, `Accept_trade`, `Decline_trade`, `Host`, `Join`.
- Screens: `Card`, `Jail`, `Build`, `Mortgage`, `Trade`, `Host_join`, `Bankruptcy`, `Winner`, and `Payment` with `kind = Tax`.
- A wire format for host and join. Nothing in the repo defines one. The host screen prints “preview only, no socket opened” (`lib/view/view_screens.ml`).

We kept the rules out of the drawing code so a turn can be tested by passing dice in, with no window and no clock. `Game` returns a new value instead of mutating, so a test, a replay, and a future server can share one function. Illegal actions stay in the phase they started in; the log is the only change. Rent is a function of the board, who owns what, and the dice, so houses can be added inside `Board` later without a new turn loop. The drawn board is an 11 by 11 perimeter (`lib/view/view_board.ml`), which is why `main` requires 40 squares.

Building the view against `View_dummy` let the display land before the engine. `Play` was then a thin adapter. The first board loader was merged, reverted, and merged again (`board-loader`, `revert-1-board-loader`, `board-loader-v2`). We want the next shared type, the card and jail phases, agreed in an `.mli` before two people implement against it. One mismatch is already visible and should be fixed before houses. The buy prompt computes a display rent in `Play.offered_rent`: base street rent, $25 for a railroad, or four times the dice for a utility. The money that actually moves comes from `Board.rent`. Those agree for a first property. They disagree once an owner has two railroads or both utilities, because the prompt still shows the one-property rate. The prompt should call `Board.rent` with the buyer filled in as the hypothetical owner.

Two uncertainties remain. We have not opened a socket. The early check is a short Unix-socket program: one process listens, another connects, they exchange one command and one log line. If that is unreliable, MS3 ships local play only, which MS1 already allowed. Doubles currently move once and end the turn. Extra rolls on doubles belong with the jail rules, because jail is “roll doubles or pay.” We will lock that when the jail phase is added, before any card can send a player there.

## Our responsibilities and contributions

| Area | Primary owner | Backup owner | Work so far and evidence | Next delivery | Backup owner’s involvement |
| --- | --- | --- | --- | --- | --- |
| Board, properties, cards, and money | Daniel McCance | Charlie Foley | On `main`: `data/board.json`, `lib/model/board.ml`, `lib/model/board.mli`. The loader rejects malformed boards. `Board.rent` implements base street rent, doubled for a full color set, railroads at 25/50/100/200, and utilities at 4× or 10× the dice. Commit message on `d11dab5` marks this AI-assisted. Not on `main`: branch `board-tests`, commit `763c110`, file `test/board_test.ml`, covers loading, malformed input, group lookup, and those rent formulas. `dune test` on `main` does not run that file. | Land `test/board_test.ml` on `main` so the path matches how `test_monopoly.ml` finds `data/board.json`. Then Chance and Community Chest decks, and tax amounts, behind a phase the engine and `Play` both accept. | Charlie calls `Board.square`, `Board.price`, and `Board.rent` from `lib/model/game.ml` and merged the board loader. He reviews the rent tests when they move onto `main`, and he signs off on the card-effect type before decks are coded. |
| Turn engine | Charlie Foley | Daniel McCance | `lib/model/game.ml`, `lib/model/game.mli`: create, roll, move, pass Go, buy, pass, pay rent, turn order. `lib/model/dice.ml`: seeded roller. `test/test_game.ml`: the engine tests, including the hand-computed cash totals. | Jail, doubles, Go to Jail, bankruptcy when cash cannot cover a payment, and a winner when one solvent player remains. New phases get an `.mli` entry before `Play` is updated. | Daniel’s board is the lookup the engine uses, and he merged the wiring pull request that drives `Game` from the terminal. He reads the jail phase with Charlie before that pull request merges. |
| Terminal interface and local play | Jaiden Grimminck | Luca Occhipinti | The `lib/view/` modules, `lib/play.ml`, `lib/play.mli`, `bin/main.ml`, `README.md`, `test/test_view.ml`, `test/test_monopoly.ml`, `test/dump.t`. This connects Daniel’s board and Charlie’s engine to the keyboard and the screen. The tour frames for later rules live in `lib/view/view_dummy.ml`. | After each new `Game` phase exists, extend `Play.snapshot` and `Play.apply` so the live game uses the screen that the tour already draws. Then a local computer player that buys or passes with a fixed rule. | No review or code from Luca is on the interface yet. His next step is to read `lib/play.mli` and one case in `test/test_monopoly.ml` with Jaiden, then review the pull request that wires the next phase. |
| Host and client | Luca Occhipinti | Jaiden Grimminck | No socket code, no message type, and no network test are in the repository. Luca’s only commit adds his name to `README.md` (`3aa6792`). The host scene in `lib/view/view_dummy.ml` is a picture Jaiden drew. | A Unix-socket prototype: one process listens, one connects, they exchange a single `View_state.command` and a log line, with a test or a short script someone else can run. Decide from that whether MS3 includes LAN play. | Jaiden has the placeholder screen and the `Host` / `Join` commands that `Play.apply` rejects. He reviews the message format against `View_state.command` and does not open a second, parallel protocol. |

Jaiden built the view, the scripted tour, and the `Play` adapter, then wired `bin/main.ml` so a key reaches `Game` and the resulting snapshot is drawn. Charlie built the turn engine and the seeded dice, wrote `test/test_game.ml`, and moved those tests out of `test/test_monopoly.ml` once Jaiden’s integration tests needed that file. Daniel built the JSON board and the rent rules, and merged the wiring pull request. The shared seam is `Play`: Jaiden owns the translation, Charlie owns the operations it calls, and Daniel owns the board those operations consult.

Missed or reassigned responsibilities: the MS1 LAN prototype was not delivered and has not been reassigned. The board tests on `board-tests` are written and unmerged, so they are not missed, but they are not in the tree this report describes. No other MS1 area has been handed to a different primary owner.

## Our remaining work

The order is fixed by what the later pieces call.

1. Daniel retargets `test/board_test.ml` onto current `main` and gets `dune test` to run it. Charlie reviews the expected rents against `data/board.json` and the formulas in `lib/model/board.ml`. This comes first because houses and the buy prompt both sit on `Board.rent`.
2. Daniel and Charlie agree on the new phases in `game.mli`: a card to acknowledge, a tax to pay, and a jail decision. Daniel implements decks and tax amounts. Charlie implements movement into jail, doubles, leaving jail, bankruptcy, and the winner check. The view types for these screens already exist, so the engine should produce data those types can hold.
3. Jaiden extends `Play.snapshot` and `Play.apply` for each phase as it lands, and stops hard-coding `houses`, `in_jail`, and `cards`. He also changes `Play.offered_rent` to call `Board.rent`. Luca reviews that pull request.
4. Luca writes the socket prototype against `View_state.command`, with Jaiden reviewing the bytes on the wire. The outcome is either a real host/join path in `main` or a written decision to ship local play only.
5. Jaiden adds a local computer player on top of the phases that exist then: on `Awaiting_buy`, buy when cash stays above a fixed cushion, otherwise pass. Trades and auctions stay out of this sequence unless the five steps above are done.

## Our validation

**Loading the board.** A legal file yields 40 squares, Go at index 0, and Boardwalk at index 39, with the prices and base rents from `data/board.json`. We checked those figures against the file by hand. An illegal file yields `Error` and does not raise. On `main`, `test/test_monopoly.ml` (“real board”, “base rents”) loads the file and checks Go, Baltic Avenue ($60, rent $4, brown), Reading Railroad ($200, displayed base rent $25), Electric Company (utility, no flat rent), and Boardwalk. `dune test` passes. The malformed cases and the color-group, railroad, and utility rent tables are written in `test/board_test.ml` on `board-tests` and are not part of this run. Expected rents there were taken from the usual rules and from `data/board.json`: Mediterranean alone is $2 and doubles to $4; one railroad is $25, two $50, three $100, four $200; one utility is 4× the dice and both are 10×. Landing those tests on `main` is the check for behavior that is already coded. After they pass, the same file gains cases for a missing deck once decks exist.

**A turn: roll, buy, pass, rent, turn order.** Two players start on Go with $1500, Alex to roll. Dice are arguments, so the expected square is position plus the dice, modulo the board length. Passing Go adds $200. Buying subtracts `Board.price` and records the owner. Passing leaves the square unowned. Rent moves the amount `Board.rent` returns. A second roll, a buy while waiting to roll, and a die outside 1..6 are errors and do not change the snapshot. On the six-square board in `test/test_game.ml`, a roll of 3 and 4 wraps to square 1, pays $200, and a buy at $60 leaves Alex with $1640. Blake’s matching roll owes $4. After he pays, Blake has $1696 and Alex has $1644. Those totals are written in the test comments from 1500, 200, 60, and 4. The same file checks the player minimum, turn order Alex then Blake then Alex, Chance ending the turn, and the $2000 property that cannot be bought on $1500. `test/test_monopoly.ml` repeats the story through `Play` on a 40-square board: 1+2 from Go is Baltic, buy leaves Alex with $1440 and Blake to roll, pay moves $4 so Alex has $1444 and Blake has $1496, a roll during the buy prompt does not call the dice function, and a 1+3 landing on Income Tax logs “Taxes come in MS3.” A 6+6 landing offers Electric Company at $150 with a displayed rent of $48, which is 4×12. `dune test` passes. Still untested on `main`, though the code does it: landing on your own property ends the turn, duplicate player ids raise, and a full set or a second railroad changes the amount `Game` asks the player to pay. Those three are checks of current behavior, to be added with the board-test merge. Checks for rules that are not built yet: a tax subtracts the file’s amount, a Chance card’s text matches the cash or position change, three doubles send the player to jail, a payment the player cannot make marks them bankrupt and transfers their properties, and the last solvent player produces `Winner`.

**Dice.** The same seed yields the same five rolls, and 1000 rolls from seed 7 stay in 1..6 (`test/test_game.ml`). `test/test_monopoly.ml` (“seeded roll reaches the view”) checks that the first roll from seed 42 is the pair shown as “Last roll” in the rendered text. `dune test` passes. The later check is that a seeded game played through jail and cards reproduces positions and cash.

**Drawing and input.** For each tour frame we chose strings a person would look for, computed from the frame in `lib/view/view_dummy.ml`, and asserted them on the plain rendering in `test/test_view.ml`: the buy prompt names Baltic, $60, and $4; the rent prompt names the debt and **Y**; the later frames name the Chance text, the jail fine, the build cost, the mortgage state, the trade, the host line “preview only, no socket opened”, bankruptcy, and the winner. The same file checks token placement, the five player symbols, arrow movement around the perimeter, the inspector, the 120×47 gate, and that plain text contains no escape byte. `test/dump.t` runs `monopoly --dump` and checks the same log lines, plus a zero count of escape bytes, and checks that `--seed` with no number or with `nope` exits 2. `dune test` passes. We also ran `--dump` and saw the opening frame list Alex to roll at $1500, and the “developed” frame labeled “PREVIEW | Sample actions shown for illustration.” The tour’s preview flag is about the hand-written frame. The live game, started with no `--tour`, does perform rent payment. Manual check for the live loop, which the suite does not press key by key: in a 120×47 terminal run `dune exec ./bin/main.exe -- --seed 1`, press **R**, then **B** or **P**, and on a later owned landing press **Y**. Expect the log to name the square, the cash line to change by the price or the rent, and the roster to show the other player to roll. Shrink the terminal below 120×47 and expect every key except **Q** to be ignored (`View.update`). That interactive pass is still to be written down when someone does it. Future manual checks, once the phases exist: a card screen shows the deck text and leaves only after acknowledge; a jail screen offers pay, card, and doubles; a bankrupt name is marked out; host and join either connect or the screen still says that no socket opened.

## Test commands

`dune test` runs `test_game`, `test_monopoly`, `test_view`, and the cram script `test/dump.t`.

Further commands:

- `dune exec ./bin/main.exe`
- `dune exec ./bin/main.exe -- --seed 1 Sam Jordan`
- `dune exec ./bin/main.exe -- --dump`
- `dune exec ./bin/main.exe -- --tour`

## AI use and review

Daniel’s board loader commit (`d11dab5`) says the module was AI-assisted. The interface we are keeping is the one in `lib/model/board.mli`: `result` errors with a string, and rent as a pure function of ownership and the dice. The unmerged `test/board_test.ml` states its expected rents from the rulebook and the JSON, not from printing whatever `Board.rent` returned. Charlie reviews those numbers when the file is merged. Anyone who puts AI-written code in a pull request has to be able to walk through it, the tests have to pass, and the description has to say which parts were assisted. Expected values in tests are computed by hand or read out of `data/board.json` before they are compared to the program. This report was drafted with AI from the tree on `main` and from `board-tests`; the team reads it before submitting. `AUTHORS.md` is not in the repository yet. The MS2 zip is supposed to include it, so we add the course’s source acknowledgements there before uploading.
