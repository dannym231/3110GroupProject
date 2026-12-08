# Team 21 Team Happy

## Build and test

From the project directory with your OCaml opam switch active:

```sh
opam install . --deps-only --with-test
dune build
dune runtest
```

## Play

Open a terminal and run `dune exec ./bin/main.exe`. The setup screen is the
first thing you see.

- **Up** and **Down** move between rows. **Left** and **Right** change the
  mode or the number of players. On a local player's name, **Left** or
  **Right** toggles a computer player.
- Type to edit a name, address, port, or seed. **Backspace** deletes.
- **Enter** moves down, and **Enter** on Start begins the game. **Esc** quits.
- If hosting or joining fails, this screen comes back with the reason.

**Local** is 2 to 8 people at one keyboard. The names start as Alex and Blake.
A name marked `bot` is played by the computer.
**Host** opens a waiting room. **Join** connects to that host. People in the
room can chat, and the host starts the game with whoever is connected. The
port starts at 3110.

The board needs a terminal at least **132 columns wide and 49 rows tall**.
If it gets too small, play pauses until you enlarge it again.

Pass names to skip the screen: `dune exec ./bin/main.exe -- Sam Jordan`.

- **Shift+1**, **Shift+2**, and **Shift+3** (`!`, `@`, and `#`) switch the left pane between the board, your cards and deeds, and the table.
- **1** through **9** run the numbered property action. **0** shows the next page when there are more than nine. On your cards, **B**, **S**, **M**, and **U** build, sell, mortgage, or unmortgage the selected deed when that action is available.
- **Arrows** move the selection. **Enter** inspects it. **Esc** closes the inspector.
- **Tab** or **/** focuses the chat line. **Enter** sends a message. **/help** lists commands, including **/trade**, **/build**, and **/mortgage**.
- **R** rolls. On an unowned property, **B** buys and **P** passes. **Y** pays. When a trade is offered to you and **Y** is not already Pay, **Y** accepts and **N** declines. Otherwise **Tab** answers the trade.
- **Q** quits, unless the chat line is focused.

Colored symbols on each tile match the players' names in the roster.

`dune exec ./bin/main.exe -- --tour` plays the scripted scenes, and **[** / **]**
browse them. `dune exec ./bin/main.exe -- --dump` prints those scenes without
an interactive terminal.

## Play over LAN

From the setup screen, choose Host or Join. Or, with both computers on the
same network, start the host from the project directory and give the other
player your LAN IP address.

```sh
dune exec ./bin/main.exe -- --host Alex
dune exec ./bin/main.exe -- --join HOST_IP Blake
```

The host waits in the room until they start the game, then takes the first
turn. Type and press Enter to chat. The host moves to Start and presses Enter
to begin with everyone connected at that moment, at least two players. Each
player acts on their own turn. A guest who drops can rejoin with the same name
and keep their seat. If the host quits, the game ends. For a different port,
add `--port PORT` to both commands. The default is `3110`. The host also
accepts `--seed N` for repeatable dice rolls.

## Verify a LAN game

Use the same revision on both computers and terminals at least 132 × 49. For a
localhost check, use two terminals and replace `HOST_IP` with `127.0.0.1`.

```sh
# Host
dune exec ./bin/main.exe -- --host Alex --seed 963
# Guest
dune exec ./bin/main.exe -- --join HOST_IP Blake
```

1. Confirm both names appear in the lobby. From Blake's terminal, send a chat
   message and check that Alex sees it. On the host, press **Tab**, then **Enter**
   to start.
2. Alex presses **R** and **B** to buy Baltic Avenue for $60. Blake presses
   **R** and **Y** to pay $4 rent. Both screens should show Alex owns Baltic
   Avenue, Alex has $1,444, and Blake has $1,496.
3. Press **Q** on the host and confirm the guest sees that the game ended.

For a two-computer test, record the revision, whether each step passed, and any
errors seen on either computer.

## Members
  - Daniel McCance drm329
  - Luca Occhipinti lo225
  - Charlie Foley clf89
  - Jaiden Grimminck jg2575
