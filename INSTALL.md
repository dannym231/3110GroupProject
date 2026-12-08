# Installing Monopoly

These instructions take a fresh machine from the submitted source to a running game. They support macOS and Linux with OCaml 5.3.0. They were checked on macOS 15.6 (Apple Silicon), opam 2.5.2, dune 3.21.0, and OCaml 5.3.0 in the switch `cs3110-2026fa`. On that machine, `dune test` completed successfully. Linux was not tried. A second teammate has not yet repeated this on a fresh clone and a fresh switch; see the last section.

Run every project command from the directory that contains `dune-project`, `data/board.json`, and `bin/main.ml`. The game loads `data/board.json` and `data/cards.json` by those relative paths.

The game does not use an account, an API key, or any external service. LAN play opens a socket on this computer.

## 1. System tools

You need Git only if you clone the repository, plus opam 2.1 or newer, a C compiler, and `make`. The OCaml compiler and Lwt are built from source. opam installs the OCaml packages in the next section. If it offers to install a system package, accept that prompt.

On macOS, install Apple's command-line tools if `clang` is not already available:

```sh
xcode-select --install
```

If `opam` is missing, install it with Homebrew (`brew install opam`) or from <https://opam.ocaml.org/doc/Install.html>.

On Debian or Ubuntu:

```sh
sudo apt update
sudo apt install -y build-essential bubblewrap pkg-config git curl opam
```

If that `opam` is older than 2.1, install a current one from <https://opam.ocaml.org/doc/Install.html>.

Once per account, if opam has never been set up in this shell account:

```sh
opam init
```

Accept the default sandbox. Then open a new terminal, or run the `eval` command that `opam init` prints, so `opam` is on your `PATH`.

## 2. Get the code

From the Gradescope archive, unzip `source.zip` and change into the directory that contains `dune-project`.

From Git:

```sh
git clone https://github.com/dannym231/3110GroupProject.git
cd 3110GroupProject
```

## 3. Create a switch and install packages

This switch is only for this project, so packages left over from other work are not required.

```sh
opam update
opam switch create monopoly-3110 ocaml-base-compiler.5.3.0
eval $(opam env --switch=monopoly-3110)
```

Stay in the project directory and install the packages named in `monopoly.opam`, including the test dependency:

```sh
opam install . --deps-only --with-test --yes
```

opam may warn that the license field `LICENSE` is not an SPDX identifier. That warning does not stop the install. The packages this step installs are dune 3.21 or newer, ANSITerminal, yojson, lwt, conduit-lwt-unix, ipaddr, websocket, websocket-lwt-unix, mirage-crypto-rng, and ounit2.

Later shells need the same switch. Run `eval $(opam env --switch=monopoly-3110)` again, or rely on the shell hook `opam init` installed.

## 4. Data

The board and both card decks are already in the project:

- `data/board.json` is the 40-square board.
- `data/cards.json` is the Chance and Community Chest decks.

Nothing else has to be downloaded. Leave both files where they are. There is no separate asset pack.

## 5. Build and test

From the project directory, with the `monopoly-3110` switch active:

```sh
dune build
dune test
```

`dune test` runs the OUnit suite and the plain-text tour check. A passing run exits with status 0. The tests read the data files above; they do not need a terminal of any particular size.

## 6. Try a game

The playable board needs a terminal at least **132 columns by 49 rows**. A smaller terminal shows `Resize terminal: need 132x49` until you enlarge it. `Q` quits. After the board closes, the program prints `Bye.`

This example does not need a large terminal. From the project directory:

```sh
dune exec monopoly -- --dump
```

The program prints the scripted scenes as plain text and exits. The text includes these lines:

- `Log: Alex to roll.`
- `Log: Alex bought Baltic Avenue for $60.`
- `Blake owes Alex $4 rent for Baltic Avenue.`
- `Alex wins`

The same command is what `dune test` checks. The output has no color escapes.

To play that opening for real, make the terminal at least 132 by 49 and run:

```sh
dune exec monopoly -- --seed 963 Alex Blake
```

`--seed 963` fixes the dice. The first two rolls are 1 and 2, then 1 and 2 again. Both players start on Go with $1500. Alex rolls first.

1. Press `R`. Alex lands on Baltic Avenue. The prompt offers it for $60, with rent $4.
2. Press `B`. The log says `Alex bought Baltic Avenue for $60.` Alex then has $1440, and it is Blake's turn.
3. Press `R`. Blake lands on Baltic Avenue and is asked to pay $4 rent.
4. Press `Y`. The log says `Blake owes Alex $4 rent.` Alex has $1444, Blake has $1496, Alex owns Baltic Avenue, and it is Alex's turn to roll again.

Cash is shown as `$1444` and `$1496`, without a thousands separator. Press `Q` to leave.

The same buy-and-rent sequence works across two terminals on one computer. Use a terminal of at least 132 by 49 in each:

```sh
dune exec monopoly -- --host Alex --seed 963
```

```sh
dune exec monopoly -- --join 127.0.0.1 Blake
```

The host listens on port 3110. Wait until both names appear, then on the host press Tab and Enter to start. Play the same `R`, `B`, `R`, `Y` sequence. Both screens should show Alex owning Baltic Avenue, Alex with $1444, and Blake with $1496. Press `Q` on the host. Blake's screen should report that the game ended.

## Fresh-switch check

The assignment asks a teammate other than the author of these instructions to follow them on a fresh clone and a fresh OPAM switch, then to record the result here.

| | |
| --- | --- |
| Instructions written against | Jaiden Grimminck (jg2575), existing switch `cs3110-2026fa` |
| Operating system checked | macOS 15.6 (Darwin 24.6.0, arm64) |
| OCaml version checked | 5.3.0 |
| Teammate who repeated this on a fresh clone and a fresh switch | not yet |
| That teammate's operating system | |
| That teammate's OCaml version | |
