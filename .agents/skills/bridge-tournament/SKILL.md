---
name: bridge-tournament
description: Set up, run and score a tournament of AI players at bridge against the robots on a fixed set of boards, to compare models or settings, with the repository's tournament and text-game binaries. Use when asked to compare AI players at bridge, run a bridge tournament, or measure how a model plays.
---

# Bridge tournament

Three steps, so that any agent harness can do the middle one: `tournament setup` writes a prompt for each player, the harness starts a player on each prompt, and `tournament score` scores the finished tables in IMPs against the robots playing the same boards. The binaries never start a player.

## 1. Build

Ask the user's permission to run `./fetch-play-model.sh` (it downloads the robots' play model; without it the robots play cards at random and the comparison means little), then:

```sh
cargo build --release -p robot --bin text-game --bin tournament
```

Keep the run directory outside the repository (`mktemp -d`, or a folder the user names).

## 2. Set up

```sh
target/release/tournament setup RUN --label haiku-high --boards 16 [--seats south | south,north | east,west] [--advice full|short|none] [--system sayc|sheets|two-over-one]
```

`--label` names the players (a model and its settings), and is kept in the table files and the results. Players sit with a robot partner (`--seats south`, one player per board) or as a pair (`--seats south,north`, two players per board that wait for each other). `--advice` is an experimental setting: `none` measures the player and not the advice. Use `--offset N` to take later boards of the set, and the same boards, seats and advice to compare two labels. It writes `RUN/prompts/bNNN-seat.txt`, one per player.

## 3. Run the players

Start one player for each prompt file, in the model and at the effort that the label says, in whatever way your harness starts an agent (a sub-agent, a headless run of another CLI), with the file's text as its whole prompt and nothing added. Players of a pair must run at the same time; different boards may run in parallel. Never tell a player a seed, and never let one open a table file: they hold every hand. Players should report only what the prompt asks for.

`tournament status RUN` says how many tables are finished. A player that stops early leaves its table unfinished, and an unfinished table is not scored.

## 4. Score

```sh
target/release/tournament score RUN
```

It prints each board's contract for the players and for the robots, the IMPs, the total with its standard error, and what the bidding and the play cost against best play by everyone, and writes `RUN/results.jsonl`. Report the IMPs with the number of boards and the standard error: a few boards say little. Add what the players reported about the advice or the output that looked wrong; known advice problems are in `ADVICE-BUGS.md`.
