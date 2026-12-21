---
name: bridge-tournament
description: Set up, run and score a tournament of AI players at bridge against the robots on a fixed set of boards, to compare models or settings, with the repository's tournament and text-game binaries. Use when asked to compare AI players at bridge, run a bridge tournament, or measure how a model plays.
---

# Bridge tournament

Three steps, so that any agent harness can do the middle one: `tournament setup` writes a prompt for each player, the harness starts a player on each prompt, and `tournament score` scores the finished tables in IMPs against what the robots score for the same side of the same boards. The binaries never start a player.

## 1. Build

Ask the user's permission to run `./fetch-play-model.sh` (it downloads the robots' play model; without it the robots play cards at random and the comparison means little), then:

```sh
cargo build --release -p robot --bin text-game --bin tournament
```

Keep the run directory outside the repository (`mktemp -d`, or a folder the user names).

## 2. Set up

```sh
target/release/tournament setup RUN --label haiku-high --boards 16 [--advice full|short|none] [--system sayc|sheets|two-over-one]
```

A tournament has a pair of players of one model and setting play against the robots, not against other players, since players cost tokens. On each board the pair plays both sides, North-South at one table and East-West at another (`--sides ns` or `ew` for one), so each board needs four players. `--label` names the players (a model and its settings) and is kept in the table files and the results. `--advice` is an experimental setting: `none` measures the player and not the advice. To compare two labels, give both the same boards (`--offset N` takes later ones) and the same advice. It writes `RUN/prompts/bNNN-side-seat.txt`, one for each player.

## 3. Run the players

Start one player for each prompt file, in the model and at the effort that the label says, in whatever way your harness starts an agent (a sub-agent, a headless run of another CLI), with the file's text as its whole prompt and nothing added. The two players at a table must run at the same time, since each waits for the other; different tables may run in parallel. Never tell a player a seed, and never let one open a table file: they hold every hand. Players should report only what the prompt asks for.

`tournament status RUN` says how many tables are finished. A player that stops early leaves its table unfinished, and an unfinished table is not scored.

## 4. Score

```sh
target/release/tournament score RUN
```

It prints each table's contract for the players and for the robots, the IMPs, the total with its standard error and the total for each side, and what the bidding and the play cost against best play by everyone, and writes `RUN/results.jsonl`. Report the IMPs with the number of tables and the standard error: a few boards say little. Add what the players reported about the advice or the output that looked wrong; known advice problems are in `ADVICE-BUGS.md`.
