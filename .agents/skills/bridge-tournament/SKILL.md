---
name: bridge-tournament
description: Set up, run and score a tournament of AI players at bridge against the robots on a fixed set of boards, to compare models or settings, with the repository's tournament and text-game binaries. Use when asked to compare AI players at bridge, run a bridge tournament, or measure how a model plays.
---

# Bridge tournament

Three steps, so that any agent harness can do the middle one: `tournament setup` writes a prompt for each player, the harness starts a player on each prompt, and `tournament score` scores the finished tables in IMPs against what the robots score for the same side of the same boards. This is a teams competition: on each deal, sum the NS and EW IMP results, then calculate the average and standard error across deals. The binaries never start a player.

## 1. Build

Ask the user's permission to run `./fetch-play-model.sh` (it downloads the robots' play model; without it the robots play cards at random and the comparison means little), then:

```sh
cargo build --release -p bridge-player --bin text-game --bin tournament
```

`setup` stops if the binary has no play model in it all the same, which happens when cargo has not noticed the file: `touch bridge-player/src/ai/play_model.bin` and build again.

Keep runs outside the repository, in `~/bridge-tournaments/`, one directory for each run named `YYYYMMDD-label` (such as `20261221-haiku-high`). Every tool that runs a tournament (Claude Code, Codex) uses that directory, so that each finds the others' results: `target/release/tournament list` shows the runs and whether they are scored.

## 2. Set up

```sh
target/release/tournament setup ~/bridge-tournaments/20261221-haiku-high --label haiku-high --harness claude-code --boards 16 [--advice full|html|short|hover|none] [--system sayc|sheets|two-over-one]
```

A tournament has a pair of players of one model and setting play against the robots, not against other players, since players cost tokens. On each board the pair plays both sides, North-South at one table and East-West at another (`--sides ns` or `ew` for one), so each board needs four players. `--label` names the players (a model and its settings) and `--harness` the tool that runs them (`claude-code` or `codex`); both are kept in the table files and the results. `--advice` is an experimental setting: `none` measures the player and not the advice (the bare auction), `hover` adds only what each call made and each legal call means (the page's tooltips), `short` a line of advice and the suggested call, `full` (the default) all the advice as plain text, and `html` the page's HTML snippet. To compare two labels, give both the same boards (`--offset N` takes later ones) and the same advice (a run set up before `full` became plain text saw the HTML snippet, which `compare` and the report call `html`, and `compare` says when runs saw different advice). It writes `RUN/prompts/bNNN-side-seat.txt`, one for each player.

To see how the robots with names (the personas of "How did other tables do?") score, which costs no tokens, `target/release/tournament persona RUN --persona dana --boards 64` makes such a run, plays each table 8 times (`--replays`) and scores it, so steps 3 and 4 are not needed.

## 3. Run the players

Start one player for each prompt file, in the model and at the effort that the label says, in whatever way your harness starts an agent (a sub-agent, a headless run of another CLI), with the file's text as its whole prompt and nothing added. The two players at a table must run at the same time, since each waits for the other; different tables may run in parallel. Never tell a player a seed, and never let one open a table file: they hold every hand. Players should report only what the prompt asks for.

`tournament status RUN` says how many tables are finished and, for each that is not, whose move it is and which prompt file starts that player. A table keeps every move, so a player that was stopped (by a rate limit, say) is restarted by giving a new agent the same prompt again: it looks at the table, sees the play so far and carries on. Do that until every table is finished, and say which could not be. Each prompt records a `start` event every time the player is launched. It also asks the player to record timed-out waits and failed CLI commands with `tournament event`; these go to `RUN/technical.jsonl`. Keep event details short and never include hand contents.

### Codex players

A Claude Code session on the machine that has Codex is the orchestrator, and any small Claude model will do: it only starts processes and watches `tournament status`. The players are the Codex models under test, so the orchestrator's own skill never counts. (A Codex session that tried to start the players itself left one waiting 11 hours for a partner it never started.)

For each board and side, start the two players in one command, in the background, so that they run together, with the prompt file on standard input, something like:

```sh
codex exec -m MODEL -c model_reasoning_effort=EFFORT --sandbox workspace-write --json -C DIR - < RUN/prompts/b001-ns-north.txt > TRANSCRIPTS/b001-ns-north.jsonl
```

Take the flags from `codex exec --help` and settle `DIR` and what the sandbox lets a player write (the table files are in `RUN/tables`) with the pilot run below before anything else, because a player that cannot write its table cannot play. Several boards may run at once, but one run at a time, and read the allowance meter between runs. Keep the transcripts in `RUN/transcripts/` or beside it, outside the repository.

Then, every few minutes, `tournament status RUN`. A table that is not finished and whose player's process has exited is restarted with the same command from the same prompt file, with its partner still running; do not start a second process for a player that is still running (wait on process ids, and never `pkill` by a pattern that matches your own shell). If both players of a table have exited, restart both together. After the run, check the transcripts for commands that touch `tables/` other than the prompt's `text-game` and `tournament event` ones, and add the token counts of the transcripts' usage events to `tournament/results/usage.md` (the Plus allowance is not shown, so give the tokens).

Pilot first: boards 1 and 2 with `--advice none` for the cheapest model, scored, with every player's reply read, before stage 1.

## 4. Score and report

```sh
target/release/tournament score RUN
```

It prints, and writes to `RUN/report.md` in the same form every time, the contract of each table for the players and for the robots, the IMPs, total team IMPs and their average and standard error per deal (NS + EW), the matchpoints against the robots (the share of tables where the pair scored more than they did, with half for the same), the total for each side, and the technical event counts. It also writes `RUN/results.jsonl`, the data. Show the user the report as it is, then add a few lines: the number of tables (a few deals say little), and what the players reported about the advice or the output that looked wrong (known advice problems are in `ADVICE-BUGS.md`; add new ones there).

## 5. Compare players

To compare players (such as one model at three efforts), run steps 2 to 4 once for each, with the same `--boards`, `--offset`, `--advice` and `--system`, then:

```sh
target/release/tournament compare RUN1 RUN2 RUN3 --out ~/bridge-tournaments/comparison.md
```

It lists the IMPs of each table side by side and, for each pair, sums NS and EW before calculating each run’s average per deal and paired difference, with standard errors across deals and whether the difference is clear. It also ranks the runs and the robots by matchpoints, as if they had all played the boards at one club: IMPs weigh a few big swings heavily, and matchpoints count how often one does better. They depend on who is in the comparison, so give the same runs to compare two rankings. Show that to the user as it is. Check that the runs finished the same number of tables, and that it does not say that the robots' own scores differ, which means that some run was played against other robots.
