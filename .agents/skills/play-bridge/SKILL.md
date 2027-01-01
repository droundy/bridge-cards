---
name: play-bridge
description: Run one or more bridge hands with separate North and South agents using the repository's text-game binary, against robot East and West. Use when the user asks agents to play, exercise, or inspect hands with this CLI.
---

# Play bridge

Use the repository's `bridge-player` `text-game` binary to run real bridge hands. By default, assign one playing agent to North and another to South; the binary controls East and West. The two player agents must make the calls and card plays themselves through the CLI.

## Locate and build the binary

1. Read `TEXT-GAME.md` at the repository root; it is the guide to the binary (`bridge-player/src/bin/text-game.rs`).
2. Ask the user for permission to fetch the play model first: `./fetch-play-model.sh` downloads its weights (a GitHub release asset, checked against `bridge-player/play-model.txt`) into `bridge-player/src/ai/play_model.bin`, which is not in git. Without it the robots play their cards at random (`RandomPlay`), and a game against them says little about their play. If the user declines, say so in the report. Fetch it before building, since the build includes the weights.
3. If the binary has not been built in this checkout (or was built before the model was fetched), build it with `cargo build --release -p bridge-player --bin text-game`, and use its `target/release/text-game`. A debug `cargo run -p bridge-player --bin text-game -- ...` is also fine for a short session. If dependencies cannot be fetched in the sandbox, request the required command escalation.
4. Make a task-specific temporary directory with `mktemp -d` and keep the game files there, outside the repository (`act` leaves a `.lock` file beside each). Use a separate table file per hand so finished games remain reproducible and hands cannot overwrite each other's state.

## Start hands

The table mode uses North and South as the two human seats; East and West are robots. `new` starts one hand and advances the robots until one human seat has a turn:

```sh
text-game new "$DIR/hand-1.json" --seed 111 --system sayc   # DIR is the temporary directory
```

Supported systems are `sheets`, `sayc`, and `two-over-one`. Use a user-provided seed when requested; otherwise allow the binary to choose a random seed. For several hands, create one table per hand and use distinct seeds. If a base seed was requested, use consecutive seeds beginning there and report the seeds used.

## Assign and coordinate the players

For each hand, start two playing agents, one assigned only to North and one only to South. Give both the binary path and that hand's table path. Instruct each agent to:

- Use only `show TABLE --seat north|south --wait --timeout N` to inspect their seat's current view, with N (seconds) below their shell tool's command limit. If it exits with code 2 or the status says `Timed out`, nobody has moved yet: run it again.
- Do not open or parse the table JSON: it contains every hand. So does the seed, which `new` prints and the other commands print only when the hand is over: never run `text-game` with it.
- Make a considered bridge call or card choice from the visible hand, auction, legal options, advice, and play history. Follow the CLI's declarer prompt: declarer acts for dummy, using the declarer's assigned seat with `act`.
- Run `act TABLE --seat their-seat --after N MOVE` only when the status says it is their move, with N from the status line (`(--after N)`), so that a retry after lost output is refused and not made twice. Calls include `P`, `X`, `XX`, `1C`, `2H`, and `3NT`; cards include `AS`, `TH`/`10H`, and `4C`.
- Never probe with `act` to find out which cards or calls are legal: a legal one is played for real and cannot be taken back. Read the legal options from the `show` output instead (the `Legal calls:` and `Legal cards from …:` lines). The CLI refuses an illegal move without saying why, so when one is refused, look at `show` again.
- Repeat `show --wait` and `act` until the hand is over, or until the status says `You are dummy`: the declarer plays dummy's cards, so dummy's agent is done then. Then report their calls/plays, any interface errors, and the visible result.

The `act` command locks the table while changing it, so the two seat agents can wait and act independently. Keep one agent per seat and never ask a coordinator to supply either player's moves. For multiple hands, the same pair can play each table in sequence, or separate pairs can play independent tables concurrently. Avoid concurrent `act` calls on the same table; if a turn conflict is reported, re-run `show --wait` and act only on the current turn.

## Report

Say whether the play model was fetched. Summarize each hand with its seed, auction, contract/declarer, tricks and score. Mention any illegal move, refused action, crash, or mismatch between visible advice and the hand. The final result view reveals all hands, so do not show it to a player agent before that hand is finished. Leave the temporary table files available when they help reproduce an issue; do not copy their full contents into the response.
