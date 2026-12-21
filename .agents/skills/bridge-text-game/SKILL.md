---
name: bridge-text-game
description: Run one or more bridge hands with separate North and South agents using the repository's text-game binary, against robot East and West. Use when the user asks agents to play, exercise, or inspect hands with this CLI.
---

# Bridge text game

Use the repository's `robot` `text-game` binary to run real bridge hands. By default, assign one playing agent to North and another to South; the binary controls East and West. The two player agents must make the calls and card plays themselves through the CLI.

## Locate and build the binary

1. Inspect the current worktree and repository guidance. Find `robot/src/bin/text-game.rs` and read its adjacent usage docs (`TEXT-GAME.md`, when present). The feature may be in a PR worktree rather than the user's current checkout; use the already available PR worktree if appropriate. Do not switch or overwrite a dirty worktree.
2. If the binary has not been built in the selected checkout, build it with `cargo build --release -p robot --bin text-game`. Use the matching `target/release/text-game` from that checkout. A debug `cargo run -p robot --bin text-game -- ...` is also fine for a short session. If dependencies cannot be fetched in the sandbox, request the required command escalation.
3. Keep game files in a task-specific temporary directory. Use a separate table file per hand so finished games remain reproducible and hands cannot overwrite each other's state.

## Start hands

The table mode uses North and South as the two human seats; East and West are robots. `new` starts one hand and advances the robots until one human seat has a turn:

```sh
text-game new /tmp/bridge-game-1.json --seed 111 --system sayc
```

Supported systems are `sheets`, `sayc`, and `two-over-one`. Use a user-provided seed when requested; otherwise allow the binary to choose a random seed. For several hands, create one table per hand and use distinct seeds. If a base seed was requested, use consecutive seeds beginning there and report the seeds used.

## Assign and coordinate the players

For each hand, start two playing agents, one assigned only to North and one only to South. Give both the binary path and that hand's table path. Instruct each agent to:

- Use only `show TABLE --seat north|south --wait` to inspect their seat's current view. Do not open or parse the table JSON: it contains every hand.
- Make a considered bridge call or card choice from the visible hand, auction, legal options, advice, and play history. Follow the CLI's declarer prompt: declarer acts for dummy, using the declarer's assigned seat with `act`.
- Run `act TABLE --seat their-seat MOVE` only when the status says it is their move. Calls include `P`, `X`, `XX`, `1C`, `2H`, and `3NT`; cards include `AS`, `TH`/`10H`, and `4C`.
- Repeat `show --wait` and `act` until the hand is over, then report their calls/plays, any interface errors, and the visible result.

The `act` command locks the table while changing it, so the two seat agents can wait and act independently. Keep one agent per seat and never ask a coordinator to supply either player's moves. For multiple hands, the same pair can play each table in sequence, or separate pairs can play independent tables concurrently. Avoid concurrent `act` calls on the same table; if a turn conflict is reported, re-run `show --wait` and act only on the current turn.

## Report

Summarize each hand with its seed, auction, contract/declarer, tricks and score. Mention any illegal move, refused action, crash, or mismatch between visible advice and the hand. The final result view reveals all hands, so do not show it to a player agent before that hand is finished. Leave the temporary table files available when they help reproduce an issue; do not copy their full contents into the response.
