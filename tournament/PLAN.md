# Tournament plan (December 2026)

Results of the runs go into the same pull request as this plan, under `tournament/results/`.

## Goals

1. Check that the bidding advice reads well and helps, and list what to improve.
2. Find which models play well enough to be useful at finding flaws in the robots' play.
3. Give data for a fun comparison of AI models.
4. Give first data for showing people how they compare with AI players. Real data will come only from the few models that look interesting.

Every model plays with and without the advice, so that a model's own skill and the advice's effect can be told apart.

## Design

- Players are a pair of one model at one effort, playing against the robots (not each other), on the first boards of `boards-v1.txt`, both sides of each board (so four player sessions a board). All runs that are compared use the same boards, `--system sayc`, and one commit of the repository (the binaries are built from it, and `manifest.json` keeps it).
- Scoring is `tournament score` and `tournament compare` (see the `bridge-tournament` skill): IMPs per board, NS + EW, against the robots on the same board, with the standard error across boards. Differences between runs are paired by board.
- **Advice levels** (`--advice`, PR 119): `none` (the bare auction), `hover` (what each call made and each legal call means, as the page's tooltips), `short` (a line and the suggested call), `full` (all the advice, as plain text), and `html` (the page's snippet; only for checking formatting, not part of the tournament). The tournament compares `none` with `full` for every model, and adds `hover` for the finalists.
- Players' replies (at most 3 lines on advice that looked wrong) and the `technical.jsonl` events are the main evidence for goal 1. Read them, and for each run count how often a player made the suggested call and how those boards scored when it did not.

## Models and effort

| Family | Runs started by | Configurations |
|---|---|---|
| Claude | the laptop session ("Simplification", subagents) | Haiku 5.5; Sonnet 5.5 at low and at high effort; Opus 5.5 at medium |
| OpenAI | Bridge desktop (Codex) | GPT-6.1 Terra at medium; GPT-6.2 Sol at low and at high; GPT-6.3 Astra at medium |

API prices (secondary sources, per million tokens in / out): Terra $1 / $5, Sol $2 / $10, Astra $8 / $40. A Plus subscription is flat-rate, so they only say how fast each model should use the allowance. No Fable.

Anthropic has a Christmas promotion (double the tokens, and a reset, until Christmas), so the Claude stages should be run before the 25th. The OpenAI stages have no such deadline.

## Stages

Stop after each stage, write what was learned into this file, and size the next stage from it. Spend at most about 40% of a weekly allowance for each family on stages 1 and 2.

0. **Pilot** (about 16 player sessions for each configuration): boards 1 and 2, `--boards 2`, advice `none` and `full`, one cheap configuration for each family (Haiku and Terra), plus Sonnet at low effort. It checks the prompt and the harness, and measures what a session costs (below). Read every player's reply.
1. **Screen**: boards 1 to 8 for every configuration above, with `none` and `full` (about 32 sessions a run, 16 runs in all). Eight boards give about ±3 IMPs a board, so only large gaps between models show. This is for goals 2 and 3. A model is useful as a reviewer of the robots' play (goal 2) if it scores near the robots or better, rarely makes a refused or confused move, and its replies make sense; then ask it to review the robots' play on the boards where it did much better.
2. **Focus**: extend to boards 1 to 16 (`--offset 8 --boards 8` for the new ones) for the best configuration of each family and one cheap one, with `none`, `hover` and `full`. This is for goal 4 and for the advice (goal 1); the boards are the first of the sets that people will play (PRs 115 and 116).

If a stage costs too much, use fewer boards, or play one side of each board (`--sides ns`, half the sessions).

## What to measure

For every run: the number of sessions and tool calls, the time, and the allowance used. Claude: the token counts that the Agent tool reports for each subagent, and `get_usage` before and after. Codex: the token usage that `codex exec --json` or `/status` reports, before and after. Write one line a run in `tournament/results/usage.md` (label, boards, advice, sessions, tokens, percent of the 5-hour and weekly allowances).

## How to run one

Follow the `bridge-tournament` skill. Build the binaries from the commit that all runs share (until PR 119 is merged, from the `plain-advice` branch), with the play model fetched and checked (`./fetch-play-model.sh`: without it the robots play at random). Name a run `YYYYMMDD-model-effort-advice` in `~/bridge-tournaments` on the machine that runs it, and use `--label model-effort --harness claude-code|codex`.

- Claude: start the two players of a table together, as subagents, with the file's text as their whole prompt, the model and the effort that the label says.
- Codex: start each player however Codex starts agents, with the same rule (the prompt file is the whole prompt; both players of a table run at once; no one opens the table file). If it has no subagents, `codex exec -m MODEL -c model_reasoning_effort=EFFORT --sandbox workspace-write` with the prompt on its input should do (check `codex exec --help` for the flags). Keep every player's transcript, and look in them for anyone who read a table file.

After `tournament score RUN`, copy `report.md`, `results.jsonl`, `manifest.json` and `technical.jsonl` into `tournament/results/RUN/` in this branch (not the tables, which hold every hand, and not the transcripts), and push. The two machines' runs come together in this pull request; `tournament compare` needs the runs on one machine, so copy the run directories from the other.

## Notes

- The robots' judgement still counts every deal as not vulnerable (PR 114), so on vulnerable boards the robots are weaker than they will be; the baseline moves when they change, and the runs have to be scored again then.
- Add any new problem with the advice to `ADVICE-BUGS.md` as the skill says.
