# Tournament plan (December 2026)

Results of the runs go into the same pull request as this plan, under `tournament/results/`.

Who drives which family: the laptop session starts the Claude players as subagents; Bridge desktop, a Claude Code session on the desktop, starts the OpenAI players as `codex exec` processes (see "Codex players" in the `bridge-tournament` skill). A Codex session was tried first for stage 0 and left a player waiting 11 hours for a partner that it had not started, so the orchestrator is now independent of the model under test.

## Goals

1. ~~Check that the bidding advice reads well and helps, and list what to improve.~~ Dropped from the tournament on 23 December (see "Decision: no advice"); the advice problems that players noticed are in `ADVICE-BUGS.md`.
2. Find which models play well enough to be useful at finding flaws in the robots' play.
3. Give data for a fun comparison of AI models.
4. Give first data for showing people how they compare with AI players. Real data will come only from the few models that look interesting.

Every run plays with no advice (`--advice none`).

## Design

- Players are a pair of one model at one effort, playing against the robots (not each other), on the first boards of `boards-v1.txt`, both sides of each board (so four player sessions a board). All runs that are compared use the same boards, `--system sayc`, and one commit of the repository (the binaries are built from it, and `manifest.json` keeps it).
- Scoring is `tournament score` and `tournament compare` (see the `bridge-tournament` skill): IMPs per board, NS + EW, against the robots on the same board, with the standard error across boards. Differences between runs are paired by board.
- **Advice levels** (`--advice`, PR 119): `none` (the bare auction), `hover` (what each call made and each legal call means, as the page's tooltips), `short` (a line and the suggested call), `full` (all the advice, as plain text), and `html` (the page's snippet; only for checking formatting, not part of the tournament). The tournament uses `none` only (see "Decision: no advice"); the other levels stay in the tools.
- Players' replies (the one word `done`, and at most 3 lines on an error or confusing output) and the `technical.jsonl` events show whether the harness and the play worked. Read them.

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
1. **Screen**: boards 1 to 8 for every configuration above, with `none` (about 32 sessions a run, 8 runs in all; the `full` runs that were already done are kept as data). Eight boards give about ±3 IMPs a board, so only large gaps between models show. This is for goals 2 and 3. A model is useful as a reviewer of the robots' play (goal 2) if it scores near the robots or better, rarely makes a refused or confused move, and its replies make sense; then ask it to review the robots' play on the boards where it did much better.
2. **Focus**: the full set of 16 boards (`--boards 16`, one run for each setting, so that each setting is one manifest and one report) for the best configuration of each family and one cheap one, with `none`. This is for goal 4; the boards are the first of the sets that people will play (PRs 115 and 116). A 16-board run costs twice a screening run (64 sessions), and its first 8 boards are the screening run's boards, so `tournament compare` still pairs a focus run with the screen's. (`--offset 8 --boards 8` would also give boards 9 to 16 with their own vulnerability, since the harness numbers boards from their place in the set; that is cheaper, but it leaves two runs to put together.)

If a stage costs too much, use fewer boards, or play one side of each board (`--sides ns`, half the sessions).

## What to measure

For every run: the number of sessions and tool calls, the time, and the allowance used. Claude: the token counts that the Agent tool reports for each subagent, and `get_usage` before and after. Codex: the token usage that `codex exec --json` or `/status` reports, before and after. Write one line a run in `tournament/results/usage.md` (label, boards, advice, sessions, tokens, percent of the 5-hour and weekly allowances).

## How to run one

Follow the `bridge-tournament` skill. Build the binaries from the commit that all runs share (until PR 119 is merged, from the `plain-advice` branch), with the play model fetched and checked (`./fetch-play-model.sh`: without it the robots play at random). Name a run `YYYYMMDD-model-effort-advice` in `~/bridge-tournaments` on the machine that runs it, and use `--label model-effort --harness claude-code|codex`.

- Claude: start the two players of a table together, as subagents, with the file's text as their whole prompt, the model and the effort that the label says.
- Codex: a Claude Code session on the desktop starts each player as a `codex exec` process, with the same rule (the prompt file is the whole prompt; both players of a table run at once; no one opens the table file). See "Codex players" in the `bridge-tournament` skill. Keep every player's transcript, and look in them for anyone who read a table file.

After `tournament score RUN`, copy `report.md`, `results.jsonl`, `manifest.json` and `technical.jsonl` into `tournament/results/RUN/` in this branch (not the tables, which hold every hand, and not the transcripts), and push. The two machines' runs come together in this pull request; `tournament compare` needs the runs on one machine, so copy the run directories from the other.

## Notes

- The robots' judgement still counts every deal as not vulnerable (PR 114), so on vulnerable boards the robots are weaker than they will be; the baseline moves when they change, and the runs have to be scored again then.
- Add any new problem with the advice to `ADVICE-BUGS.md` as the skill says.

## Stage 0 findings (Claude, 22 December)

Haiku and Sonnet at low effort, boards 1 and 2, `none` and `full` advice (`tournament/results/`). The scores are 2 boards each, so they say nothing: per deal against the robots, Haiku −1.0 (`none`) and −6.0 (`full`), Sonnet low −5.5 and −6.0.

- **The harness works.** 33 player sessions (one restart), no timeouts or failed commands, nobody opened a table file. A table takes 2 to 5 minutes. Players run in the background as subagents of the laptop session; I gave each only "read the prompt file and follow it" (one Read call before the first move), since writing the 32 prompts into the calls would be costly and could be mistyped. The effect is the same for every run.
- **Cost is small.** About 80k tokens and 30 tool calls for a player of a whole hand, 60k for a dummy or a passed-out side; 600–700k tokens for a 2-board run, whatever the model. Four runs took about 2 points of the weekly Claude Pro allowance and 16 of the 5-hour one (the 5-hour allowance limits the speed: about 4 points for each 2-board run). An 8-board run is about 4 times as much. Sonnet at low effort was no more expensive than Haiku.
- **A player stopped early** (Sonnet, West, board 2 with `full`), saying "done" with one card left. `tournament status` showed it, and a restart from the same prompt finished the hand. Always check `status` after the players report, never take their "done" for it.
- **What the players say about the advice is almost nothing**: about half of the 33 said only "done", and the others added a line that mostly said there was no problem or noted the printed hands; none said whether the advice helped. The prompt asks for 3 lines only about errors. For goal 1 the `full` runs should ask for more, such as one line on whether the advice helped on each hand, and one on the advice that was wrong or hard to read. (A change to `tournament/prompt.md`; it must be the same for every run that is compared.)
- **Output notes from players:** after the hand ends, `show` and `act` print all four hands and the seed, which several noted because the prompt says never to reveal them (it is fine once the hand is over; the prompt could say so); every `show` prints the whole auction and play history again; one found that card counts looked inconsistent in mid-trick, and one that dummy's 3♣ was played while dummy's clubs were listed as "98" (probably the played card leaving the list); one that a `Waiting for` line came in a confusing order.
- **Tooling:** two runs of one label with different advice are both headed by the label in `tournament compare`, so give each run a label that includes the advice (such as `haiku-none`); `setup` records the commit of the directory that it is run from, not of the binary, so run it from a checkout at the commit of the binaries.
- **The OpenAI side has not started.**

## Decision: no advice (23 December)

The advice is out of the tournament. After 7 of the 8 stage 1 screens the two advice levels were within noise of each other for every model (Haiku −9.9 `none` and −6.4 `full` a deal, standard errors about 2; Sonnet low −3.9 and −5.4; Opus medium −2.4 and −1.8), and players mostly called the advice neutral. It added a second variable to every comparison, a feedback line to every prompt and a second run for each model, so each setting costs half as much now and there is room for more boards or models. Checking the quality of the advice is a separate process, outside the tournament; the problems that players noticed so far are in `ADVICE-BUGS.md`, and the stage 1 `full` runs are data for it. The finished `full` runs stay in `tournament/results/`, and `tournament compare` still reads them, since `--advice` is still a setting.
