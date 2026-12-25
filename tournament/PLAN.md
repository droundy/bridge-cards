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
| Claude | the laptop session ("Simplification", subagents) | Haiku 5.5 (there is no 5.6 Haiku); Sonnet 5.6 at low and at high effort; Opus 5.6 at medium, high, `xhigh` and `max` (the 5.5 models played the first screens, below) |
| OpenAI | Bridge desktop (Codex) | GPT-6.1 Terra at medium; GPT-6.2 Sol at low and at high; GPT-6.3 Astra at medium |

API prices (secondary sources, per million tokens in / out): Terra $1 / $5, Sol $2 / $10, Astra $8 / $40. A Plus subscription is flat-rate, so they only say how fast each model should use the allowance. No Fable.

Anthropic has a Christmas promotion (double the tokens, and a reset, until Christmas), so the Claude stages should be run before the 25th. The OpenAI stages have no such deadline.

## Stages

Stop after each stage, write what was learned into this file, and size the next stage from it. Spend at most about 40% of a weekly allowance for each family on stages 1 and 2.

0. **Pilot** (about 16 player sessions for each configuration): boards 1 and 2, `--boards 2`, advice `none` and `full`, one cheap configuration for each family (Haiku and Terra), plus Sonnet at low effort. It checks the prompt and the harness, and measures what a session costs (below). Read every player's reply.
1. **Screen**: boards 1 to 8 for every configuration above, with `none` (about 32 sessions a run, 8 runs in all; the `full` runs that were already done are kept as data). Eight boards give about ±3 IMPs a board, so only large gaps between models show. This is for goals 2 and 3. A model is useful as a reviewer of the robots' play (goal 2) if it scores near the robots or better, rarely makes a refused or confused move, and its replies make sense; then ask it to review the robots' play on the boards where it did much better.
2. **Focus**: the best players over all 64 boards, in priority order (see "Stage 2 (decided 23 December)"). This is for goal 4 and for the question of whether any model outplays the robots.

If a stage costs too much, use fewer boards, or play one side of each board (`--sides ns`, half the sessions).

## What to measure

For every run: the number of sessions and tool calls, the time, and the allowance used. Claude: the token counts that the Agent tool reports for each subagent, and `get_usage` before and after. Codex: the token usage that `codex exec --json` or `/status` reports, before and after. Write one line a run in `tournament/results/usage.md` (label, boards, advice, sessions, tokens, percent of the 5-hour and weekly allowances).

## How to run one

Follow the `bridge-tournament` skill. Build the binaries from the commit that all runs share (the tip of `main`, which has the advice levels, the personas and the judgement in place of the contract rules; the commit goes in each run's `manifest.json`), with the play model fetched and checked (`./fetch-play-model.sh`: without it the robots play at random). Name a run `YYYYMMDD-model-effort-advice` in `~/bridge-tournaments` on the machine that runs it, and use `--label model-effort --harness claude-code|codex`.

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

## Stage 1 findings (Claude, 22 and 23 December)

Boards 1 to 8, commit `0ffd0d7`, 32 players a run, the numbers in IMPs a deal against the robots (NS + EW, standard error in brackets). `tournament/results/20261222-screen-*` has the reports.

| configuration | no advice | full advice |
|---|---|---|
| Haiku 5.5 | −9.88 (1.66) | −6.38 (2.04) |
| Sonnet 5.5, low effort | −3.88 (3.21) | −5.38 (2.08) |
| Sonnet 5.5, high effort | −5.00 (1.79) | not run |
| Opus 5.5, medium effort | −2.38 (2.51) | −1.75 (2.27) |

- **Haiku is the weakest**, clearly: 4.9 IMPs a deal behind Sonnet high (standard error 1.6) and 7.5 behind Opus (2.75). Sonnet at either effort and Opus cannot be told apart on 8 deals (the gaps are 1 to 3 IMPs a deal with errors of 2.3 to 3.9), though Opus is nearest the robots. No configuration beat the robots on average, and the robots also count every deal as not vulnerable, so they are weaker than they will be.
- **High effort did not help Sonnet**: +1.1 IMPs a deal for low over high (standard error 3.9), for about twice the allowance.
- **The advice made no clear difference**: none minus full is −3.5 for Haiku (2.0), +1.5 for Sonnet low (2.3) and −0.6 for Opus (2.5). That is why the advice is out of the tournament (see below).
- **What the players said of the advice** (the feedback line of this stage): mostly "neutral", and sometimes "helped". The problems they named are in `ADVICE-BUGS.md`: a 2C (22+) suggestion on 21 points, a Pass over 4H that missed a slam, "no bid fits" over 3S, a 4H described as four hearts when the bidder held three, a 2C overcall and a later 3C made with five clubs under a text that said 6+, and "about 8%" for a 3S that was doubled and made. One player chose a penalty double over the advice's 3NT, and it did worse.
- **Players used Blackwood and RKCB**, and one slam was lost because two partners read a 5D response in different ways, which is a thing the robots do not suffer from.
- **Output notes** from several players: `show` sometimes prints the same position twice, "This trick" sometimes lists the previous trick's cards, and after the last card the status can still say that it is waiting, with no final screen. None stopped a hand.
- **Reliability**: Opus without advice had 33 starts (one restart of a player that stopped after 2 tool calls, before its move), 3 timed-out waits and 1 failed command; Opus with advice 34 starts (2 restarts, one of a stuck seat), 12 timed-out waits and no failed commands. No player opened a table file in the transcripts that were read.
- **Cost**: the 5-hour allowance limits the pace, not the weekly one (stage 1 used 23 points of the weekly allowance, 35% to 58%, over seven runs). About 14 points of the 5-hour allowance for Haiku, 15 for Sonnet low, 34 for Sonnet high and 18 for Opus medium (36 for Opus with advice, which includes this session's own work while it waited). I started 32 players of a run at once and overlapped two runs at first, and that took the meter from 2% to 99%; one run at a time, with the meter read between runs, kept it under 75%. `tournament/results/usage.md` has the figures.

## Personas as entries (decided 23 December)

The twelve personas of PR 121 (`robot/src/compare/people.rs`: robots with names, each counting their hand for a few points more or less than it is worth, and playing the cards a little loosely) enter the tournament as players, against the same standard robots as the AI models, on the same boards. They cost no tokens, and they give the models' scores a scale and an estimate of how much of a score is luck.

- **An entry** is one persona in both seats of the pair, as a model is (so `persona-dana` is Dana and Dana), playing both sides of every board against the standard robots. Its table is made, played and scored like a model's: `tournament score` and `tournament compare` read it as one more run, with `--harness robot` and a label such as `persona-dana`, so IMPs are against the robots' result on the same board and side.
- **Not as opponents or partners** of the models: that would change what the finished runs measured.
- **Bidding is SAYC** whatever system the persona likes (the opponents have to read the calls), with the persona's aggression. **Play** is `LoosePlay` at the temperature of PR 121 (0.05), drawn from a seed of the board, the side and a replay number.
- **The looseness adds noise**, so a persona's score on a board is the average of several replays (8 to start with), and the report gives the spread of the replays as well as the standard error across boards.
- **Two checks that cost nothing**: Stella (no aggression) with the temperature at 0 must score exactly 0 on every board, which shows that the harness reproduces the robots; and a table with an aggression of 0 must bid the same as the table without one on every board of the run.
- **The commit.** The finished runs are at `0ffd0d7`, before PR 117 (the judgement in place of the contract rules) and PR 121, and both change `compete.rs` and `invites.rs`. For the personas to be comparable with them, build from `0ffd0d7` plus PR 121's persona code alone, after the second check. When PR 117 or PR 114 (vulnerability in the judgement) changes the robots, the baseline and every run are scored again.
- **Boards.** The 8 boards of the screen first, so that they can be set beside the models. The persona runs cost only processor time, so then 16 and the 64 of `boards-v1.txt`, which also shows how far the personas spread (PR 121's own figures suggest about ±1 IMP a deal from the robots, small beside the models' −2 to −10 and their errors of 2 to 3 over 8 deals, so they may be a reference point and not a way to tell models apart).
- **What it is for:** goal 3 (a ranking that has named people in it, and the models among them) and the luck of a score; and for goal 4, the same entries beside human results on the same boards.
- **Later, not now:** the tables of the models and the personas can join the field that PR 115 and PR 116 build ("How did other tables do?"). The tables hold every hand, so they could be shown only after someone has played the board.
- **Build**: a way to make and play a table with persona robots in the pair's seats (for instance `tournament persona RUN --persona dana --replays 8`, which writes tables that `score` reads as it does for the models). Bridge desktop wrote PR 121 and knows `Comparison` and `LoosePlay`.

## Personas findings (Bridge desktop, 23 December)

`tournament/results/20261223-personas.md` has the table. All 12 personas played boards 1 to 64 (and so 8 and 16) against the robots; the code is in this pull request (the runs were made at `1cc9b41` = `0ffd0d7` + PR 121 + `tournament persona`). Stella at temperature 0 scores 0 on all 128 tables, and aggression 0 bids exactly as no aggression on all 64 boards (a test now).

- **The personas are close to the robots**: −0.86 to +0.62 IMPs a deal over 64 boards (standard errors 0.3 to 0.7), the bold ahead and the careful behind, and none 2 standard errors from the robots. Over 8 boards they are at −0.70 to +0.92, and Tim is first over 8 and last over 64, so 8 boards rank nothing.
- **The luck of loose card play alone** is a standard deviation of 3 to 4.7 IMPs for a deal played once: 1.1 to 1.6 IMPs a deal over 8 boards, 0.4 to 0.6 over 64. This is the least that a score over 8 boards can be off by luck, and it fits the standard errors of 1.7 to 3.2 that the models had.
- **Against the personas' −0.70 to +0.92 on the same 8 boards**, the models are at −1.75 to −9.88. Haiku (both advice levels), Sonnet low with advice and Sonnet high are more than 2 standard errors below Stella; Sonnet low without advice and Opus (both) are not. So the screen separates Haiku and Sonnet high from the robots, and does not separate Opus or Sonnet low.

## Robots changed: PR 117 (23 December)

PR 117 (the judgement in place of the contract rules) is in `main`, and this branch has merged it (`e1d3a2e`). The robots now bid differently from the build of the finished runs (`0ffd0d7`, and `1cc9b41` for the personas): Stella at temperature 0 still scores exactly 0 on all 64 boards and the aggression test passes, but the robots' own result on the same board and side differs at 14 of 128 tables (7 of the 64 deals; boards 3 and 4 are among the first 8) from the committed persona runs' baselines.

- **Every run that is compared must be built from one commit of `main`**, with the play model fetched. `tournament compare` says when the robots' own scores differ between runs ("the robots' own scores differ"); do not compare such runs.
- **The finished model runs (stage 0 and 1, at `0ffd0d7`) are against the old robots**, as opponents and as the baseline, so they are not comparable with a run from this commit. Re-scoring them against a new baseline would not help, since their opponents' calls were the old robots'. They stay as the record of the first screen; the stage 1 figures above show the old robots' scale only.
- **The persona runs cost no tokens**, so they are played again from this commit (`tournament persona RUN --persona NAME --boards 64`), and the model runs that the plan wants (stage 1 for the OpenAI configurations, the Claude stage 2) start from this commit as well. The Claude configurations whose 8-board screen is to stay a point of comparison have to be played again (about 14 to 34 points of the 5-hour allowance each, see `usage.md`), which David decides.
- **The Claude models are the 5.6 ones** (changed 23 December): Sonnet and Opus 5.6 (`claude-sonnet-5-6`, `claude-opus-5-6`), and Haiku 5.5, at the efforts of the table above. The stage 0 and 1 figures are for 5.5, so with the new robots and the new models nothing from them carries over, and they are a record only. Name each run with the model's version in its label (such as `opus-5.6-medium`), and give players the full model ID: on 23 December the subagent alias `opus` gave `claude-opus-5-5`, and a run of the wrong version cannot be told from the right one afterwards.

## Stage 2 (decided 23 December)

The question is whether any available model can outplay the robots, so high efforts come first.

- **Each run is set up over all 64 boards** (`--boards 64`) and played in batches of 8, in board order, so the first batch is its screen and a later batch adds to the same run. `tournament score` counts the deals whose tables are all finished.
- **Priority order (Claude):** Opus 5.6 at high effort, then at `xhigh`, then at `max`, each on boards 1 to 8. After that, the runs that look as if they could beat the robots go on over more of the 64 boards, the best first. Lower efforts and the cheaper models follow if the allowance is left.
- **Pacing:** one run at a time, a few tables at a time, and read the usage meter between them. On 23 December the weekly Claude allowance stood at 71% (reset 28 December), so 64 boards at high effort do not fit before the reset.
- Eight deals give errors of 2 to 3 IMPs a deal, so the first batch only shows whether a model is far from the robots. It takes 64 boards to see a gap of 1.5 to 2 IMPs.

## Next rounds (decided 23 December, after boards 1 to 8)

Boards 1 to 8, Opus 5.6, IMPs a deal against the robots: `medium` +2.6, `high` +6.6, `xhigh` +5.75 (standard errors about 1.9), so the three cannot be told apart yet. David's choice: **more boards at these three levels** (`max` is left out for now).

- Go in rounds of 8 boards, each round at all three efforts (boards 9 to 16 at `medium`, `high` and `xhigh`, then 17 to 24, and so on), so that whenever it stops the three have played the same boards.
- Start after the weekly reset (28 December 05:00 UTC). A round has cost roughly 15 points of the weekly allowance by the meter, which also counted other work, so 64 boards take more than one week.
- The three run directories (`~/bridge-tournaments/20261223-opus-5.6-{medium,high,xhigh}`) are already set up over all 64 boards: play the prompts from `b009` on. Use the same binaries (`target/claude-tournament-main/release/`, built at `e1d3a2e`), even if `main` has moved on, such as by PR 114: a new build would change the robots and the boards could not be compared.
- **What a player may use (David, 24 December).** A player may write and run its own solver or other program to choose calls and cards. A player must not read this project's source: nothing in the repository, the robots' code included, whether in a checkout or on GitHub. Every player started after the rule is told in its start prompt not to read the source; the prompt does not mention solvers (David, 25 December), because the players who were told that they may write one did so far more often, and after each table the orchestrator searches the player's transcript for reads of the repository. Tables played before the rule are not replayed; `tournament/results/usage.md` names the players who used a solver or read the source.
- Give subagents no `model` parameter and run the orchestrator as `claude-opus-5-6`, checking one subagent's model first. A fresh orchestrator session is cheaper than one that carries the first round's history.
- **Also Sonnet 5.6 at `low`, `high` and `xhigh` effort, boards 1 to 8** (added 23 December), with the same binaries (`--boards 64`, so that they can go on later). The orchestrator must itself be `claude-sonnet-5-6` and give subagents no `model` parameter, since an alias may give 5.5; check one subagent's model first. On 5.5 the same boards took about 15 points of the 5-hour allowance at `low` and 34 at `high`; `xhigh` has not been measured for Sonnet (for Opus 5.6 it used 2.3 times the output tokens of `high`).
