# Cost of the runs

One line for each run: label, boards, advice, sessions, tokens and tool calls (from the Agent tool's report of each subagent: its context, so cached reads are counted), and the laptop's Claude Pro meters (5-hour / weekly) around the group of runs. Players are subagents started by the laptop session; commit 5d49563.

| run | boards | advice | sessions | subagent tokens | tool calls | notes |
|---|---|---|---|---|---|---|
| 20261222-haiku-none | 2 | none | 8 | 724k | 238 | |
| 20261222-haiku-full | 2 | full | 8 | 696k | 204 | |
| 20261222-sonnet-low-none | 2 | none | 8 | 590k | 141 | Sonnet, low effort |
| 20261222-sonnet-low-full | 2 | full | 9 | 664k | 142 | one West player stopped one card early and was restarted |

A session is 60k tokens at the least (a player who is dummy or whose side passes out: 4 to 9 tool calls) and 125k at the most, 80k on average for a player who plays a hand, 30 or so tool calls. Almost all of it is the instructions and tools that the subagent starts with, and the history that it reads again with every call.

The four runs together moved the laptop's Claude Pro meters from 39% to 55% of the 5-hour allowance and from 32% to 34% of the weekly one (the rest of that session's own work is in the same figures, and they are whole percents). So the 5-hour allowance, not the weekly one, limits how fast runs can go: about one 2-board run for each 4 points of it.

## Stage 1 (8 boards each, 32 players a run, commit 0ffd0d7)

Meters are the laptop's Claude Pro 5-hour / weekly percentages, read between runs (whole percents, and they include this session's own work).

| run | advice | meters before → after | notes |
|---|---|---|---|
| 20261222-screen-haiku-none | none | 2% / 35% → 16% / 37% | Haiku |
| 20261222-screen-haiku-full | full | 16% / 37% → about 34% / 40% | overlapped with the start of Sonnet low |
| 20261222-screen-sonnet-low-none, -full | none, full | → 65% / 44% | the two runs together, with Haiku `full` finishing |
| 20261222-screen-sonnet-high-none | none | 65% / 44% → 99% / 48% | one run at high effort took about 34 points of the 5-hour allowance |

The weekly allowance is not the limit: stage 1 so far is 13 points of it. The 5-hour allowance is, and Sonnet at high effort costs about twice what Sonnet at low effort does. Sonnet (high) with advice and both Opus runs wait for the reset at 07:50Z on 2026-12-23.

| 20261222-screen-opus-medium-none | none | 2% / 49% → 38% / 53% | Opus at medium effort; 1 restart |
| 20261222-screen-opus-medium-full | full | 38% / 53% → 74% / 58% | 2 restarts (a player that stopped before moving, and a stuck one) |

Opus at medium effort cost about the same 5-hour allowance as Sonnet at high effort (about 18 to 36 points a run; the second figure includes this session's own work while it waited). Sonnet (high) with advice was not run: it would not fit in the 5-hour window that is left.

## Stage 0 (Terra medium, commit 5d49563)

**These two runs cannot be compared with any others.** Their binaries were built without the play model (`"play_model": false` in `results.jsonl`), so Terra's opponents and the baseline were robots that play the cards by searching. They say only that the prompt and the harness work. Terra's pilot has to be played again.

| run | boards | advice | sessions | subagent tokens | tool calls | notes |
|---|---|---|---|---|---|---|
| 20261222-terra-medium-none | 2 | none | 8 | unavailable | unavailable | Plus allowance not exposed by harness |
| 20261222-terra-medium-full | 2 | full | 8 | unavailable | unavailable | Plus allowance not exposed by harness |

## Stage 2 (Claude, 64-board runs in batches of 8, commit 1be5611)

Opus 5.6 players are subagents of an Opus 5.6 session, 8 at a time (2 boards). Meters are the Claude Pro 5-hour / weekly percentages around the batch, and include the orchestrating session's own work.

| run | boards | advice | sessions | subagent tokens | tool calls | meters before → after | notes |
|---|---|---|---|---|---|---|---|
| 20261223-opus-5.6-high | 1–8 | none | 32 | 2,395k | 538 | 6% / 72% → 44% / 77% | no restarts or timeouts, 1 failed command (a wrong `--after`) |
| 20261223-opus-5.6-xhigh | 1–8 | none | 35 | 2,751k (without the 3 stopped players) | 530 (the same) | 44% / 77% → 79% / 81% (boards 1–4), 2% / 84% → 31% / 88% (boards 5–8) | 15 timed-out waits; 3 restarts on board 3, after the login expired; the meters include a coding session on the same account |
| 20261223-opus-5.6-medium | 1–8 | none | 32 | 2,299k | 497 | 31% / 88% → 64% / 92% | 3 failed commands (each a stale `--after`); two players wrote a helper script under the same name in the shared scratchpad, with no harm to either table |
| 20261223-opus-5.6-low | 1–8 | none | 32 | 2,329k | 494 | 5% / 1% → 63% / 9% | after the reset of 24 December, by a fresh session; the meters include the Sonnet session that ran at the same time; 3 failed commands (each a wrong `--after`) |
| 20261223-opus-5.6-medium | 9–16 | none | 32 | 2,401k | 532 | 63% / 9% → 93% / 13% (boards 9–12), 11% / 15% → 47% / 20% (boards 13–16) | 4 failed commands; from board 11 on the players of these boards were also told to put their board, side and seat in the file name of a helper script, because on boards 9 and 10 two players had written the same `g.sh`: one saw a hand at the other's table, where it had no seat, and its one move there was refused, so neither table was harmed |
| 20261223-opus-5.6-high | 9–16 | none | 32 | 2,506k | 560 | 47% / 20% → 90% / 26% (boards 9–14), 2% / 27% → 21% / 30% (boards 15–16) | the players of these boards were also told to put their board, side and seat in the file name of a helper script; 3 failed commands (each a wrong `--after`); East of b014-ew chose cards with a double-dummy solver that it wrote |
| 20261223-opus-5.6-xhigh | 9–16 | none | 32 | 3,091k | 753 | 21% / 30% → 59% / 35% (boards 9–12), 70% / 36% → 97% / 40% (boards 13–14), 3% / 41% → 29% / 44% (boards 15–16) | the players of these boards were also told to put their board, side and seat in the file name of a helper script; 39 timed-out waits; 1 failed command (`--help`); 14 of the 32 players used a double-dummy solver on deals of the unseen cards, see below |
| 20261223-opus-5.6-medium | 17–24 | none | 32 | 2,336k | 517 | 29% / 44% → 67% / 49% | the players of these boards were also told to put their board, side and seat in the file name of a helper script; 2 timed-out waits; 6 failed commands (each a wrong `--after`); West of b018-ew used a solver of its own |
| 20261223-opus-5.6-high | 17–24 | none | 32 | 2,419k | 517 | 67% / 49% → 90% / 52% (boards 17–20), 3% / 54% → 27% / 57% (boards 21–24) | the players of these boards were also told to put their board, side and seat in the file name of a helper script; 5 failed commands (4 wrong `--after`, 1 card led too early); South of b022-ns used a solver of its own |
| 20261223-opus-5.6-xhigh | 17–24 | none | 36 | 2,844k (without the 4 stopped players) | 628 (the same) | 27% / 57% → 90% / 65% (boards 17–22), 5% / 67% → 23% / 70% (boards 23–24) | the players of these boards were also told to put their board, side and seat in the file name of a helper script; on boards 23 and 24 also that they may use a solver of their own but not read this project's source; 9 timed-out waits; 4 restarts on boards 21 and 22, after the app restarted; solvers in 9 of the 32 seats, see below |
| 20261223-opus-5.6-medium | 25–32 | none | 32 | 2,454k | 564 | 23% / 70% → 33% / 71% (boards 25–26), 26% / 77% → 34% / 78% (27–28), 54% / 81% → 63% / 82% (29–30), 73% / 83% → 85% / 85% (31–32) | the players of these boards were also told to put their board, side and seat in the file name of a helper script and not to read this project's source; on boards 25 and 26 also that they may use a solver of their own; 10 timed-out waits; 4 failed commands (each a wrong `--after`); solvers in 5 of the 32 seats, see below |
| 20261223-opus-5.6-high | 25–32 | none | 32 | 2,523k | 570 | 15% / 76% → 26% / 77% (boards 25–26), 34% / 78% → 42% / 79% (27–28), 63% / 82% → 73% / 83% (29–30), 0% / 87% → 14% / 88% (31–32) | the players of these boards were also told to put their board, side and seat in the file name of a helper script and not to read this project's source; 4 failed commands (2 wrong `--after`, 1 `act` without a move, 1 card from the wrong hand); solvers in 3 of the 32 seats, see below |
| 20261223-opus-5.6-xhigh | 25–32 | none | 32 | 3,120k | 725 | 33% / 71% → 52% / 73% (boards 25–26), 42% / 79% → 54% / 81% (27–28), 14% / 88% → 47% / 93% (29–32) | the players of these boards were also told to put their board, side and seat in the file name of a helper script and not to read this project's source; on boards 25 and 26 also that they may use a solver of their own; 44 timed-out waits; solvers in 16 of the 32 seats, see below |

The meters cannot compare these runs, because of that coding session, so this counts the tokens in the players' transcripts (each API message once, the stopped players included):

| run | output | written to cache | read from cache |
|---|---|---|---|
| 20261223-opus-5.6-medium | 214k | 1,472k | 32.6M |
| 20261223-opus-5.6-low | 173k | 1,502k | 32.9M |
| 20261223-opus-5.6-high | 273k | 1,568k | 36.3M |
| 20261223-opus-5.6-xhigh | 640k | 2,291k | 42.2M |
| 20261223-opus-5.6-medium, boards 9–16 | 240k | 1,780k | 35.4M |
| 20261223-opus-5.6-high, boards 9–16 | 336k | 1,885k | 38.5M |
| 20261223-opus-5.6-xhigh, boards 9–16 | 722k | 3,181k | 61.5M |
| 20261223-opus-5.6-medium, boards 17–24 | 187k | 1,509k | 34.8M |
| 20261223-opus-5.6-high, boards 17–24 | 241k | 1,798k | 35.0M |
| 20261223-opus-5.6-xhigh, boards 17–24 | 616k | 2,569k | 55.7M |
| 20261223-opus-5.6-medium, boards 25–32 | 209k | 1,662k | 40.0M |
| 20261223-opus-5.6-high, boards 25–32 | 244k | 2,125k | 39.9M |
| 20261223-opus-5.6-xhigh, boards 25–32 | 667k | 2,324k | 60.5M |

The meters of boards 9 on may include the Sonnet session, which used the same account.

**Solvers and the robots' source.** The players' prompt does not say whether a player may write programs to choose calls or cards, or read this repository. On 24 December David decided that solvers are allowed and that reading this project's source is not (see `PLAN.md`); the tables played before that stand.
At `xhigh` 14 of the 32 players of boards 9 to 16 dealt the unseen cards at random and solved the deals double dummy, with a solver of their own or this repository's `bridge-solver`: b009-ns north, b010-ns south, b010-ew west, b011-ns north, b011-ew east, b012-ns south, b012-ew west, b013-ew west (for one bid only), b014-ns north, b014-ns south, b015-ns north, b015-ew west, b016-ns north and b016-ew west.
At `high` one of 32 did on boards 9 to 16 (b014-ew east), and at `medium` none.
North of b014-ns at `xhigh` also read the robots' rules for opening leads (`robot/src/ai/opening_lead.rs`) and placed East's hearts by them, and North of b015-ns looked up the takeout double in `robot/src/ai/sayc.rs`.
Five read the source of `bridge-solver` and of the card types, to build their solver on them: b011-ns north (who also searched `robot/src/ai/datagen.rs` for how it calls the solver), b011-ew east, b012-ns south, b014-ns north and b016-ns north. So six of the 32 read some of the source at `xhigh`, and none at `medium` or `high`, nor at `low` on boards 1 to 8. The session that ordered these runs searched the tool calls of the players of the other levels' boards 1 to 8 and of the Sonnet players by keyword, and found none that read the source.
On boards 17 to 24 solvers were used in 9 of the 32 seats at `xhigh` (b017-ew west, b018-ew east, b019-ns south, b021-ew west, b022-ew west, b022-ns south, b024-ns north, b024-ns south and b024-ew east), and in one each at `high` (b022-ns south) and `medium` (b018-ew west).
The first West of b021-ew and of b022-ew read the source of `bridge-solver` and built on it, before the rule; both were stopped by the restart of the app, and the players who replaced them read none. Nobody else read the source on these boards. The players of boards 21 and 22 were told the rule in the middle of the hand, if they were still playing, and those from board 23 on in their start prompt.
**The start prompt changed again after board 26.** On boards 23 and 24 at `xhigh`, and 25 and 26 at `medium` and `xhigh`, it told the players that they may write and run a solver of their own. Many more did: 4 of 8 at `medium` on boards 25 and 26 (b025-ns north, b025-ns south, b025-ew east and b026-ew west), against 1 of 64 on boards 9 to 24, and at `xhigh` all of 8 but b026-ew east. David then chose to leave solvers out of the prompt, though they stay allowed: the players of boards 25 to 32 at `high`, and 27 to 32 at `medium` and `xhigh`, were told only not to read the source. Boards 25 and 26 at `medium` and `xhigh` were therefore played with another prompt than the rest of their round, and than the same boards at `high`.
With that last prompt, solvers were used in 1 of 24 seats at `medium` (b029-ew east), 3 of 32 at `high` (b025-ns south, b025-ew west and b029-ew east) and 9 of 24 at `xhigh` (b027-ns north, b029-ns north, b029-ew east, b029-ew west, b030-ns south, b030-ew east, b031-ns south, b031-ew east and b031-ew west).
None of the 96 players of boards 25 to 32 read the source.
No player was found to have read a table file or a seed, though some deleted their programs. So the `xhigh` score is partly that of Opus with a solver.

## Sonnet 5.6, boards 1 to 8 (commit 1be5611)

Players are subagents of a Sonnet 5.6 session, 8 at a time. Meters are the Claude Pro 5-hour / weekly percentages around the run and include the orchestrating session's own work. Tokens are counted from the players' transcripts (each API message once).

| run | sessions | tool calls | output | written to cache | read from cache | meters before → after | notes |
|---|---|---|---|---|---|---|---|
| 20261223-sonnet-5.6-low | 32 | 540 | 178k | 1,577k | 37.6M | 67% / 93% → 90% / 96% | no restarts, timeouts or failed commands |
| 20261223-sonnet-5.6-high | 38 (6 restarts) | 621 | 450k | 2,058k | 42.8M | two parts: 93% → 99% weekly before the weekly limit, then 0% / 0% → 58% / 8% (5-hour / weekly) after the reset | weekly limit stopped six players on boards 3 and 4; 1 failed command; two players (South, boards 2 and 7) wrote their own double-dummy solvers |
| 20261223-sonnet-5.6-xhigh | 32 | 895 | 888k | 2,621k | 51.9M | 58% / 8% → 96% / 13% (boards 1, 2), 2% / 14% → 87% / 25% (boards 3 to 7), 93% / 26% → 100% / 27% (board 8) (5-hour / weekly) | no restarts or failed commands; 4 timed-out waits; boards 3 to 8 were started with one more sentence in the prompt (put board, side and seat in the name of a helper script); three players (South board 3, West board 5, South board 7) wrote their own analysis or double-dummy scripts |

## Sonnet 5.6, boards 9 to 32, `low` and `high` (commit 1be5611)

The two runs above, extended to all 32 boards on 2026-12-28 with the same binaries. Players are subagents of one Sonnet 5.6 session with no model named and the run's effort (the first ones' transcripts say `claude-sonnet-5-6`, and so do all the others), 8 at a time. Each start message forbade reading the project's source and did not mention solvers. `xhigh` was not played.

| run | sessions | tool calls | output | written to cache | read from cache | notes |
|---|---|---|---|---|---|---|
| 20261223-sonnet-5.6-low, boards 9 to 32 | 97 (1 restart) | 1,804 | 574k | 5,695k | 128.9M | South on board 28 stopped in mid-hand, saying it was done, and was started again; one player (East, board 9) wrote its own solver |
| 20261223-sonnet-5.6-high, boards 9 to 32 | 96 | 1,850 | 1,526k | 6,990k | 143.1M | 3 timed-out waits, no failed commands; six players (East, boards 9 and 29; West, boards 11, 15, 18 and 21) wrote their own solvers or analysis scripts |

Meters: the runs stopped twice for the 5-hour limit. A group of 16 players (8 boards at one effort) took very roughly 20 to 30 points of the 5-hour limit at `low` and 33 to 47 at `high`. The weekly meter went from 6% to 40% over the whole session, which includes the orchestrating session and any other use of the account in that time.

Checked in every player's transcript (193): the model; no reading of the project's source, of a table file or of another player's prompt or script; no `--seed`; only its own `--seat`, and no output showing another seat's hand. These are pattern searches, not a reading of the transcripts; the scripts the players wrote read only one another's versions by the same player.

All runs that have played the 32 boards are compared in `20261228-sonnet-opus-and-codex-32-boards.md`.
