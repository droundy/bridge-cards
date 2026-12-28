# Codex runs: Astra 6.3 and Sol 6.2, boards 1–32

A friend ran these with Codex CLI 0.180.0 and sent the results on 27 December.
The four `20261227-*` folders hold their manifests, reports, scores and technical logs as sent.
The comparison with the Opus runs is in [20261228-opus-and-codex-32-boards.md](20261228-opus-and-codex-32-boards.md).

## How they were run (from the friend's notes)

- Robots from `e1d3a2e`, SAYC, no advice for the players, the same 32 seeds.
- One fresh workspace and one prompt for each seat, both partners launched together.
- Web search, shell networking, project instructions and subagents were disabled.
- The prompt did not mention solvers, and said: "Never read this project's source or anything in its repository, including the robots' code, locally or online (including GitHub)."
- Their review of the commands found no reading of the project or of a table file, and no solver that compared calls, deals or lines of play; every session wrote helper code of some kind.
- `astra-medium` and `sol-high` went from 8 boards to 20 and then to 32 after interim results; `astra-high` and `astra-xhigh` were set to play all 32 from the start.

## Technical events

| run | launches | seats finished | wait timeouts | rejected commands |
|---|---|---|---|---|
| astra-medium | 128 | 128 | 0 | 1 |
| astra-high | 136 | 128 | 0 | 0 |
| astra-xhigh | 136 | 128 | 0 | 1 |
| sol-high | 130 | 128 | 2 | 1 |

On boards 11 and 12 a 403 response stopped a batch of 16 launches; no player in it had seen a hand or moved.
The seats were launched again with the same prompts, 8 at a time from then on.
A capacity error stopped one `sol-high` player on board 30, who was resumed on the same table.

## Recorded usage

| run | input tokens | of them cached | output tokens | of them reasoning |
|---|---|---|---|---|
| astra-medium | 31,056,457 | 29,895,626 | 105,788 | 18,805 |
| astra-high | 43,584,666 | 42,111,343 | 177,073 | 75,914 |
| astra-xhigh | 49,318,205 | 47,647,303 | 291,760 | 181,482 |
| sol-high | 46,117,453 | 44,741,256 | 135,907 | 39,337 |

## Checked here, and not

Checked, for all 256 tables: the robots' auction, contract and score equal ours on the same board and side; each score follows from its contract and tricks, and each IMP figure from the two scores; and each auction comes out the same when the players' calls are played again against our robot.

Not checked: the card play, which the results do not record, and whether the players kept the rules, which rests on the friend's review, since the transcripts were not sent.

The package's analysis, seat records, two-board Terra pilot and a proposed test of mentioning solvers are not copied here.
