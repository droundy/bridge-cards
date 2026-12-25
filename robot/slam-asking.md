# Asking for key cards by the judgement

The judgement (`compete.rs`) weighs slams but never asks before one: its
`Judged` entry covers passes, suit bids at every level, and notrump bids
from 1NT to 3NT and of a slam, but not 4NT or 5NT. Asking for aces exists
only in the contract rules (`rules/slam.rs`), and only in uncontested SAYC
and 2/1 auctions. This branch moves the ask to the judgement in every
system, with the answers in a scheme that each system chooses.

## Decisions (December 18, 2026)

- **Every system asks by the judgement.** The rules' Blackwood and Gerber
  (`rules::slam`) go once the judged ask covers the auctions they cover.
- **The answer scheme is the table's** (`asking::Scheme`):
  - plain Blackwood (`Aces`, for SAYC, as its booklet has it);
  - Roman key-card Blackwood 1430 (`KeyCards1430`, for 2/1 and Sheets);
  - 0314 (`KeyCards0314`).
  Each answers in the four steps above 4NT. The asker's own cards tell the
  counts of a step apart (1 from 4, 0 from 3).
- **The dealt judgement first**, as dealing can filter partner's hands by
  the answer each would give exactly. Told comes after: a told partner's
  key cards are a distribution, from its ace chances and the chance that it
  holds the king of trumps.

## How the judgement asks

- **When.** The judgement weighs 4NT where it weighs a slam in the agreed
  suit (`asking::agreed_suit`: the last suit that one of us has bid and the
  other has bid too), and where 4NT is above the contract that passing
  leaves.
- **What asking is worth.** Partner's dealt hands are grouped by the answer
  each would give. After each answer the asker places the contract that is
  best against that answer's hands, and 4NT's score is those best scores
  weighted by each answer's share of the hands. This is the value of the
  information, against bidding a game or a slam directly. Asking also
  forces the five level: an answer above five of the agreed suit leaves no
  sign-off there.
- **The answer.** It comes from the table's scheme, as a computed entry
  whose fits bound the key cards (and the queen of trumps) of each count
  that the step shows.
- **The placement.** After the answer, a situation of its own weighs five of
  the agreed suit (where it is still above the answer), six and seven of
  it, and 6NT and 7NT, against partner's hands that give that answer.
  Partner's answer is not a contract, so this is not the judgement's usual
  pass against bids. Partner then passes: the asker is captain.

## How it is built

- **The scheme is the table's.** Each ask is a convention that the
  judgement owns (`Convention::Judged`'s `options`), and says its scheme
  (`compete::asking::Asking`). The constructors
  `sheets_with`, `sayc_with` and `two_over_one_with` take it; `sheets()`,
  `sayc()` and `two_over_one()` pass each system's own, so `GameState.system`
  is unchanged. A table built with `None` never asks, which is what the
  match measures against.
- **4NT is the judgement's** where `compete::weighs` allows it: a standing
  contract below 4NT, an agreed suit, the table's scheme, partners dealt
  (not told), and not in response to partner's judged bid. The `Judged`
  entry's auctions take `4N$` only in a table that asks. The ask is forcing.
- **Its score** (`Situation::weigh_ask`): partner's dealt hands are grouped
  by `Scheme::step`. For each group, `weigh_continuations` scores five of the
  agreed suit (when the answer is not above it), six and seven of it, and
  6NT and 7NT against passing in the asker's situation, by the same
  `weigh_calls` that weighs its other calls. Lengths are not checked, as the
  suit is agreed. The ask scores the best of these for each group, weighted
  by the group's share. If no slam passes the judgement's usual pruning and
  the answer is above five of the suit, the slams are weighed unpruned, as
  the asker must bid one.
- **The answer** comes from the `Judged` entry: after the judgement's ask and
  a pass, it resolves each step's bid to a `Rule` with the scheme's fits
  (`compete::answering`).
- **The placement** is `Kind::Place`. The asker's situation weighs the
  continuations against its own dealt partners that give the answer
  (`weigh_placement`), so the asker places as it valued the ask. A
  continuation that the answer itself leaves is a pass.
- **Then partner passes** (`captained`).
- **Not yet covered:** opponents who bid or double over the ask or the
  answer; 5NT for kings; asking in uncontested SAYC and 2/1 auctions, where
  the rules' Blackwood still decides (step 5).

## Measured (December 18, 2026)

`match_asking_against_not` on 20,000 test deals of the data with the tricks
solved from before the lead (`TRICKS_DATA=target/slam-dd/dd-80k.jsonl`,
ordinary deals, the published deals solved again), each table against itself
without the ask: 85 auctions differ, and the asking team gains +0.0076 IMPs a
deal undoubled (standard error 0.0033) and +0.0044 doubled when two or more
down (0.0033); Sheets +0.003, SAYC +0.010, 2/1 +0.009. Of the 85:

- 24 ask over the opponents' game and stop in five of our suit where the
  other team passed it out at four: +158 IMPs.
- 28 reach the same small slam: 0.
- 3 bid a grand slam where the other team bid six: −42.
- The rest are a few deals each.

The ask is rare because the judgement decides little of a slam auction:
in Sheets the table's entries do, and in uncontested SAYC and 2/1 auctions
the contract rules do, with their own Blackwood (step 5).

## Uncontested SAYC and 2/1 (December 18, 2026)

In a table whose judgement asks, the judgement's 4NT comes just before the
contract rules' entry (now `add_judged_conventions`), and the rules give way to it.
The judgement asks only if asking is the best of everything it weighs,
including the natural bids that other entries describe (`rivals`).
Otherwise it decides among its own calls, as before. The rules no longer ask
with Blackwood. Gerber stays, as the judged ask needs an agreed suit, which
an auction over 1NT or 2NT rarely has. A small slam of the rules in a suit
takes any stronger hand, and their grand slam in a suit is never bid
unasked. Partner answers a doubled ask too. A table built without the ask
(`sayc_with(None)`) still asks with the rules' Blackwood, which the match
compares against, and the tests of the rules' ask use it.

Asking in partner's last suit, when no suit has been bid by both, was tried
and dropped. Opener asked in partner's clubs with two of them, because the
judgement counts the table's forcing bids as contracts, which undervalues
exploring.

The match with the tricks from before the lead, against the rules' Blackwood: 318 auctions differ,
+0.0216 IMPs a deal undoubled (standard error 0.0079), +0.0177 doubled
(0.0080); SAYC +0.032 (0.017), 2/1 +0.029 (0.016). Of the SAYC and 2/1 deals:

- 108 reach a small slam where the rules stopped in game: +418 IMPs.
- 41 stop in five where the rules bid game: +103.
- 43 reach the same small slam: −40.
- 7 bid six where the rules bid seven: −52.
- The rest are small.

On the published data (the same deals, double dummy after the robot's
opening lead; `TRICKS_DATA` unset, `COMPETE_DEALS=20000`) the same 318
auctions differ, and the asking team gains +0.0389 IMPs a deal undoubled
(0.0079) and +0.0350 doubled (0.0080): SAYC +0.054 (0.017), 2/1 +0.054
(0.015), Sheets +0.008 (0.006). There, 109 small slams where the rules
stopped in game gain 648 IMPs.

Since the slam lines were refitted and the judgement counts quick losers
against each hand it deals for partner (`slam-model.md`), the same match
has 275 auctions differ: +0.0344 IMPs a deal undoubled (0.0073) on the
published data and +0.0244 (0.0073) with the tricks from before the lead.

## Steps

1. Schemes, answers and the agreed suit (`compete/asking.rs`), with tests.
   Done.
2. The answers as table entries, read from the table's scheme. Done.
3. The judgement weighs 4NT in its usual situations, by the value of the
   answers. Done.
4. The placement after the answer. Done.
5. Each system's scheme; then the rules' Blackwood and Gerber go.
   Blackwood is off in tables that ask; Gerber stays.
6. Measuring: in the team match, against the same tables without the ask.
   Done for now.
7. Told partner.
