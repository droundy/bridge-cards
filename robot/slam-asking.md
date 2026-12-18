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

## Steps

1. Schemes, answers and the agreed suit (`compete/asking.rs`), with tests.
2. The answers as table entries, read from the table's scheme.
3. The judgement weighs 4NT in its usual situations, by the value of the
   answers.
4. The placement after the answer.
5. Each system's scheme; then the rules' Blackwood and Gerber go.
6. Measuring: on slam-range test deals and in self-play, against the same
   tables without the ask.
7. Told partner.
