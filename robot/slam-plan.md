# Plan: slams and shown shortness in the judgement

This is a plan, not documentation. It is kept in the repository so that the
sessions that build it share it, and its last step is to delete it.

## Goal

Let the competitive judgement (`robot/src/ai/compete.rs`, the `Judged`
entries) bid slams, and respond well to what conventions show, without code
for any one convention. Some examples:

- a splinter (a small singleton or a void, with a fit);
- the answers to Blackwood (key cards);
- cue bids (controls).

A splinter's magic is that it finds slam with little more than game points, by
counting the high cards outside partner's short suit. The judgement should find
that by itself, from what the splinter shows.

## Principles

- **Knowledge is bounds.** A convention says what it shows as `HandValuation`
  bounds. The judgement deals hands within them and counts from the dealt
  hands. So a variant convention needs no new code, only its own bounds:
  - a splinter that may hold the singleton king;
  - a splinter that requires a void;
  - a splinter that needs only an 8-card fit.
- **Two answers, take the lesser.** The chance of k tricks is the smaller of
  two answers: the count (the points formula, extended) and a fast-loser cap
  (below). The cap is exact, from both hands, and has no fitted constants.
- **The whole formula is refitted.** The new parts go in beside the old ones,
  and everything is fitted again together, by maximum likelihood on double-dummy
  data. The standard formula is expected to change. Each part is kept only if it
  improves the held-out likelihood.
- **Parts that nothing has shown are averaged.** Every part is always in the
  pair formula. When the auction says nothing about it, its value is averaged
  over partner's dealt hands. When a convention shows it, every dealt hand has
  it. So a part counts in full once shown, with no switch.

## Phases

### 1. `HandValuation` holds what these conventions show

New fields for each suit in bridge-deck (`src/lib.rs`), beside `hcp_in_suit`:

- `ace_in_suit`, `king_in_suit`, `queen_in_suit` (0 or 1);
- `first_round_control`: the ace or a void;
- `second_round_control`: the king or a singleton, or first-round control;
- `keycards`: the four aces and this suit's king, for Roman Key Card with this
  suit as trumps.

The derived fields put an "or" into one minimum, which a min/max box can hold.
For example, a cue bid's "ace or void" is just a minimum of first-round
control.

The rest of the work for this phase:

- **The struct:** `MIN`, `MAX`, `min`, `max`, `exceeds`, and valuing a hand.
- **The dealing:** the judgement's dealer has to carry the new fields when it
  permutes suits (`moved`, `suit_counts`). The test that the shortcut agrees
  with the full check (`fitting_tells_which_orders_of_the_suits_fit`) must
  cover them.
- **The wording:** advice and booklet text for each new bound. Examples:
  "first-round control of spades", "at most one spade, and no honour", "two key
  cards". A bound with no words shows nothing to people.

Nothing bids differently after this phase. The splinter work can then state
everything its entries show.

### 2. Data for slams

- Count how many slam-range pairs the published data sets hold. A pair is in
  range when the strong side has, say, 29 or more high-card points, or 25 or
  more with a fit and a short suit.
- Deal targeted slam-range hands, chosen by the hands alone, never by the
  tricks. The likelihood conditioned on the hands is then unbiased.
- Solve the strong side's 10 contracts double dummy, in background runs on the
  desktop, at about 5 CPU-seconds a deal.
- Publish the results as a release asset, as with `tricks-data`, and never in
  git.

### 3. The fast-loser cap

The tricks can't exceed 13 less the tricks the defenders can cash at once.

- **Suit contracts.** In each side suit, the defenders cash their top cards,
  from the ace down, until the shorter of our two hands runs out and can
  ruff. A void stops even the ace. Trumps count by their own top-card rule.
- **Notrump.** Nothing can be ruffed, so this needs its own definition: the
  defenders' run of top cards against our length in each suit. That
  definition is still open, and the data settle it.

Check it as an upper bound on the data. No deal should take more tricks than
the cap allows. Each deal that does shows a case the definition misses.

At the table, the cap is averaged over the dealt hands like everything else.
Key-card and cue-bid answers narrow those hands, and the cap tightens with them.

### 4. The count

- **Lines to 13 tricks.** The formula's lines go up to 13 tricks.
- **New parts,** each added in turn and kept only if it improves the held-out
  likelihood:
  - *Unneeded honours,* the counterpart of unprotected honours. These are honours
    that partner could have ruffed anyway: my K, Q and J opposite partner's
    shortness, and my ace opposite a void. It also counts the other way:
    partner's honours opposite my shortness. Still open: does a queen opposite
    a singleton count, or only opposite a void?
  - *Partner's short points,* counted explicitly beside the seat's own. The
    trumps-beyond-three stand-in may then lose its weight.
  - *Trump top honours,* which key-card answers show.
- **A real-play offset for slams.** It does the same job as the game offset:
  double dummy is not real play.
- **The printed sheet.** It shows the refitted formula, with a short section of
  add-ons for when partner has shown a short suit. A human can't average over
  dealt hands, so the sheet has to say when each part applies.

### 5. The judgement weighs slams

- Weigh small and grand slams, with the slam bonuses that `knowledge::score`
  already has.
- Take the lesser of the count's chance and the cap's.
- Respond to any natural bid of partner's by its bounds, not only to judged
  ones. Dealing already works from `shown_bounds`.

### 6. Scoring

Score on slam-range test deals, double dummy, against a baseline:

- responses to three splinter variants (a small singleton, a void only, an
  8-card fit), with no change to the judgement between them;
- auctions with Blackwood and with cue bids.

Each variant should gain over its baseline. If one doesn't, the design is
missing something.

### 7. Later: the value of asking

Decide whether to ask (Blackwood, a cue bid) by the value of the information.
To do that, split partner's dealt hands by the answer they would give. Then
compare the best contract after each answer with the best contract without
asking.

### 8. Delete this plan

Once the earlier phases have landed, or been dropped, delete this file. The
lasting description belongs in CLAUDE.md and the doc comments, as for the rest
of the judgement.
