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

Done: the six per-suit fields, in `HandValuation`, valued by lanes and checked
against the definitions; the dealer moves them with their suits (a test checks
`moved` against really permuting the cards); `Measure` has a variant for each,
so the advice, the misses, the booklet and the HTML table of a bid's ranges say
them ("first-round control of spades", "the ace of hearts", "no king of
spades", "2+ key cards with spades as trumps"). Not measured: the dealer
compares 10 counts of a suit where it compared 4, so the judgement may be a
little slower; time it against the `bidding` benchmarks before the next phase
builds on it.

### 2. Data for slams

Started: `bid-data --double-dummy --slams` (`datagen::slam_record`).

- **What the published data hold.** Of its 200,000 sides, 21,477 have 29 or
  more points, or 25 with a fit and a singleton or void. But double dummy
  after the robot's lead, a small slam makes half the time at about 29
  points with no fit or 8-card fit, 27 with a singleton beside a fit and 24
  with a void, and a grand at about 33, 32½, 30½ and 28½. The cells where
  slams are in doubt and points are high are the thin ones: a few hundred
  deals each from 31 points up.
- **The selection.** `slam_strength` is the pair's points, plus 1 for a fit,
  2 with a singleton beside it, or 5 with a void, which puts the even chance
  of a small slam at 29 for every shape, and of a grand at about 33. A deal
  is kept with chance 1.45^(strength − 33): none below 26, all from 33, and
  about as many of each strength from 26 to 33 between. That is about one
  seed in ten, and still by the hands alone, drawn from the seed. Each
  record says `"selected": "slam range"` and its `"chance"`, so a fit can
  weigh by one over it where it needs the mix of all deals.
- **The solving.** Only the strong side's 10 contracts, after the play
  model's lead, as for the published data, at about 5.5 CPU-seconds a deal.
  Seeds from 1,000,000 up, apart from the published 0 to 99,999. The test
  and training split by seed (mod 5) carries over.
- **The model.** The leads are by `big-s202-soup-v2-big.txt`, which gives
  the published records again for the deals whose auction is unchanged.
- **The auctions** are those of the tables today, which differ from the
  published data's since the judgement took over the natural bids.
- **Changed: unselected data.** The selected deals fit the formula where the
  data are dense, not where it will be consulted, and a misspecified formula
  is pulled toward the dense part. Weighing by one over each deal's chance
  keeps 55% of the sample, but the 12 selected hours (about 125,000 deals,
  the chunks `slam-1000000` to `slam-2100000`) are now only a cross-check.
  The data to fit are every deal of seeds 100,000 to 999,999, all twenty
  contracts, as in the published data (about 6 CPU-seconds a deal), in
  chunks of 20,000 seeds of about 3 hours each (`full-<first>.jsonl`, each
  complete when it appears, so fitting can start on the first ones and the
  run goes on without end, after seed 999,999 from 3,000,000), by the same binary
  (built before phase 1) so that the auctions agree. They are unbiased for
  every question and need no weights. About 2.5% of deals have a side at
  strength 33 or more, and 44% at 26 or more.
- **Still to do.** Publish the results as a release asset, as with
  `tricks-data`, and never in git. `datagen::Record` needs all four seats'
  tricks, so phase 4 has to read these records, with two, its own way.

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

Started: `fit_slam_levels` (ignored, in `points_formula/fit.rs`) fits the whole
count's lines to 13 tricks (`FitTable`) to unbiased deals (`UNBIASED_DATA`, or
the published data) and scores them on the slam deals (`SLAM_DATA`), which are
held out and, by their seeds, not among those fitted. `Record` reads the slam
files (tricks of the solved seats only, and `chance`, so `weight()`), and the
loaders take `dir/prefix*suffix`. First result, 100,000 unbiased deals against
116,000 slam deals:

- Lines fitted to the unbiased deals lose only 0.003 to 0.006 nats a question
  at every number of tricks against lines fitted to the slam deals
  themselves, so the selection did not change what the formula says by much.
- 12 tricks is calibrated. 13 is not: it predicts 62% where 49% make, because
  the published data hold few deals of that strength. More unbiased data is
  what it needs.
- Fitted to the slam deals, a column's width is 3.4 to 4.2 against 2.7 to 3.1
  from the unbiased deals, and the low lines move by up to 3 points. The count
  says less among strong hands, which is what the new parts are for, and what
  a refit with them should narrow.
- A column's width is shared by its levels, so fitting levels to 13 tricks
  moves the game lines by up to 0.3 points. The formula's tables stay the fit
  to games only (`whole_questions`), the slam lines are a fit of their own
  (`slam_questions`), until the parts are settled and the whole is refitted.

Weighed: `fit_new_parts` (ignored, in `points_formula/fit/parts.rs`) adds
each part to the count of a suit that our side declares, all weights free,
fitted to 120,000 unbiased deals and scored on 127,000 held-out slam deals.
Gains are in thousandths of log loss a question, fitted deals / slam deals:

- **Trump top honours:** +3.0 / +7.3. Both hands' high-card points in trumps,
  one weight of about +0.3, does as well as a weight for each card. It takes
  the place of the seat's own trump points.
- **Partner's short points:** +4.5 / +4.8. Partner's trumps beyond three keep
  a weight, about half what they had: leaving them out loses.
- **Unneeded honours:** only +0.2 alone, but about +1.5 / +2.5 once partner's
  short points are counted. A count of cards does better than their points:
  the K and Q opposite a singleton or void, and the ace opposite a void, each
  about −¾. The queen opposite a singleton counts as much as the king, which
  answers the question above.
- **The ace opposite a singleton** (not in this plan) is a gain, about +0.6,
  worth +0.5 / +0.5.
- **Partner's unprotected honours** (not in this plan): +1.5 / +0.9, with the
  same weight as the seat's own, so one weight (about −0.6) counts both.

All of them together: +10.8 / +15.3, against +11.2 / +16.0 with a free weight
for every card. The weights are then: short points +1.72, partner's trumps
beyond three +0.55, partner's short points +1.30, both hands' trump points
+0.28, unneeded cards −0.77, the ace opposite a singleton +0.63, unprotected
points −0.58. On the slam deals the columns' own widths fall from 3.3–4.4 to
3.1–3.4, and 12 tricks stays calibrated. 13 does not improve: it predicts 61%
where 49% make. The fast-loser cap may be what it needs (not tried).

Rounding (`fit_rounded_parts`): in quarters the weights keep 98% of the exact
fit's gain over today's weights on the fitted deals and 95% on the slam deals.
For a player, short points of either hand ×1½, partner's trumps ½, trump points
+¼, unneeded cards −1, the ace by a singleton +½ and unprotected points −½ keep
88% and 89%.  These count both hands.  When partner has shown nothing, partner's
trumps stay at 1½ (with short points ×1½, unprotected −½, trump points +¼).

Short suits by shape (`fit_short_values`): left free, with 4 or more trumps a
doubleton is worth 1.6, a singleton 3.1 to 3.4 and a void 4.8 to 5.7, and
with 3 trumps about ½, 1½ and 2½ to 3.  Of the schemes tried, 1½, 3 and 4½
(or 5), less 1 for each trump fewer than four, does best; it beats multiplying
the reduced points by 1½.  1/3/4, 1/2/4, 1/3/5 and 1/2/5 all do worse, as
they leave the doubleton at 1.

Still to do before the count uses them: choose the rounding, refit every table,
and decide the pair count. Unneeded cards and the ace opposite a singleton
depend on both hands together, so they cannot be split into each hand's own
part, as partner's response to a judged bid does now (`compete::Sample`).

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
