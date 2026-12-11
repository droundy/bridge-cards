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
- **Slams are also gated by quick losers.** The chance of 12 or 13 tricks is
  the count's, or none when the quick losers that partner's shown limits cannot
  rule out are more than the contract can spare. Nothing in the gate is fitted.
- **The whole formula is refitted.** The new parts go in beside the old ones,
  and everything is fitted again together, by maximum likelihood on double-dummy
  data. The standard formula is expected to change. Each part is kept only if it
  improves the held-out likelihood.
- **Average only what a player can estimate.** What the auction says nothing
  about is averaged over partner's dealt hands, but only where a player can
  estimate it from experience, as partner's points and trumps. Partner's short
  suits are too noisy for that, so they count only once the auction has shown
  them (at most one card in a suit, by partner's bounds), at game and slam
  alike.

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
  defenders' run of top cards against our length in each suit, as built below.

Check it as an upper bound on the data. No deal should take more tricks than
the cap allows. Each deal that does shows a case the definition misses.

At the table it is for slams only, and counted as a player counts: the fewest
quick losers of any hand within partner's shown bounds, not an average over
dealt hands.

Built: `losers::quick_losers` (compiled for tests only until the judgement
weighs it), from the values of the two hands.  A suit's winners are the top
cards down to the jack that neither hand holds, no more than half of the
cards that the hands lack, rounded up; a side suit also stops when a hand
with trumps runs out of it; at notrump a suit runs once the winners outlast
both hands.

As a bound (`check_quick_losers`, 100,000 deals): at a suit 0.66% of
contracts take more than it allows after the robot's lead, but only 1.6% of
those still do with the best lead, so about 0.01% of contracts; at notrump
2.08% and 8.6% of those, about 0.18%.  What is left is the defenders being
unable to reach each other's winners, or blocking them.

**The rule** (`losers::fewest_quick_losers`): each suit is taken at its best
for us among partner's holdings within the bounds on that suit, and one pass
over the suits holds them to partner's aces, kings and key cards.  Bounds
across suits on points and shape are let go, which only makes the count
smaller.  **Partner is taken to have no void that has not been shown** (or
first-round control, which may be one), so a splinter, or any suit where
partner's points there stop short of 4, is a quick loser when we lack the ace
and cannot ruff.  A slam with more of them than it can spare has no chance,
and otherwise the count's, by lines fitted to every contract.  It is easy to
explain: if the opponents surely have an ace they can cash, don't risk a made
small slam by bidding the grand.  The sheet's slam section should say it that
way.

**Scored** (`score_slam_signals`, 5,589 held-out slam deals with an
eight-card fit): a seat knows partner's high-card points within 2 and up to
four trumps, then what a signal would show from partner's real hand, and bids
by the count's mean chance over 200 dealt hands.  IMPs a deal over stopping in
game:

| Partner has shown | Count alone | With the rule |
|---|---|---|
| nothing more | +2.75 | +2.75 |
| key cards | +2.97 | +3.02 |
| key cards, and a void or none | +3.14 | +3.20 |
| side suits with first-round control, and which lack it | +2.91 | +3.00 |
| key cards and controls | +3.02 | +3.15 |
| (seeing partner's hand) | +3.05 | +3.71 |
| a splinter, on the 1,885 deals with one | +3.09 (from +2.56) | +3.11 (from +2.56) |

The rule gains only where the signals rule a card out.  A splinter alone is
one quick loser at most, which stops a grand but no small slam.  Its void is
taken for a singleton, so the chance stated for a grand is poor (log loss 1.4
against 0.5), though the decisions are no worse.  The signals here are free
and true: no auction is played, what asking costs or reveals is not weighed,
and there are no error bars.  A splinter here is as Sheets bounds it, no
honour above the jack.

Counting them over the dealt hands instead, which weighs losers that are only
likely, was tried and set aside as no way a player counts: with a quarter of
the count's chance, or none and the lines refitted, it gave +2.94 or +2.92
with nothing more shown, and +3.28 or +3.30 with a
splinter, on a wider set of splinter deals (commit c94383a).

**What the tables show today:**

- The ace and king answers (`rules/slam.rs`) give exact counts and say nothing
  of voids, which the rule takes to be none.
- "No aces or four" is two fits, and `shown_bounds` is their hull, 0 to 4.
  Asked of each fit and the least taken, the count is right: holding an ace,
  four is impossible, and holding none, four is the least.
- No table has control cue bids, so there are none to skip.
- Sheets' splinters bound the short suit's length and honours above, which
  denies its ace.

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

Done, but for the offset, the lines to 13 tricks and the cap, and since
shortened (see "Done, then changed" below, so this part's weights, figures and
thresholds are the longer count's): the count of a
suit that our side declares has every part above but trump top honours as
cards (both hands' trump points do as well), plus aces opposite a singleton
and partner's unprotected honours, with weights rounded for a player
(`points_formula::WEIGHTS`; the sheet says them).  Weighing each part, on
120,000 unselected deals and 127,000 held-out slam deals, is in commit
f03e483 (`points_formula/fit/parts.rs`), removed since:

- Gains over the old count, in thousandths of log loss a question (fitted
  deals / slam deals): trump points +3.0 / +7.3, partner's short suits
  +4.5 / +4.8, all together +10.8 / +15.3.
- Unneeded honours gain little until partner's short suits are counted.  A
  queen opposite a singleton counts as much as a king, an ace opposite a
  singleton is a gain, and one opposite a void a loss.
- Short suits of 1½, 3 and 4½, less 1 for each trump fewer than four, beat
  1/2/3, 1/3/4, 1/2/4, 1/3/5 and 1/2/5.  Left free, with four trumps they
  are 1.6, 3.4 and 5.7, much the same without a penalty for unprotected
  honours.  With each holding free, a singleton is worth 3.5 small, 3.3 the
  ace, 2.9 the jack, 2.0 the queen and 1.7 the king, which the rule matches
  to within half a point.
- On the published test deals, double dummy, the log loss of the sheet's
  chances at our suits fell from 0.2198 to 0.2037.  The judgement's gain over
  the table without it stayed the same within noise (+0.52 IMPs a deal
  undoubled, +0.11 doubled), and reading a judged auction went from about
  133 ms to 199 ms (native, one thread), which is not the counting of the new
  parts and was not explained.  Reading has not been timed since the count was
  shortened.
- A game in a major with eight trumps now has a threshold of 29 where it had
  26, as the count is larger.  With the shorter count it is 26 again.
- `points_formula::pair` is gone: parts that depend on both hands cannot be
  split between them, so partner's response counts each of the bidder's
  hands with its own, on the formula's own lines.

### The count straight from partner's limits

Set aside for dealt hands, and removed (it is in commit a73ef0a).

Asked for because averaging over hands dealt for partner is not how a player
counts.  `points_formula/shown.rs` (tests only) works the count then on the
sheet from a seat's hand and what has been shown, with nothing new fitted:

- partner's points are what a hand within the shown range holds on average,
  moved up when the opponents have shown few, so that the three hidden hands
  come to the points the seat lacks;
- partner's lengths and honours are those of the unseen cards dealt to fit,
  worked out (not sampled), one case for each of partner's trump lengths;
- what is not known widens the contract's line.

Its mean count is within half a point of the average over 4000 dealt hands.
It does as well as the dealt hands: log loss to game 0.405 against 0.403 at our
suits and 0.457 against 0.456 at notrump, and 250 against 244 IMPs per 1000
game decisions (`score_shown_count`).  On the slam signals it matches them with
a splinter or nothing more shown (3.14 against 3.11, 2.72 against 2.75 IMPs a
deal) and trails by 0.1 to 0.25 with key cards or cue bids
(`score_slam_signals`).  A probit over some 30 features of the hand and the
limits was tried first and did worse (2.44 with the splinter).

### Fewer rules

For a player to learn it.  Each line is the count from limits, by the weights
the sheet had, with the lines fitted again (`score_count_rules`, as of commit
9416be4, removed since): IMPs per 1000 game decisions, IMPs a slam deal over
game with a splinter and with key cards and voids (quick losers counted), and
the log loss with both hands known.

| counted besides high-card points | game | splinter | key cards, voids | both known |
| --- | --- | --- | --- | --- |
| all seven rules | 250 | 3.15 | 3.03 | 0.187 |
| short suits, wasted and unguarded honours, stack | 257 | 3.09 | 2.99 | 0.189 |
| short suits | 248 | 2.71 | 2.98 | 0.195 |
| nothing | 220 | 1.89 | 0.35 | 0.235 |

- Short suits (both hands) do nearly all the work.
- Partner's trumps beyond three and an ace opposite a singleton add almost
  nothing (the lines are by trump length already).  Trump honours add a little
  with both hands known and nothing to the decisions.
- Honours opposite shortness matter for splinters, which is to say at slams.
- The stack counts only when they declare.
- Counted by hand (one trump length, nothing for partner's unshown suits but a
  flat point or two) it gives up about 5% of the game IMPs and 0.3 IMPs a slam
  deal against the computer's working of the same rules.
- How much of the differences under about 10 IMPs per 1000, or 0.1 IMPs a
  deal, is chance has not been measured.

**Done, then changed:** up to game the count was first points, both hands'
short suits and the stack.  Partner's short suits are too noisy for a player to
estimate, so it is now the seat's own short suits and 1 for each of partner's
trumps beyond three, which the auction tends to tell (`WEIGHTS`, on the sheet
and in the judgement, with the responder to a judged bid counting from its own
seat).  Tried against both hands' short suits and against the seat's alone, on
our suits: log loss with dealt hands 0.396 against 0.397 and 0.402; both hands
seen 0.219 against 0.214 and 0.234; and as a player would count it (partner's
points estimated, only shown trumps, and a flat extra), 173 IMPs per 1000 game
decisions against 167 and 161.  A trump weighs about 1½ left free.  In the judgement, against `main`'s longer
count: it gains +0.576 IMPs a deal over the table without it against +0.539
undoubled and +0.121 against +0.113 doubled, in 109 s against 184 s, with log
loss to game 0.4025 against 0.4015 with dealt hands and 0.2385 against 0.2357
with both hands seen.

For slams the count was then still both hands' short suits, less unguarded
honours and honours opposite shortness, which was not the game count with more
taken off; see "Shown short suits" below.

With the judgement as it is (dealt hands), the first of these against the
longer count: log loss to
game on the published test deals 0.4030 against 0.4017
(`score_two_stage_formula`), and the judgement's gain over the table without it
+0.556 IMPs a deal against +0.528 undoubled, +0.124 against +0.119 doubled
(`score_judged_entries`, which also ran in less than half the time, 149 s
against 334 s).  17% of 2000 SAYC auctions change.  On the slam signals the
slam count loses about 0.1 IMPs a deal to the longer one with dealt hands, and
from the limits now comes within 0.1 of the dealt hands on every signal.

### Shown short suits

The count up to game gave a short suit of partner's no weight even when a
splinter had shown it.  Now it counts it as the seat's own are counted
(`WEIGHTS`), and the slam count is that count less honours not protected or
ruffable anyway (`SLAM_WEIGHTS`), so there is one count that grows.

- Up to game, on 133,434 deals where partner has such a suit beside four
  trumps and has shown it, counting it gains 0.336 ± 0.007 IMPs a deal on
  game decisions over ignoring it, and counting half of it 0.243.  Taking off
  the seat's honours opposite it as well changes that by 0.006 at most, so it
  is not done (`score_shown_shortness`, in commit b825367).
- At slams, against the count with both hands' short suits and no trumps, in
  IMPs a deal with quick losers (`score_slam_signals`, 5,589 deals): nothing
  more shown +0.055 ± 0.035, key cards +0.106 ± 0.035, cue bids +0.009 ±
  0.036, both +0.037 ± 0.036, a splinter +0.12 ± 0.14, key cards and voids
  +0.188 ± 0.045, and on the splinter deals before the splinter -0.082 ±
  0.051.  (Both counts are scored side by side as of commit fa7dcf5.)
- With partner's whole hand seen, the count alone bids too many slams (+2.06
  IMPs a deal against the old count's +2.88; with quick losers +3.53 against
  +3.65), since its lines are fitted with no short suit shown and each one
  seen is added on top.  Phase 5 should check that where much is shown.
- Quick losers gain 0.06 to 0.22 IMPs a deal with a signal shown, each more
  than three standard errors.
- A signal is worth, over nothing more: key cards 0.27, cue bids 0.25, both
  0.39, key cards and voids 0.55 (each ± 0.05 or 0.06), a splinter 0.72 ±
  0.17.  Asking can be worth no more than the answers, less what it costs.
- No judged auction of the published data shows a short suit, so the
  judgement's scores are as before.  A splinter in SAYC or 2/1 would be the
  first to.

### 5. The judgement weighs slams

- Weigh small and grand slams, with the slam bonuses that `knowledge::score`
  already has.
- Count slams by `SLAM_WEIGHTS`, on lines of their own fitted with nothing
  shown, and give the sheet a section for them.
- At 12 and 13 tricks, no chance with more quick losers than can be spared
  (`losers::fewest_quick_losers` over what partner has shown, fit by fit), and
  otherwise the count's, by slam lines fitted to every contract.
- Deal partner's hands for the count fit by fit too, not by the hull: after
  "no aces or four", a hand with no ace knows partner has all four, since a
  side with none has at most 24 points.
- Respond to any natural bid of partner's by its bounds, not only to judged
  ones. Dealing already works from `shown_bounds`.

Done, but for dealing partner's hands fit by fit (the quick losers take the
hull too), and but for the contract rules: SAYC and 2/1 still bid the game
that the rules know before the judgement is asked, so the judgement's slams are
those in auctions where the rules place nothing.  A slam is weighed only when
it makes 40% of the time (`SLAM_HOPE`), against the game below it in its strain
on the same tricks, since weighing it against passing made the IMPs scale
undervalue it.  The lines to 13 tricks are `points_formula::SLAM`; 13 tricks is
still read hopefully (62% where 49% make), with 240,000 deals as with 60,000.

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
