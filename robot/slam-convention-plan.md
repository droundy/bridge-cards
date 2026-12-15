# Plan: the slam count of an optimal convention

This is a plan, not documentation. It is kept in the repository so that the
sessions that build it share it, and its last step is to delete it.

## Why

The input-based count (`points_formula/inputs.rs`, `slam-input-report.html`)
fits a table of how often slam makes among inputs: the seat's hand and what
partner has told.  That table needs to know which hands of partner's tell
what, P(told | partner's hand), and the data cannot say: every way of
weighting the inputs is a bidding model of its own, and the count's weights
inherit it.  Equal weight per deal is a partner who tells one of its true
descriptions at random; equal weight per telling is a partner whose telling
means nothing beyond itself.  Neither is right, and no weighting is neutral.

What is free of any system is the chance with both hands known.  What depends
on the system is what partner's calls say of partner's hand.  So define the
second by optimality: partner tells by the convention that serves slam
decisions best within a given amount of bidding space.  Its posterior is then
defined, not assumed, and gives two things together: the convention, and the
chance of slam under it.  The count that a player uses reads only what such a
convention tells, which is directly visible from the bidding.

## The problem

- **The context.** One strain, a suit (notrump later, apart).  Our side holds
  eight or more trumps together, and each hand has at least `MIN_HCP`
  high-card points (11 to start), as if both had shown values already.  Each
  condition is on one hand, or is told, so neither player knows more of the
  other than the context says.
- **The players.** Partner, the *sender*, sees its own hand h and sends one
  of K messages, T = σ(h).  The seat, the *receiver*, sees its own hand m and
  T, and chooses game, a small slam or a grand slam in the strain.
- **The payoff.** IMPs over game, not vulnerable (vulnerable as a check),
  from the tricks solved double dummy from before the opening lead, averaged
  over the two declarers so that neither is favoured.
- **The objective.** J = (1/N) Σᵢ IMPs(d(mᵢ, σ(hᵢ)), tricksᵢ) over the cases:
  each deal, side, suit in the context, and each of the two hands as the
  receiver.
- **The constraint.** K messages, a count of bids rather than a number of
  bits: it is closer to bidding space.  The level a bid uses up is ignored.

## No aggregated tables

The textbook fixed point (Lloyd's algorithm) moves each of partner's hands to
the message that serves it best, which needs the IMPs averaged over the
seat's hands given partner's.  Each deal pairs partner's hand with one hand of
the seat's, so that needs bins or a model.  Instead both players' strategies
are given a few parameters, and J is a plain average over the deals as they
are, so that the seat's hands given partner's are what the deals hold.  No
bins, no dealt hands, no telling model.  What is given up is free-form
partitions of partner's hands: the optimum is the best within a family of
conventions that read as bids.

## The receiver

- **The chances.** A probit for each number of tricks, with an intercept for
  each message: P(12 or more | m, T) = Φ(β·x(m) + a_T), and its own β and a
  for 13.  Fitted by maximum likelihood (Newton's method) on the cases of
  folds other than the one it is used on, so that J is out of sample.
- **As a count.** Divided by β's weight on high-card points, β·x(m) is the
  seat's count in points, and a_T is what message T adds: the count is *my
  count plus the message's points*, against a line.  A check lets the slopes
  differ by message, to see whether adding a_T is enough.
- **The decision.** By expected IMPs, with no cutoffs fitted: P(13), P(12
  exactly) and P(11 or fewer) from the two probits (P(13) held below P(12)),
  and the IMPs of game, a small slam and a grand slam on each.
- **What the seat counts, x(m):** high-card points, length points (lhcp less
  hcp), short points (as `WEIGHTS` counts them), trump length, key cards in
  the strain, side suits with first-round control, and unprotected honours.

## The sender

- **The convention.** Thresholds on one statistic of partner's hand, s(h) =
  v·y(h), with v's weight on high-card points 1: K − 1 thresholds make K
  messages, each a range of s.
- **What partner may tell, y(h):** high-card points, length points, trump
  length, key cards in the strain, short points in the side suits, and side
  suits with first-round control.
- **Later: boxes.** A message of points and one of key cards together (a
  range of points × an exact count of key cards), to test whether one
  statistic is enough.  If the best boxes do no better than the best single
  statistic, a single count is what partner should tell.

## Length points (lhcp)

`lhcp` is high-card points plus one for each card beyond four in a suit
(bridge-deck).  It goes in on both sides as length points (lhcp less hcp)
beside high-card points, so that its weight is fitted against theirs:

- in the seat's count, x(m), and in what partner tells, y(h);
- split into trumps and side suits as a check: the input-based selection gave
  length in trumps +½ and in side suits −0.12, so one weight may not serve;
- and a variant whose statistic is lhcp itself (high-card and length points
  at 1 each, v otherwise free), to measure what telling lhcp as a whole costs
  against the best statistic.  Openings are bid in lhcp, so this says whether
  that unit is also the right one for slams.

## The fixed point

- **Alternate:** fit the receiver for the convention; search the sender's
  parameters (v in steps of a quarter point, each threshold by a step of s)
  for the largest J, with the receiver fitted again for each trial; repeat
  until nothing moves.
- **Starts:** thresholds at quantiles of s, and v from high-card points
  alone, from lhcp alone, and from the partner's weights of a probit that
  sees both hands.  Several starts show whether the optimum is local.
- J is flat between steps, so the search is by coordinates, as
  `inputs.rs`'s `tune_to`.  A soft sender, P(T | h) ∝ exp(β·score_T(h)),
  annealed in β, only if local optima prove a problem.

## Data

- `target/slam-dd/dd-80k.jsonl`, from `dd-best-lead-80k.jsonl.gz` on the
  `tricks-data` release: 80,000 of the published deals, all four seats and
  five strains, solved double dummy from before the opening lead.  They are
  the folds 0, 2, 3 and 4 by seed (20,000 each); fold 1, the published test
  fold, is not among them.
- The receiver's folds are those four.  The sender's few parameters are
  tuned on all of them, so stability is checked by tuning on two folds and
  scoring on the other two.  If that shows over-fitting, solve fold 1 with
  `bid-data --resolve` for a set held out from the start.
- First count the cases, by trump length and by points, and how many make 12
  and 13 tricks: grand slams will be thin.

## Outputs

1. **What bidding space is worth:** J for K = 1 (no message), 2, 3, 4, 6, 8
   and 12, against two upper bounds: a receiver that sees all of y(h), and
   the best contract of each case.
2. **The optimal convention** for each K: v and the thresholds.  If v stays
   put as K grows, a count has emerged and its weights are a property of good
   communication, not of a model of telling; if v turns, which parts matter
   depends on how much can be said.
3. **The count:** the receiver's weights in points and each message's a_T,
   the chances by count, and a form the sheet could print.
4. **Length points:** their weight on each side, and what telling lhcp as a
   whole costs.

## Checks

- Calibration of the receiver's chances inside each message.
- The context: `MIN_HCP` 10, 11 and 12; eight trumps against nine; vulnerable
  scoring.
- The half-split stability of v and of J.
- Against today's count for slams (`SLAM_WEIGHTS` and the `SLAM` lines) with
  partner's whole hand known, on the same cases.

## A ladder of restrictions

Start narrow, where the search is easy and the answer can be read, and widen
one thing at a time, so that each rung says what one more thing is worth:

1. **Notrump, points only.** Partner tells its high-card points by
   thresholds; the seat counts only its own.  The convention is K − 1
   integers, searched almost exhaustively, and the receiver is a probit in
   the seat's points with a step for each message.  It says where the
   thresholds of an optimal quantitative auction fall, what each message is
   worth in points, and how J grows with K up to the bound of seeing
   partner's points exactly.  Context: each hand 11 or more, any shape, then
   both balanced.
2. **Notrump, the seat counts more:** its length points, aces, shape; partner
   still tells points.
3. **Notrump, partner's statistic free:** v·y(h) with aces, length points and
   shape beside high-card points.
4. **A suit, points only**, in the fit context of the problem above.
5. **A suit, everything** in x(m) and y(h), then boxes.

`points_formula/convention.rs` has rung 1 (`notrump_points_convention`) and rung 4 with
trump length told and counted (`suit_points_and_trumps_convention`, half an
hour).  "Sees partner" is a probit additive in what partner holds, so a
convention with enough messages can beat it: it is not a strict bound.

`suit_ceiling` and `notrump_ceiling` (half a minute each) fit a probit that
sees both hands, in levels: points and trumps; the rest of the seat's hand;
the rest of partner's; joint features (key cards missing, side suits that
neither hand controls, honours opposite shortness).  Out of fold it reaches
1.50 IMPs a case in suits and 0.59 in notrump, half and two fifths of the best
contract (3.04, 1.48).  Whether the rest is nonlinearity or the opponents'
cards needs the true chance given both hands: redeal the opponents' cards and
solve again, on a sample.

## Steps

1. The cases, their counts, J for K = 1 and the two upper bounds.
2. The receiver's probits with message intercepts; K = 2 with the threshold
   on high-card points alone, then with v free.
3. The sweep over K, the lhcp variants, then boxes.
4. A report, as `slam-input-report.html` was.
5. Delete this plan, and say what lasts in CLAUDE.md and the doc comments.

All of it is test-only: a module beside `inputs.rs`
(`points_formula/convention.rs`), with ignored tests that read `PURE_DATA`.

## Open questions

- **The context.** What has been shown before slam is explored: is "each
  hand 11 or more and an eight-card fit" the right ensemble?
- **One message or two.** Real slam auctions go back and forth (ask, answer).
  One message from partner first; a second round, the seat's message chosen
  before partner's answer, is a natural extension but a much larger search.
- **Notrump**, where key cards are aces and there is no fit: separately,
  later.
