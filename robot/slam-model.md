# The slam count: what it is, why, and how to refit or change it

The robot's judgement, the bidding advice and the worksheet decide slams by
one count that a player can make at the table.  This note says what that
count is, the evidence for each of its parts, and how to refit it, change it
or test a new idea.  The code is `robot/src/ai/points_formula.rs` (the count,
the lines, the sheet), `losers.rs` (the quick losers),
`points_formula/fit.rs` (the fit of the lines) and
`points_formula/convention.rs` (test-only: the experiments that weigh a count
by the slams it bids).

## What is decided, and how

A slam in a strain is weighed in three steps.

1. **The gate: quick losers.**  `fewest_quick_losers` counts the tricks the
   defence can cash at once against anything partner's calls allow.  A small
   slam with more than one, or a grand with any, is given no chance whatever
   the count, and is never bid.  It is kept apart from the count on purpose:
   it is a hard fact (two cashing aces beat 6♠ however many points we hold),
   which no smooth count expresses well, and a player can check it first.
2. **The count** (`slam_count`, by `SLAM_WEIGHTS`), for a slam that passes the
   gate:
   - at a suit: the high-card points of both hands, the short-suit points
     (`short_halves`) of the seat's hand and of any short suit partner has
     shown, 1 for each of partner's trumps beyond three; then −½ for each
     point of an honour outside trumps that is not protected, in either hand
     (2 for a singleton king or queen, 1 for a singleton jack or a king, queen
     or jack in a doubleton), and **−1½ for each side suit in which neither
     hand holds the ace or a void**;
   - at notrump: the high-card points of both hands, and **−1 for each suit in
     which neither hand holds the ace**.
3. **The line.**  The chance of 12 or 13 tricks is Φ((count − line)/width),
   with a line for each number of trumps (6 or fewer to 10 or more) and for
   notrump (`SLAM`, printed on the sheet as thresholds).  The judgement then
   weighs the small slam by what it gains over game in its strain, and the
   grand by what it gains over the small slam, in IMPs.

A seat that cannot see partner's hand averages the chance over the hands
partner may hold (`compete::DEALT` dealt hands that fit the calls).  A player
counts partner's part from what partner has shown: a short suit only where
shown, a suit as uncontrolled when the seat lacks its ace (and a void) and
partner's calls have not shown one.

## How good it is

The yardstick is **J, the mean gain over game in IMPs a case**, when the count
decides game, small slam or grand on deals solved double dummy from before
the opening lead (every lead tried, so the defence is perfect).  A case is a
deal, a side with each hand 11 or more high-card points, a strain (notrump,
or a suit in which the side has 8 or more), and each of the two hands as the
one deciding; not vulnerable.  It is J for a count that sees both hands, so
it measures the count and the lines, not what the auction tells.  Run by
`human_slam_counts` (see below), on the 80,000 published best-lead deals
(about 46,000 suit cases and 44,500 notrump cases):

| | Suits | Notrump |
|---|---|---|
| The count on `main` (old lines, no uncontrolled suits) | 1.257 | 0.455 |
| **This count** | **1.356** | **0.500** |
| A probit that sees everything in both hands (the ceiling) | 1.504 | 0.592 |
| Always the best contract on the deal | 3.04 | 1.48 |

So the new count closes two fifths of the gap to the ceiling in suits and a
third at notrump.

The last row is not reachable: it knows where the opponents' cards lie.  The
best that knowing both hands exactly could do is found by solving each case
again with the opponents' 26 cards redealt 20 times (`slam-redeal`, below),
choosing by the mean over the redeals and scoring on the deal itself
(`true_ceilings`).  On 5,033 sides (about 10,000 cases in each strain, the
sides with 25 or more points together, so the numbers are larger than
above):

| On the redealt cases | Suits | Notrump |
|---|---|---|
| Always the best contract on the deal | 4.04 | 2.15 |
| Knowing both hands exactly (the true ceiling) | 2.61 | 1.30 |
| A probit that sees everything in both hands | 2.11 | 0.90 |
| **This count** | **1.89** | **0.75** |
| A probit of both hands' points and trumps | 1.29 | 0.69 |

About 60–65% of the best contract's value can be known from both hands; this
count gets 72% of that in suits and 58% at notrump.  Some of the remaining gap
is in reach of more parts, which the probit that sees everything shows, but
most of it is in the interactions of the cards, which no additive count
reaches.

## Why these parts

Every part was kept only if leaving it out, and refitting the lines without
it, lost slams.  The differences in J are from the count with every part
(1.368 and 0.486), paired case by case where a standard error is given (the
same cases, so most of the noise cancels; the large differences need none):

| Left out (lines refitted) | Suits | Notrump |
|---|---|---|
| short-suit points | −0.288 | |
| partner's trumps beyond three | −0.091 | |
| unprotected honours at a suit (the seat's) | −0.036 | |
| partner's unprotected honours | −0.014 ± 0.007 | |
| the uncontrolled suits | −0.045 | −0.009 |
| *dropped:* honours opposite a short suit (−1 each) | +0.012 ± 0.011 | |
| *dropped:* the seat's unprotected honours at notrump | | +0.014 ± 0.006 |

Vulnerable (`VUL=1`), where slams gain more, the count gets 1.591 in suits
and 0.590 at notrump (ceilings 1.768 and 0.694), and the uncontrolled suits
are worth +0.055 ± 0.013 and +0.014 ± 0.008: the part holds up.

Where the parts came from:

- **The ceiling and the ranking** (`suit_ceiling`, `notrump_ceiling`,
  `rank_features`).  A probit was fitted to 12 and 13 tricks on everything
  about both hands (13 numbers a hand: points, length points, aces, kings,
  controls, shortness, trumps…, and 9 joint ones: key cards missing,
  honours opposite shortness, suits neither hand controls…), out of fold.
  Adding the joint features one at a time by what each adds to J, the first
  is the number of side suits in which neither hand has the ace or a void.
  Nothing else adds much once it is in.
- **Human-sized candidates** (`human_slam_counts`, the list `HUMAN`): the
  count above as one input, then nine trumps, ten or more, the uncontrolled
  suits, the suits with neither a king nor shortness, and two or more key
  cards missing, each fitted with its own weight and the lines.  The fitted
  weight of the uncontrolled suits was −1.27 points at a suit and −0.90 at
  notrump.  Second-round control (kings, singletons) and key cards added
  nothing beyond it (+0.000 and +0.004).
- **Rounding.**  −1½ and −1¼ score the same at a suit (1.368), −1 a little
  less (1.356); −1 at notrump.  Half points are what the sheet already uses.
- **Box conventions** (`suit_control_conventions`): when partner tells only a
  few things, telling the number of side aces or voids is worth more than
  telling more about points (two point ranges × that count, 8 messages, give
  0.99, against 0.92 for four point ranges).  So an auction should show
  controls before slam, as cue bids do, and a player should count a suit as
  uncontrolled until partner has shown its control.
- **What the auction should tell for this count** (`count_conventions`).
  Partner tells a range of its own part of the count (its high-card points,
  trumps beyond three, short suits and unprotected honours) and something of
  its controls; the seat adds its own part, its trumps, and the uncontrolled
  suits as far as it can count them.  J, out of fold, not vulnerable:

  | partner tells, beside its part | suits: 1, 2, 3, 4 ranges | notrump: 1, 2, 3, 4 ranges |
  |---|---|---|
  | nothing | 0.47, 0.84, 0.96, 1.03 | 0.12, 0.28, 0.37, 0.41 |
  | how many suits it controls | 0.73, 1.00, 1.08, 1.15 | 0.20, 0.35, 0.42, 0.45 |
  | which suits it controls | 0.77, 1.08, 1.16, 1.23 | 0.16, 0.35, 0.42, 0.45 |
  | *(seeing partner's hand)* | 1.36 | 0.50 |

  At a suit, a range of partner's part does better than a range of points
  plus trumps at every size (four ranges: 1.03 against 0.92), and four
  ranges with which suits partner controls (32 messages, split at 14, 17½
  and 20½) reach 1.23, more than the box conventions' 648 messages (1.20)
  and nine tenths of what the count gets seeing partner's whole hand.  At
  notrump four ranges with the number of aces (20 messages, split at 13, 15
  and 18) get 0.45 of the 0.50.  So the bidding information that goes with
  the count is partner's part in a few ranges and its controls: which suits
  at a suit, how many aces at notrump.  (Not paired with the box runs, so
  differences under about 0.03 are not to be read.)

Two choices in the fit matter as much as the parts:

- **The lines are fitted only to slams that pass the gate.**  A slam that the
  quick losers forbid has no chance whatever its count, so fitting the lines
  to it would only drag them down for the rest.  Fitting to every slam and
  then gating loses 0.06 in suits (`slam_questions` in `fit.rs`).
- **The data are solved from before the opening lead.**  After the robot's
  own lead a quarter to two fifths of the slams that make would fail against
  the best lead, so lines from those data bid too many.

## A count for people, with partner told in ranges

The count above reads partner's whole hand, which the robot can deal and a
player cannot see.  This is the count for a player.  It is weighed here on
the slam data with partner's hand told as good slam bidding would tell it;
the robot's version, which reads what real auctions show, is in "Putting
the count for people into the bidder" below, behind a switch.  Partner's
hand is known only as the bidding tells it:

- its points as a **range**, in high-card points or with length points
  (lhcp), whichever the bids it made are in;
- its trumps as a **least length**, never so few that the fit you know is
  short of eight (no auction that reaches a slam in the suit leaves the fit
  in doubt);
- which side suits it **controls** (an ace or a void), by cue bids;
- its singletons and voids where it has **splintered**.

At a suit of ours, the count is

- your high-card points, plus the **midpoint** of partner's range (or its
  **minimum plus 2** if partner has shown only a minimum, as 13+), less 1
  if the range was in lhcp;
- plus your short points (a doubleton 1½, a singleton 3, a void 4½, less 1
  for each trump short of four);
- plus partner's splinter at the same rates, and **half** of your kings,
  queens and jacks in that suit taken off (your ace there counts in full);
- less ½ for each point of your honours outside trumps that is not
  protected;
- less 1 if a first-round control is missing: the ace of trumps, or a
  side suit in which neither of you has the ace or a void (two missing are
  too many quick losers for a small slam, so this is at most 1);
- plus 1 for each trump beyond eight that you know of (your trumps and the
  least that partner has shown);
- plus ½ for each of partner's trumps beyond two (the least it has shown).

A small slam makes half the time at **31½**, and a grand at **35½**; the
chance moves by about a standard deviation for each 3¾ points at 12 tricks,
and 4¼ at 13.  Up to game the same count is used with a whole point for
each of partner's trumps beyond two (see "Putting the count for people into
the bidder").

The tables in this section, but the one in "Partner's trumps beyond two"
below, were measured before partner's trumps beyond two were counted, with
the lines at 30 and 34, and before the least length was kept to a fit of
eight (which raised today's count from 1.362 to 1.366 and moved none of the
conclusions).

At notrump, count your high-card points and the midpoint of partner's range
(less 1 if it was in lhcp), less 1 for each suit in which neither of you
has the ace, and bid by the same 30 and 34 as at a suit (`score_round_notrump_lines`: J 0.489, against
0.490 for the fitted lines, 29.6 and 32.8, whose standard deviations are 3
and 3¾ points).  A bonus for notrump with the lines lowered to match costs
0.08 at a point: the count at notrump is a whole number, and at 29 a small
slam makes only about 44% of the time.

**Why 1 less for an lhcp range:** fitted, the lines for a range in lhcp are
1.1 points higher at a suit and 1.0 at notrump, the same for any width of
range, which is the same as counting partner's midpoint 1 lower.  Its length
points are mostly trumps, which the fit already counts.

The evidence (`fit_told_slam_parts` fits every part freely,
`score_told_human_counts` scores round versions with only the lines fitted;
J out of fold, not vulnerable, every 3-point range that holds partner's
value told equally often, in hcp and in lhcp):

| At a suit | J |
|---|---|
| seeing partner's whole hand (the count above, parts refitted) | 1.43 |
| this count, lines fixed at 30 and 34 | **1.359** |
| the same, lines fitted by 8, 9 and 10+ trumps instead of a point a trump (30.4, 29.2, 28.2; 34.4, 33.1, 32.1) | 1.357 |
| the same, lines fixed at 30½ and 34½ | 1.356 |
| the same, lines fixed at 31 and 35 | 1.318 |
| the same, splinters at ¾ and nothing taken off | 1.342 |
| the same, nothing taken off for an lhcp range | 1.341 |
| today's weights (partner's trumps beyond three, no discount) | 1.298 |
| your points in the splinter suit not counted at all, lines of their own | 1.197 |
| no splinters | 1.256 |
| no controls | 1.278 |

- **The midpoint, not the low end.**  Both score the same at one width of
  range, but the midpoint's lines stay where they are as ranges widen (six
  with 8 trumps at 30.3 for ranges of 2 and 3 points, 30.5 for 5), and the
  low end's move (29.8, 29.3, 28.5).  Partner's mean in its range, given
  your hand, does no better than the midpoint.
- **A wide range still counts its midpoint**: for ranges of 5 points the
  midpoint's line is where it is for narrow ones.  **An open-ended range**
  (partner told only as at least 10, 12, 13, 15 or 16, `OPEN_RANGES`) puts
  the lines at 28.2 and 32.5 by the minimum, so its minimum plus 2 meets 30
  and 34: J 1.085 at a suit and 0.258 at notrump, against 1.043 and 0.249 for
  the minimum plus 1 and 0.907 and 0.188 for the minimum itself.  How much
  partner has beyond a minimum depends on what it would have bid with more,
  so the 2 is the least sure number of the count (here both hands have at
  least 11).
- **Against the old count**, on the same cases (J at a suit / at notrump):
  the old count seeing partner's whole hand 1.356 / 0.500; this count with
  partner's exact points 1.414 / 0.525, with ranges of 2 points 1.37 / 0.50,
  of 3 points 1.359 / 0.489, of 5 points 1.26 / 0.42, and with only a
  minimum 1.085 / 0.258; the old weights with ranges of 3 points 1.298.
  Splinters, which the old count never sees, are worth 0.08 at a suit, so
  where partner has not splintered this count told in ranges of 3 points is
  about 0.08 below the old count seeing everything.
- **The redeals agree with the lines of 30 and 34.**  Scored by each
  case's gains averaged over its 20 redeals (on the 5,033 sides, about
  10,000 cases a strain), far less noisy than the deal: 30 and 34 get 2.051
  at a suit, against 2.040 for 30½ and 34½, 2.035 for 29½ and 33½, 1.983 for
  31 and 35, and 2.038 for lines fitted by fit (34½ for the grand alone,
  2.057, is within noise); at notrump 0.752, against 0.754 fitted, 0.753 for
  a bonus of ½ and 0.632 for a bonus of 1.
- **A point for each trump beyond eight** does what lines by fit did: fitted
  by fit after it, the lines are flat (30.4, 30.2, 30.3 for 8, 9 and 10+),
  and round lines below the fitted ones (30.3, 34.3) cost nothing, while
  above them they cost (`score_round_slam_lines`).
- **Partner's trumps beyond three** added little once the lines went by the
  fit that you know (+0.14 a trump freely fitted, +0.002 at ½ with the
  lines left where they were); counted from two, with the lines raised to
  match, they are worth more (below).
- **Opposite a splinter**, your honours in the suit are worth less, but by
  double dummy much less than all of them: freely fitted, ⅓ of a point is
  lost for each point of kings, queens and jacks there, and the splinter's
  shortness is worth its full rate.  Not counting those points at all, with
  lines of their own for a splinter, loses 0.16.  Double dummy plays such
  honours better than people do, so the true discount is probably larger
  than this; ½ is a round number on the side of people.
- **The uncontrolled suits** at −1½, −1¾ and −2 a suit score within 0.003,
  and a single point off when any first-round control is missing, the ace
  of trumps too, does as well (see "Controls, after the strength" below),
  which is the rule above.  At notrump −1, −1¼ and −1½ score alike.
- At notrump the same count scores 0.490 (0.503 seeing partner's hand).

**Partner's trumps beyond two** (`score_slam_count_with_partners_trumps`, J
/ averaged over the redeals, the least length kept to a fit of eight):

| At a suit | Lines | J | Redeals |
|---|---|---|---|
| the count without them (a point a trump beyond eight) | 30, 34 | 1.366 | 1.993 |
| + partner's trumps beyond two (the least shown), freely fitted: 0.30 a trump | fitted | 1.381 | 1.998 |
| **+ ½ a trump beyond two, the least shown** | **31½, 35½** | **1.386** | **2.009** |
| + ½ a trump beyond two, partner's mean length given the least | 31½, 35½ | 1.384 | 2.010 |
| + a whole trump beyond two, as up to game | fitted | 1.335 | 1.950 |

Refitted beside them, partner's splinters are worth 0.84 of the seat's rate
and the seat's honours there −0.40 a point, close to the full rate and the
½ off of the count.  Up to game a trump beyond two is worth a whole point
(below), at a slam half of one: at game the trumps of the hand that holds
them stand for its short suits and its ruffs, and at a slam, where the fit
is counted already, much less of that is left.

## Putting the count for people into the bidder

Built behind a switch, `Judged { told }`, which is off in every system: the
judgement then weighs one partner as the calls have told it, counted by the
count for people (`points_formula/people.rs`), instead of averaging over
dealt partners.  What was built is under "As built" at the end of this
section; the rest of it is the design and its measurements.  Dealing stays
where it is good, in reading what a judged bid means.

**What a judged bid shows.**  Today a judged bid shows the hull of the
high-card points of the hands with which the judgement makes it in the
auction's deals ([`Situation::band`]), and the judgement keeps to it.  Over
the judged bids of 2,000 test deals (`spread_of_judged_bids`, 1,380 bids,
about 250 making hands each), that hull is 7½ points wide on average, while
the middle two thirds of those hands span about 3½ points and the middle
80% about 4½, whichever count is used:

| Count | Hull | Middle 80% | Middle ⅔ | SD |
|---|---|---|---|---|
| hcp | 7.53 | 4.64 | 3.56 | 1.78 |
| lhcp | 7.17 | 4.51 | 3.54 | 1.73 |
| shcp | 8.00 | 4.57 | 3.52 | 1.78 |
| own AP (hcp and short suits, at the bid's strain) | 6.83 | 4.41 | 3.46 | 1.67 |
| own ASP (the same, less ½ per unprotected point) | 7.11 | 4.39 | 3.43 | 1.68 |

(These were measured before the SHCP change: "shcp" is the old short high
card points, 3, 2 and 1 for short suits with protected honours counted
twice, halved; "own AP" counted no ½ off for unprotected honours.  Own AP
is now own ASP, which is SHCP in the bid's strain before rounding.)

So a **probable range** (the middle two thirds, say) is as narrow as the
3-point ranges that the count was tuned on, and no count is much tighter
than another, except for games in a suit, where the own AP's middle 80%
spans 3.5 points and hcp 4.4.  (At notrump, own AP and ASP are hcp.)  The
hull would stay the hard bound that the judgement keeps to and that hands
are dealt by; the probable range would be what the booklet, the hover text
and the advice say a judged bid shows, and its midpoint what the count
reads.

As built (`Situation::probable`): the mean of the making hands' high-card
points less and plus their standard deviation, each to the nearest point,
within the hull; for a game, the hands that go on to a slam in its strain
count too.  For a normal spread that is the middle 68%, and the measured
standard deviation, 1.78, makes it 3.56 points wide, the measured middle
two thirds.  The told judgement counts partner by it
(`Convention::probable_bounds`), and the hover text and the advice say it
(with the hull in the hover text, as what the robot makes the bid with);
dealing, and what the judgement keeps to, still use the hull.  In the
match it changed 672 deals and gained nothing: −0.007 ± 0.008 IMPs a deal
undoubled and +0.011 ± 0.010 doubled, paired (Sheets −0.029 ± 0.016, SAYC
+0.001, 2/1 +0.009).  Its narrower range also halves the spread by which
told splits partner for an invitation, which the split by the dealt hands'
spread is to replace.

So the told judgement now reads a judged bid not as that range, cut off
sharply, but as the mean and standard deviation of the making hands'
points (`Situation::points`): partner's points are set to that normal,
the other hands moving with them by their covariances (`Normal::set`).
And for an invitation, which partner accepts with the upper half of its
hands, it counts partner at the means of the two halves of the normal of
partner's points, ± √(2/π) of its standard deviation (`Told::spread`), in
place of the middles of the two halves of partner's narrowest range.
Against the probable range read as a range, that gains 0.017 ± 0.009 IMPs
a deal undoubled and 0.008 ± 0.010 doubled (696 deals changed), and
against the whole range 0.011 ± 0.010 and 0.019 ± 0.011: the told
judgement now loses 0.075 ± 0.017 and 0.094 ± 0.020 (Sheets −0.11, SAYC
−0.05, 2/1 −0.06 undoubled).  The `TOLD` lines refitted to this reading
(log loss 0.3489 from 0.3495) changed 271 deals by −0.005 ± 0.005, paired:
noise, leaving it at −0.080 ± 0.017 and −0.096 ± 0.020.

**Which unit partner's range should be in.**  Told in ranges of 3 points in
each unit in turn (`fit_told_units`, every part fitted freely, J at a suit
with splinters / without them, and at notrump):

| Partner told in | Suits | Suits, no splinters | Notrump | Lines at a suit (12 / 13 tricks) |
|---|---|---|---|---|
| hcp | 1.347 | 1.211 | 0.472 | 29.9 / 33.7 |
| lhcp | 1.392 | 1.324 | 0.508 | 30.8 / 34.4 |
| shcp | 1.378 | 1.330 | | 30.5 / 34.1 |
| own AP | 1.380 | 1.363 | 0.472 | 31.6 / 35.3 |
| own ASP | 1.389 | 1.369 | 0.472 | 31.2 / 34.9 |

(Measured before the SHCP change, as the table above: own AP is now own
ASP.)

A range in partner's own AP or ASP carries its short suits, which an hcp
range tells only when partner splinters: where partner has not, it is worth
0.15 at a suit, almost all that splinters are worth.  A range in ASP needs
the same 1 off as one in lhcp (its lines are 1.3 higher), and one in AP
1½ (1.6 higher); with a range in either, partner's splinters are worth only
a third as much as with one in hcp, since the range has already counted
them.  Partner's told points are worth slightly less than the seat's own
(−0.06 to −0.13 a point, fitted apart), too little to count.

**lhcp less ½ an unprotected point**, as AP takes it off (`fit_told_units`,
`TOLD_UNITS=5`): at a suit it tells the count as much as lhcp (1.3925
against 1.3922; 1.332 against 1.324 with no splinters), and its lines are
0.6 lower, 30.2 and 33.8, so a range in it would need about ½ off rather
than 1.  At notrump it tells less (0.484 against 0.508), as unprotected
honours cost nothing at notrump double dummy, where the count does not take
them off.  It would also change which hands open, which is not measured.

**What the robot would count.**  For each slam, from the seat's hand and
what partner's calls show (`Knowledge`, and the probable range of a judged
bid): the count for people above, through the normal curve with widths 3¾
and 4¼, behind the quick-loser gate, against the game in its strain as
today.  The narrowest range that partner's calls show, after the unit's
shift, gives the midpoint; an open-ended one its minimum plus 2.  A side
suit counts as controlled by partner only once partner has shown it (a cue
bid, a key-card answer).

**Controls, after the strength.**  Players find the strength for a slam
first and then ask for the controls (key cards, cue bids).  The quick
losers are that check, and rule out a small slam in 38% of the cases at a
suit (48% at notrump), and every grand that misses a control: the 1½ a side
suit that neither hand controls already weighs nothing at 13 tricks.  What
the 1½ adds is for one missing control, which the gate allows
(`score_counts_without_controls`, J / averaged over the redeals of 9,700
sides):

| At a suit | Lines | J | Redeals |
|---|---|---|---|
| 1½ off a side suit that neither controls | 30, 34 | 1.359 | 2.034 |
| ¾ off | 30, 34 | 1.345 | 2.025 |
| nothing off, the quick losers alone | 31, 34 | 1.321 | 1.978 |
| nothing off | 30, 34 | 1.254 | 1.934 |

| At notrump | Lines | J | Redeals |
|---|---|---|---|
| 1 off a suit with no ace (or ½: the count is whole, so the same) | 30, 34 | 0.489 | 0.748 |
| nothing off | 31, 34 | 0.456 | 0.696 |

So leaving the controls to the check costs about 0.05, or 3% of what the
count gains, and puts the small slam at 31.  But **a single point when a
first-round control is missing** does as well as the 1½ a suit, or a little
better, so long as the ace of trumps counts too, as a key-card ask finds it
(`score_a_point_for_a_missing_control`):

| At a suit | Lines | J | Redeals |
|---|---|---|---|
| 1½ off a side suit that neither controls | 30, 34 | 1.359 | 2.034 |
| 1 off a side suit that neither controls | 30, 34 | 1.345 | 2.025 |
| 1 off a side suit that neither controls | 30½, 34 | 1.354 | 2.016 |
| **1 off if any control is missing, the ace of trumps too** | **30, 34** | **1.362** | **2.045** |
| the same | 30½, 34 | 1.364 | 2.026 |

(One point a side suit and one point if any side suit is missing score the
same: two missing are always too many quick losers.)  At notrump the 1 off a
suit with no ace is already this rule, for the same reason.  So the count
can be said in the order that players bid, the same at a suit and at
notrump: count without controls and look for a slam at 30; after the ask,
stop with two first-round controls missing, and with one missing go on only
at 31.  Stopping after the ask is at the five level, which these data do not
score (they lump 11 tricks with fewer).

**AP as ASP.**  AP now takes ASP's ½ off for each point of the seat's
honours outside trumps that are not protected, at a suit, so that the
seat's own part of AP is its suit high card points in the trump suit
(`shcp_in`, before rounding down; `own_count`).  With its lines refitted,
that lowers AP's log loss a question from 0.23347 to 0.23267 (left free, the
½ is 0.52).  Taking ½ off for honours in trumps too did no better (0.00001
worse), so SHCP takes nothing off for honours in the suit itself, as ASP
does not.  Of ASP's other parts, refitted on the game count's questions
(`ap_as_asp`, against AP's 0.23267; the seat's short suits are worth 0.00731
to it, and its unprotected honours 0.00079):

- ½ off partner's unprotected honours helps a little (−0.00030; free −0.33).
- The uncontrolled suits no longer help (+0.00007; free −0.54 at a suit and
  −0.85 at notrump), and drop out of both if controls are left to the
  check.
- **Trumps disagree.**  AP without partner's trumps beyond three, which is
  ASP's rule within AP's lines by fit, loses 0.00626, nearly as much as the
  short suits are worth.  And ASP with AP's trumps in place of a point a
  trump beyond eight loses 0.04 (1.320 at its best round lines, 31 and 35;
  1.338 with lines by fit; redeals 1.986 against 2.034;
  `score_slam_count_with_aps_trumps`).  At game it matters which hand holds
  the trumps of a fit; at a slam only how many there are.
- The seat's ½ off where AP does not take it: at notrump it helps a little
  (−0.00013; free −0.31), and added to the opponents' count when they
  declare it helps more (−0.00054; free +0.39 at a suit and +0.41 at
  notrump).  Neither is taken yet: at notrump players count high-card
  points, as notrump ranges are told.
- The ½ off your honours opposite a splinter is not tested at game: the
  game fit never sees a shown short suit.

**Decided: one count of a hand, with trumps counted when totalling.**  A
hand's own points are the same for game and for slams: its high-card
points, its short points (at a suit: a doubleton 1½, a singleton 3, a void
4½, less 1 for each trump short of four) and ½ off each point of its
unprotected honours; at notrump, its high-card points.  The trumps are no
property of one hand, so they are added when the two hands are totalled:
for game, a point for each of partner's trumps beyond three, by AP's lines
by fit; for slams, a point for each trump of the two hands beyond eight, by
the flat lines of 30 and 34.  (The count for people, which cannot see
partner's hand, counts partner's trumps beyond two when totalling: a point
each up to game and ½ for slams, as built below.)  This is AP, which now takes the ½ off for
unprotected honours, and ASP's own part as told in `fit_told_units` ("own
ASP", 1 off as for lhcp).  At a suit it is the hand's suit high card points
in that suit (`shcp_in`), which players are taught.  So a
judged bid shows a range of its own points, which serve the game count and
the slam count alike.

**As built** (`people.rs`, `Told`).  Real auctions tell partner more
roughly than the 3-point ranges above: ranges are often wide or open-ended,
and the opponents' calls and passes say something too.  So partner's
figures are not midpoints but means: the high-card points and the suit
lengths of the three unseen hands are taken as a normal distribution dealt
from the 39 cards the seat does not hold, which is conditioned on each
hand's shown range in turn (with the truncated normal, ±½ for whole
numbers), and partner's are its means, its points to the half point.  An
opener shown 11 to 21 counts about 13½, five or more cards about 5¼, and a
hand that has shown nothing what the passes of the others leave it.  (A
first version, with midpoints and even shares of the unseen cards, ran
partner 1 to 3 points high after wide ranges and a card long, and lost
0.08 IMPs a deal undoubled and 0.19 doubled to the dealt judgement.)

The count at a suit of ours is the seat's own count (`own_count`, SHCP in
trumps before rounding), partner's points, partner's shown short suits at
the seat's rates less ½ for each point of the seat's honours below the ace
there, and:

- up to game, a point for each of partner's trumps beyond two, and 2 off
  for each trump that the fit is short of six (`SHAPE`); against the `TOLD`
  lines by tricks and fit, fitted at the judgement's own decision points in
  the auctions of the published data (`fit_told_shapes`, below);
- for a slam, ½ for each of partner's trumps beyond two (`SLAM_TRUMP`) and 1
  off if a first-round control is missing, against 31½ and 35½ less a point
  for each trump beyond eight (the seat's and partner's mean length).  A
  control that partner has not shown counts by the chance that it holds
  it (`Told::ace_chance`): partner's points less 3 over the points the seat
  lacks less 9 (`ACE_BASE`), so the three unseen hands' chances add up to
  1.  Partner's share of the missing points (no base) is too flat a chance,
  since an ace is a lump of 4 points: off by up to 0.17 on the test deals,
  where a base of 3 is within 0.04 in every bin and as good by log loss as
  Bayes from partner's points (0.6161 against 0.6152 a question;
  `ace_chance_on_the_deals`).  Counting every unshown control as missing,
  as the slam data's known controls had it, cost 0.016 ± 0.005 IMPs a deal
  in the match.  An auction should find the controls with a convention
  before a slam; the chance is for when interference stops one.

At notrump it is the two hands' high-card points, against the `TOLD` lines
up to game and 30 and 34 for slams, with 1 off a suit with no ace for a
slam.  When the opponents declare a suit, it is 40 less our high-card
points, less our stack of their trumps, and up to game their `SHAPE`: a
point for each trump beyond two in the hand that has shown more of them,
and 2 off for each that their fit is short of six.

Why the trumps stand in for the short suits up to game
(`count_partner_as_told`, log loss a question on 2,000 test deals' ~1
million questions; fitted weights 0.91 and 2.11 for ours, 0.99 and 2.18 for
theirs):

| Partner's shape counted as | Both sides | Ours | Theirs |
|---|---|---|---|
| nothing | 0.3611 | | |
| partner's likely short suits, from its length distributions | 0.3583 | 0.3550 | 0.3616 |
| the shortest suit that its shown suits leave it for sure | 0.3594 | 0.3580 | 0.3611 |
| a table of how many suits it has shown by the cards in them | 0.3610 | 0.3606 | 0.3615 |
| **trumps beyond two, and the fit short of six** | **0.3495** | **0.3488** | **0.3502** |
| the same, refitted with judged bids read by their mean and SD and unshown aces by their chance | 0.3489 | 0.3482 | 0.3497 |
| *(partner's hands dealt to fit the calls, the judgement today)* | | *0.3460* | *0.3508* |
| *(partner's own hand)* | | *0.2264* | *0.2365* |

The likely short suits were the first version, but no player can work them
out at the table.  Beside the trumps, which side suits a hand has shown
adds little (−0.6 a shown side suit for partner, +0.2 for the opponents).
Most of the gain on their side is new: their count had no shape before.
The 2 off a trump short of six is the lines' own fault: they go no lower
than six trumps, and could not tell a 6-card fit from a 4-card one.
Partner's shown short suits come up at only 90 of a million of the
judgement's questions up to game, too few to fit, so they take the slams'
rates.

**Partner's shapes, and how well its points are known.**  Counted by
partner's mean lengths with a fixed width for each column, the told
judgement weighed games about half where the dealt one weighed them 0.6,
and lost most where it stopped in a part score and the dealt one bid game.
Two things that dealing partner's hands does without being told, and that
the count for people did not:

- **Partner's trumps are a spread, not a number.**  The count at a suit
  steps with partner's trumps (a point a trump beyond two, 2 off a trump
  short of six, and the column of the fit), so it is not linear in them,
  and the count at partner's mean length, rounded, is not the mean of the
  counts.  So partner as told is now partner's shapes (`Told::shapes`):
  the normal distribution of its lengths that gives its means, taken at
  each shape of whole lengths within what it has shown, with a twelfth
  added to each variance for the rounding; the likeliest shapes that make
  up all but a thousandth of the weight.  The judgement weighs each as it
  weighs a dealt partner, by its weight.
- **The width grows with what is not known of partner's points.**  A count
  that knew partner's points would have a curve of some width w; partner's
  points as told have a standard deviation `Told::sd`, from about 0.8 after
  a 15–17 notrump to 3½ after a pass, and the curve of the count with them
  is the convolution, of width √(w² + sd²).  The slams' widths were fitted
  with partner told in ranges of three points, so they already hold that
  range's variance, 2/3, which sd² takes the place of.

The lines and the w of each column, refitted by maximum likelihood with
both (`fit_told_shapes`, 2,000 training deals, the lines kept rising with
the tricks), against the test deals' questions up to game:

| Partner told as | Log loss | Ours | Theirs |
|---|---|---|---|
| its mean shape, one width a column (as before) | 0.3488 | 0.3481 | 0.3496 |
| its mean shape, width √(w² + sd²) | 0.3479 | | |
| **its shapes, width √(w² + sd²)** | **0.3415** | **0.3406** | **0.3425** |
| *(the whole count over the dealt partners)* | *0.3439* | *0.3388 at a suit* | *0.3433 at a suit* |

Most of the gain is the shapes: the chance at a suit averaged over
partner's trump lengths, with the dealt partners' lengths, was 0.3373
ours and 0.3419 theirs where the rounded length gave 0.3443 and 0.3482
at best.  Told now beats dealing on these questions, as the count for
people is fitted to them and the whole count is not.

The match (`match_told_against_dealt`, 20,000 test deals, the told
judgement's team against the dealt one, double dummy) loses −0.033 ±
0.016 IMPs a deal undoubled and −0.043 ± 0.018 doubled when two or more
down (Sheets −0.088, SAYC +0.015, 2/1 −0.024 undoubled).  By mean shape
and fixed widths it lost −0.086 ± 0.016 and −0.113 ± 0.019 (Sheets
−0.12, SAYC −0.07, 2/1 −0.07); the shapes and the widths up to game
brought it to −0.038, and widening the slams' curves too gained 0.005 ±
0.002, paired over the 11 deals it changes.  The lines must rise with the
tricks: a first fit, which let a column's lines below the fewest tricks
it reached fall freely, lost 0.71 a deal, as the lines below four tricks
go on by the spacing of the lowest two and gave no chance of taking a
trick at all.  What Sheets still loses is mostly slams (3NT where dealing
bids 6NT, 0.06 a deal of its 0.09) and notrump games it passes.  The chance by
Bayes in place of the base of 3 changed 7 deals, by −0.0006 ± 0.0014.  Before unshown
controls counted by their chance it was −0.101: of that, slams cost
0.056 a deal and missed games 0.033, by the final contracts of the deals
where the auctions part.  With partner's
trumps counted up to game but not for slams it was −0.078 and −0.108, so
the slam half point costs 0.023 ± 0.008 a deal, paired over the 241 deals
it changes, where the slam data say it gains.  It is kept: the slam data
tell partner's hand as good slam bidding would, and the robot's slam
bidding does not yet show controls, splinters or narrow ranges, so the
match weighs the count in auctions that do not tell it what it is built to
use.  `explain_told_partings` prints what each side thought where the
auctions part.  After partner's judged bids, dealing knows the hands the
judgement bids with, while told sees only the bid's whole range: the
probable range above would close some of that.

**Open questions.**

- Whether the judgement should keep to its range in own points, rather than
  in hcp: `HandValuation::shcp_in` is that count, by suit.  A judged bid's
  own points are at its own strain; where the contract ends in another, its
  short points differ.
- Whether the robot should cue bid or ask before a slam where partner's
  controls are not known, which tables have entries for in a few auctions
  only.

## The data

All on the `tricks-data` release of the repository, downloaded once into
`target/tricks-data` by the tests and checked by their SHA-256:

- `dd-best-lead-80k.jsonl.gz`: 80,000 deals of the published data (seeds 0 to
  99,999 but those 1 mod 5), each bid by its system and every contract solved
  double dummy before the lead (`bid-data --resolve`).  `datagen::best_lead_records`
  reads it.  Seeds 2, 3 and 4 mod 5 are the training deals (`is_training`):
  the lines are fitted to those 60,000.  The experiments read the same file,
  unzipped, through `PURE_DATA`.
- `target/slam-redeal/redeal-20.jsonl` (not published; local, growing): for
  sides in slam range, every strain solved 20 times with the opponents' cards
  redealt.  Only the true-ceiling experiment reads it.

## Refitting the lines

When the count changes, or the data do, the lines must be refitted, and
`the_slam_lines_are_the_fit_of_the_published_best_lead_data` fails until they
are:

```bash
cargo test -p robot --release fit_slam_lines -- --ignored --nocapture
```

It prints the twelve rows of `SLAM` as Rust (a few seconds); paste them over
the table in `points_formula.rs`.  The sheet, the advice and the judgement
all read that table, so nothing else needs to change.  The ordinary test
then passes.

Check them against the redeals with `slam_lines_against_the_redeals`
(`REDEAL_DATA`), which fits a shift of each line and a scale of its width to
the share of each case's redeals that make.  On 5,033 sides the 12-trick
lines are within 0.3 points (8 trumps −0.10 on 4,600 cases, notrump −0.30 on
6,456), and the 13-trick lines at a suit look about ½ point low (+0.45 with
8 trumps, +0.60 with 9, on 2,000 and 850 cases), with wider widths; the log
loss gains at most 1.6%.  They were not refitted, since the robot is to move
to the count for people.

## Changing a weight or adding a part

1. **The part.**  A part is a `Part` with an amount, a whole number from both
   hands, worked out in `amounts` (only for `ours`; at a suit or notrump as it
   applies).  Add the variant, raise `PARTS`, give it a name in
   `advice.rs`'s `part_text`, and a weight in `SLAM_WEIGHTS` (row 0 our suit,
   1 our notrump, 2 and 3 theirs).  `WEIGHTS`, the count up to game, gives it
   0.
2. **Refit the lines** (above).
3. **Score it** against the count before, paired:

   ```bash
   PURE_DATA=$PWD/target/slam-dd/dd-80k.jsonl DUMP_TODAY=/tmp/gain-new ONLY_TODAY=1 \
     cargo test -p robot --release human_slam_counts -- --ignored --nocapture
   ```

   It prints J for this count and the ceiling (`ROW suits: today's count …`),
   and with `DUMP_TODAY` writes each case's gain to `/tmp/gain-new-suits` and
   `-notrump`.  Do the same with the old count (`/tmp/gain-old`), and take
   the mean and standard error of the differences, line by line.  A
   difference under two standard errors is not worth a part a player must
   count.  Without `ONLY_TODAY` it also fits the `HUMAN` candidates, which
   says what weight the data would give a new part before you choose one.
   Add it to `HUMAN` and to `human()` to see.
4. **Update the words**: the sheet's Slams section (`sheet_body.html`), the
   test `each_part_counts_what_it_says`, and the advice tests that name a
   part (`advice_names_what_the_count_for_slams_takes_off`).
5. If the smallest slam threshold changes much, check `compete::SLAM_COUNT`,
   the quick prefilter below which the judgement does not look for a slam.

Context switches for the experiments (environment variables read by
`convention.rs`): `MIN_HCP` (11, each hand's least points), `MIN_FIT` (8),
`BALANCED=1` (both hands balanced), `VUL=1` (vulnerable).  Check a change
vulnerable too before believing it.

## The experiments

All ignored tests in `points_formula/convention.rs`; each needs `PURE_DATA`.
A sender/receiver model: partner sends one of K messages by thresholds on a
statistic of its hand, the seat decides by a probit of its own hand and the
message, fitted out of fold (5 folds by seed), and J is the mean IMPs over
game.  The search for thresholds is a coordinate search.

| Test | What it says | Time |
|---|---|---|
| `notrump_points_convention` | rung 1: thresholds on partner's points, J by K | minutes |
| `suit_points_and_trumps_convention` | rung 4: points and trumps, J by K | half an hour |
| `suit_ceiling`, `notrump_ceiling` | J seeing both hands, in levels | half a minute |
| `rank_features` (`ROUNDS`) | greedy order of everything in both hands | minutes |
| `suit_control_conventions` (`RANGES`) | point ranges × controls messages | minutes |
| `count_conventions` (`RANGES`) | ranges of partner's part of the count × controls, suits and notrump | minutes |
| `human_slam_counts` | the human-sized candidates, and today's count | a minute |
| `true_ceilings` (`REDEAL_DATA`) | the best possible, by redealt opponents | a minute |
| `fit_told_slam_parts` | partner told in ranges: every part fitted freely | a few minutes |
| `score_told_human_counts` (`RANGE_WIDTH`, `SPLINTERS`) | partner told in ranges: round counts, lines fitted | a few minutes |
| `score_round_slam_lines` | the count for people against round lines, a point a trump beyond eight | a few minutes |
| `score_round_notrump_lines` | the same at notrump, and a bonus for notrump | a few minutes |
| `fit_told_units` (`RANGE_WIDTH`, `TOLD_UNITS`) | partner told in hcp, lhcp, shcp, own AP or own ASP, parts fitted freely | ten minutes |
| `score_counts_without_controls` (`REDEAL_DATA`) | the count for people with less or nothing off for controls, the quick losers alone | a minute |
| `score_a_point_for_a_missing_control` (`REDEAL_DATA`) | a point off when a first-round control is missing, the ace of trumps too | a minute |
| `score_slam_count_with_aps_trumps` (`REDEAL_DATA`) | the count for people with AP's trumps in place of a point a trump beyond eight | a minute |
| `score_slam_count_with_partners_trumps` (`REDEAL_DATA`) | the count for people with partner's trumps beyond two, freely weighted, at ½ and at 1, and the splinters weighed afresh beside them | a few minutes |

The count for people as the robot uses it is tested on real auctions by
ignored tests in `compete/tests.rs`, which need only the published data:
`count_partner_as_told` (`TOLD_DEALS`, log loss at the judgement's decision
points up to game by partner's mean shape; prints the fit of `SHAPE`'s
weights), `fit_told_shapes` (`TOLD_DEALS`; fits the `TOLD` lines and widths
with partner's shapes and the widths by sd, and prints them with the log
loss; seven minutes), `match_told_against_dealt` (`COMPETE_DEALS`, `SCORE_OUT`; ten
minutes for 20,000 deals) and `explain_told_partings` (`PARTED`).

## Heavy jobs

The redeals are solved by `robot/src/bin/slam-redeal.rs`: for each side in
slam range it solves every strain 20 times with the opponents' cards redealt,
and appends one line a side, so that it resumes where it stopped.  The
solver's table of bounds grows without limit within one deal, so each solve
gets a fresh solver with `with_table_limit`.  Run it, and any long test, in a
memory-capped scope so that it cannot take the machine down:

```bash
systemd-run --user --scope -p MemoryMax=4G -p MemorySwapMax=0 --unit=slam-redeal \
  target/release/slam-redeal --data target/slam-dd/dd-80k.jsonl \
  --out target/slam-redeal/redeal-20.jsonl --sides 20000 --redeals 20 --threads 8
```

(`systemctl --user reset-failed slam-redeal.scope` first if a scope of that
name has failed before.)  About 7 seconds a side on 8 threads, peak about
2 GB.

## Fits short of six, and balanced hands

**The whole count takes 2 off a trump short of six** (`Part::ShortFit`), ours
and theirs, as the count for people does: its lines go no lower than six
trumps, so a 4-card fit counted as a 6-card one.  Left free
(`fit_points_formula`), the weight is −2.12 for ours and −2.42 for theirs,
and at −2 the log loss falls from 0.2327 a question to 0.2146, nearly all
of the 0.019 that freeing every weight gains; the "6 or fewer" columns'
lines fall about 1.2 points, to six trumps' own (`WHOLE`, and `SLAM`
likewise).  The robot's judgement seldom weighs such fits, so in the match
it changed 130 deals by +0.002 ± 0.003 IMPs a deal undoubled and
−0.006 ± 0.004 doubled, paired against the told team: noise.

**Balanced hands** (`BALANCED=1`, both hands balanced, 7,580 suit cases and
10,492 notrump of the 80,000 deals).  Every part fitted freely
(`fit_told_slam_parts`, midpoint and least trumps, 12 / 13 tricks): the
parts that read shape are worth about half as much as over all hands (the
seat's short points 0.57 / 0.92 against 0.97 / 0.92, its unprotected
honours −0.14 against −0.51, partner's trumps beyond three 0.07 against
0.32, uncontrolled side suits −1.27 against −1.88), with lines a little
lower (30.8 / 34.8 against 31.1 / 35.1); at notrump the 12-trick line is
about a point higher (30.9 against 30.0), with less off for a suit with no
ace (−0.61 against −1.33).  The count for people's own weights hold
(`score_slam_count_with_partners_trumps`): partner's trumps beyond two,
free, are worth 0.15 with flat lines (0.30 over all hands), and of the
fixed lines, ½ a trump at 31½ and 35½ is still the best (J 0.428, against
0.424 for no trumps at 31 and 35).  Balanced hands hold few of the
features the count reads, so the count leans less on them there without
needing a count of its own.

## What is left

- **Bring the robot to the count for people.**  The told judgement is built
  but off, and loses 0.033 ± 0.016 IMPs a deal to the dealt one, level in
  SAYC and 2/1, and 0.09 in Sheets, mostly at slams, whose lines were fitted
  to partner's mean shape on the slam data and not refitted with its
  shapes.  Left: slam bidding
  that shows controls, splinters and narrow ranges, which the slam count is
  built to use.  The advice now does the count for people for the
  judgement's suggested bid (`people_text`), and the points sheet has a
  section on it with its own thresholds (`Sheet`'s `People`).
- **Partner's view.**  J here is for a seat that sees both hands.  How much
  the auction can tell (cue bids, key-card asks) is what the box conventions
  began to measure; a second round (ask, then answer) is not built.  Then
  decide whether to ask by the value of the answers: split partner's hands
  by the answer each would give, and weigh the best contract after each
  against the best without asking.  Score it on slam-range test deals:
  responses to splinter variants (a small singleton, a void only, an 8-card
  fit) with no change to the judgement between them, and auctions with
  Blackwood and with cue bids; each should gain over its baseline.
- **The contract rules still place games and slams** in uncontested SAYC
  and 2/1 auctions (`contract_known`), so the judgement's slams are only
  those where the rules place nothing.
- **Partner's hands are dealt by the hull** of a call's fits, as are the
  quick losers: after "no aces or four" a hand with no ace should know that
  partner has all four, since a side with none holds at most 24 points.
  Dealing fit by fit would.
- **Timing.**  The dealer compares 11 counts of a suit where it compared 4,
  and reading a judged auction went from about 133 ms to 199 ms (native, one
  thread) with the longer count, unexplained; neither has been timed since
  against the `bidding` benchmarks.
- **The true ceiling** on more sides, once the redeal job has run longer
  (5,033 of the 15,344 sides in range are solved).
- The first three columns of the table at 13 tricks rest on few deals with
  6 or 7 trumps; a grand there is rare and the gate rules most out.
