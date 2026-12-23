# Bidding advice bugs seen in play

Bugs seen while playing `text-game` (PR #111) with AI players. Each entry says
how sure we are, the position, and where to look. Fix them as they come up and
take their entries out.

To look at one with `text-game`: `text-game new t.json --seed SEED --system sayc --humans south`,
then `text-game show t.json --seat south`. The seed deals the same hands
(`robot::datagen::deal`).

## Reported, not checked

These came from AI players' reports and have not been looked at.

- Seed 4232972215, SAYC (the board's dealer is now East, so the auction below
  no longer arises as written). West (`7 HCP, 5-4-4-0`) after S 1D, W pass, N
  pass, E 2C: the advice said partner's 2C would make about 1% and suggested 2NT at
  about 3%, which looks worse than the pass it was weighed against.
- Seed 1155134864, SAYC. East after N 3NT: the advice gave "their 3NT would
  make about 61%" in one place and "about 100%" in another for the penalty
  double.
- Bid board tooltips for West's judged bids (first run, before the board was
  replaced) gave "robot makes it with…" ranges that did not match the hand.
- The advice calls the opponents "right-hand" and "left-hand" in ways that
  were confusing from North or South. (They are named by where they sit
  relative to the reader, as `advice` does it, so this is wording at most.)
- No competitive 2H was listed after a 1NT overcall, for a hand with 16 points
  and five hearts that passed.
- "Every bid" gives no Stayman or transfer rationale for a passed hand.
- North's 5D jump had no tooltip marking it as a sign-off, and the 3D limit
  raise's said only that it "places the contract".
- Seed 3325132160, SAYC. After S 1H, W pass, N 2NT (Jacoby), a player's 4D,
  meant as a splinter, was described as "Judgement 6+ diamonds", so partner read
  it as a diamond suit.
- The "Every bid" table gave different chances for the same contract in two
  lines: 3NT 68% in the suggestion and 98% in the penalty double (several
  players, several auctions), and 4S 49% against 94%.
- A 2NT rebid was described as "balanced 18-19" for a 2-3-3-5 hand. (That is a
  balanced shape, 5332, so this is probably no bug.)
- A 4H preempt was suggested with 11 high card points and eight hearts.
- A Stayman answer of 2S was suggested while the 2D row said "at most 3
  spades".
- Michaels 2D is described as "Both majors Forcing", though a partner passed it.
- Seed 285321507, SAYC, board 1 (stage 1 `full` runs). The advice suggested 2C
  (22 or more) for a hand of 21 points. Another player's 3SX at the same board:
  over 3S doubled the advice said "about 8%" that it makes, and it made.
- Seed 2645009509, SAYC, board 5. A 4H was described as showing four or more
  hearts, but the bidder held three, and the pair played a 4-3 fit.
- A Pass was suggested over partner's 4H when the player held a hand that
  wanted a slam (partner had AKQJ9654 of hearts), and "no bid fits" was shown
  over 3S with no suggestion (stage 1 players; the boards were not recorded).
- A 2C overcall and a later 3C made with five clubs, where the text said 6+
  (a Sonnet player in stage 1; the board was not recorded).
