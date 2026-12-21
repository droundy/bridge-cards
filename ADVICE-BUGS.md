# Bidding advice bugs seen in play

Bugs seen while playing `text-game` (PR #111) with AI players. Each entry says
how sure we are, the position, and where to look. Fix them as they come up and
take their entries out.

To look at one with `text-game`: `text-game new t.json --seed SEED --system sayc --humans south`,
then `text-game show t.json --seat south`. The seed deals the same hands
(`robot::datagen::deal`).

## Confirmed

### A splinter bid without a short suit

Seed 1155134864, SAYC. South is dealt `S 964  H Q93  D KQJ5  C K86` (11 HCP,
3-3-4-3). The auction is S pass, W pass, N 1D, E pass, and South to call. The
advice says "Suggested: 3♠ Splinter (4+ card support, a singleton or void)".
The robot made the same bid at the table when it was South.

The meaning it gives is "at most 3♠, at most 3♥, 4+♦, 10–12 high card points,
at most 1 high card point in ♠ and 10+ outside ♠". Nothing there needs a
singleton or void, so any hand with three spades and no honour in them
qualifies, while the text promises shortness. The 3♥ splinter has the same
bounds.

Cause (found by reading): in `add_splinters` (`robot/src/ai.rs`), the entry
first sets `max.length[short] = 1`, then, for an opening below hearts (1C or
1D), sets `max.length[Hearts] = 3` and `max.length[Spades] = 3` to deny a four
card major. When the splinter suit is itself a major, that second step
overwrites the 1 with a 3, so 3♥ and 3♠ over 1C and 1D allow three cards. Fix:
deny the major only in the suits that are not the splinter suit. The same
function serves Sheets, SAYC and 2/1. Check that the robot stops bidding it on
this hand.

### Advice text that stops at "needs."

Seed 1155134864, SAYC. North holds `S KQT  H AJ5  D AT9862  C 2`; the auction is
S pass, W pass, N 1D, E pass, S 3D, W pass, and North to call. In "Every bid",
the "Other" row reads "5♦ Game: needs." with nothing after it.

Six agents also saw "Judgement: needs." (and "Gerber: needs.") with no threshold,
in the "Every bid" rows for 5-level bids, 6NT, 7NT, X and Gerber, in other
positions. These seem to be calls that the
judgement weighs and nothing else describes.

Where to look: `comparison` in `robot/src/ai/advice.rs` ends with
`lead + "needs" + self.misses + "."`; when `misses` is empty, the sentence stops
at "needs".

## Reported, not checked

These came from AI players' reports and have not been looked at.

- Seed 4232972215, SAYC. West (`7 HCP, 5-4-4-0`) after S 1D, W pass, N pass,
  E 2C: the advice said partner's 2C would make about 1% and suggested 2NT at
  about 3%, which looks worse than the pass it was weighed against.
- Seed 1155134864, SAYC. East after N 3NT: the advice gave "their 3NT would
  make about 61%" in one place and "about 100%" in another for the penalty
  double.
- Bid board tooltips for West's judged bids (first run, before the board was
  replaced) gave "robot makes it with…" ranges that did not match the hand.
- The advice calls the opponents "right-hand" and "left-hand" in ways that
  were confusing from North or South.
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
- Advice wording "since you have forced to game" is garbled (several players).
- A 2NT rebid was described as "balanced 18-19" for a 2-3-3-5 hand.
- A 4H preempt was suggested with 11 high card points and eight hearts.
- A Stayman answer of 2S was suggested while the 2D row said "at most 3
  spades".
- Michaels 2D is described as "Both majors Forcing", though a partner passed it.
- More unfinished "needs." rows: "Gerber", "Raise" and "Game", as well as the
  "Judgement" ones, in many positions.
