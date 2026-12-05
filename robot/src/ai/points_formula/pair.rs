//! The second natural bid: partner continuing from a natural bid that the
//! points formula made.
//!
//! When our side declares a suit, the whole count of [`count`](super::count)
//! splits into two parts: the bidder's own part ([`own_points`]: its
//! high-card points, its short suits outside trumps and its honours that are
//! not protected), which only the bidder can see, and partner's part
//! ([`partner_points`]: partner's high-card points and trumps beyond three,
//! standing for partner's short suits), which the bidder takes from what
//! partner's calls showed.  So the bidder's count is its own part and
//! partner's part, and a natural bid by the formula shows a band of counts
//! ([`shown_band`]).
//!
//! Partner knows what its own calls showed, so it knows what the bidder
//! assumed of its part, and can work out the bidder's own part: the middle
//! of the band less that.  Adding its own part, in place of the part the
//! bidder assumed, gives the pair count, both hands' own parts, which is
//! weighed against lines of its own ([`pair_chance`]): the count at which a
//! contract makes half the time.  [`continuation`] does all of that.
//! Partner must not add its own part to the bidder's count, since the
//! bidder's count already has partner's short suits in it, as trumps beyond
//! three; nor its own part to the bidder's average part, which counts its
//! short suits twice.
//!
//! The pair lines, like those of the parent module, are where the contract
//! made half the time in the double-dummy data (the training deals, seed 2
//! to 4 mod 5), but with the tricks of the better declarer of the two hands.

use super::{chance_at, game_tricks, normal, unprotected_honours, whole_short_points, Counting, Play, REAL_PLAY_NOTRUMP, REAL_PLAY_SUIT};
use bridge_deck::{Cards, Suit};

/// A hand's own part of our side's whole count in `strain` (`None` for
/// notrump): at a suit, its high-card points, and its short suits outside
/// trumps (a doubleton 1, a singleton 2, a void 3, less 1 for each trump it
/// holds fewer than 4, never below 0), less 1 for each honour that is not
/// protected (a singleton king, queen or jack, a doubleton queen or jack);
/// at notrump, its high-card points less ½ for each such honour.
pub fn own_points(hand: Cards, strain: Option<Suit>) -> f64 {
    let hcp = f64::from(hand.values().hcp);
    let honours = unprotected_honours(hand) as f64;
    let Some(trumps) = strain else {
        return hcp - 0.5 * honours;
    };
    let mine = hand.in_suit(trumps).len();
    let short: usize = Suit::ALL.into_iter().filter(|&s| s != trumps).map(|s| whole_short_points(mine, hand.in_suit(s).len())).sum();
    hcp + short as f64 - honours
}

/// A hand's part of its partner's whole count in `strain` (`None` for
/// notrump): its high-card points, and at a suit 1 for each of its trumps
/// beyond three, which stand for its short suits that partner cannot see.
pub fn partner_points(hand: Cards, strain: Option<Suit>) -> f64 {
    let hcp = f64::from(hand.values().hcp);
    let beyond = strain.map_or(0, |trumps| hand.in_suit(trumps).len().saturating_sub(3));
    hcp + beyond as f64
}

/// The pair lines (7 to 11 tricks) and the width at a suit, by our side's
/// trumps (6 or fewer, 7, 8, 9, 10 or more): the pair count at which the
/// contract made half the time, double dummy, on 210,000 deals' training
/// part.  The width is the median over the levels of the spread of counts
/// between a quarter and three quarters, over 1.349.
const PAIR_SUIT: [([f64; 5], f64); 5] = [
    ([23.4, 25.8, 28.3, 30.6, 33.1], 3.34),
    ([19.1, 21.4, 23.8, 26.1, 28.8], 2.41),
    ([16.8, 19.3, 21.7, 24.3, 27.0], 2.45),
    ([14.7, 17.6, 20.2, 23.0, 25.8], 2.63),
    ([13.1, 16.0, 19.1, 22.4, 25.2], 2.89),
];

/// The pair lines (7 to 9 tricks) and the width at notrump.
const PAIR_NOTRUMP: ([f64; 3], f64) = ([19.2, 20.9, 22.7], 2.31);

/// The chance that our side, with `fit` trumps (`None` at notrump), takes at
/// least `tricks` tricks when the pair count (both hands' [`own_points`]) is
/// `pair_count`: the normal curve of the count less the pair line, over its
/// width, with what real play costs added to the line for [`Play::Real`].
/// `None` for a contract below the one level or above the five (at notrump,
/// above game).
pub fn pair_chance(play: Play, fit: Option<usize>, tricks: usize, pair_count: f64) -> Option<f64> {
    let (line, width, real) = match fit {
        None => {
            let (lines, width) = PAIR_NOTRUMP;
            (*lines.get(tricks.checked_sub(7)?)?, width, REAL_PLAY_NOTRUMP)
        }
        Some(fit) => {
            let (lines, width) = PAIR_SUIT[fit.clamp(6, 10) - 6];
            (*lines.get(tricks.checked_sub(7)?)?, width, REAL_PLAY_SUIT)
        }
    };
    let line = if play == Play::Real { line + real } else { line };
    Some(normal((pair_count - line) / width))
}

/// The bidder's whole counts that a natural bid at `level` in `strain`
/// (`None` for notrump), with `fit` trumps between the two hands (unused at
/// notrump), shows, from least to most: those at which the points formula
/// ([`chance_at`] in whole points) gives that level at least half and the
/// next level up less than half.  A count at a suit is whole, and at
/// notrump it can end in a half.  `None` when the next level is above game,
/// or no count shows the bid.
///
/// It assumes that the bidder counted as the formula does, knew our side's
/// trumps (so partner's trumps beyond three), bid the highest level that
/// makes at least half the time, and stopped below game for want of the
/// count, not for any other reason.
pub fn shown_band(play: Play, level: usize, strain: Option<Suit>, fit: usize) -> Option<(f64, f64)> {
    let tricks = level + 6;
    if !(7..game_tricks(strain)).contains(&tricks) {
        return None;
    }
    let fit = strain.map(|_| fit);
    let step = if strain.is_some() { 1.0 } else { 0.5 };
    let makes = |tricks: usize, count: f64| chance_at(Counting::Whole, play, true, fit, tricks, count).is_some_and(|chance| chance >= 0.5);
    let counts = (0..=120).map(|i| f64::from(i) * step);
    let mut shown = counts.filter(|&count| makes(tricks, count) && !makes(tricks + 1, count));
    let least = shown.next()?;
    Some((least, shown.next_back().unwrap_or(least)))
}

/// What partner makes of a natural bid by the points formula, for deciding
/// whether to bid the next level up: see [`continuation`].
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Continuation {
    /// The bidder's counts that the bid shows ([`shown_band`]).
    pub band: (f64, f64),
    /// The bidder's own part, as partner works it out: the middle of the
    /// band less what the bidder assumed of partner's part.
    pub bidder_own: f64,
    /// Partner's own part ([`own_points`]).
    pub own: f64,
    /// The pair count: the two own parts.
    pub pair_count: f64,
    /// The chance of making the next level up, by the pair count
    /// ([`pair_chance`]).
    pub chance: f64,
}

/// Partner's continuation from the bidder's natural bid at `level` in
/// `strain` (`None` for notrump), with `fit` trumps between the two hands
/// (unused at notrump), when the bidder `assumed` partner's part
/// ([`partner_points`]) from what partner's calls showed, and partner holds
/// `hand`: the bidder's own part is taken as the middle of the band that the
/// bid shows less `assumed`, partner adds its own part to make the pair
/// count, and the chance of the next level up is that of the pair count.
/// `None` when the next level is above game.
///
/// Besides what [`shown_band`] assumes, it takes the bidder's count to be
/// anywhere in the band alike, and both hands to know what the bidder
/// assumed of partner.
pub fn continuation(play: Play, level: usize, strain: Option<Suit>, fit: usize, assumed: f64, hand: Cards) -> Option<Continuation> {
    let band = shown_band(play, level, strain, fit)?;
    let bidder_own = (band.0 + band.1) / 2.0 - assumed;
    let own = own_points(hand, strain);
    let pair_count = bidder_own + own;
    let chance = pair_chance(play, strain.map(|_| fit), level + 7, pair_count)?;
    Some(Continuation { band, bidder_own, own, pair_count, chance })
}

#[cfg(test)]
mod tests;
