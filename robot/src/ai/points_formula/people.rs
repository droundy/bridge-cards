//! The count for people: the count of our side's points that a player can
//! make at the table, from the seat's own hand and partner's hand as the
//! calls have told it, the same for games and for slams
//! (`robot/slam-model.md`).  Partner's points are a single number from the
//! range its calls have shown, and its cards in each suit another, each
//! the mean of the hands that fit what the calls have shown; the seat's own
//! hand is its suit high card points in the trump suit (`shcp_in`, before
//! rounding down), and partner's short suits count as likely as the calls
//! make them (for slams, once shown).  The count is the same function for every
//! contract; only its weights and its lines differ between the contracts up
//! to game, which are fitted to the deals at which the judgement bids
//! ([`TOLD`]), and slams, at the lines of 30 and 34 points.

use super::{density, normal, own_count, short_halves, stack, Table, REAL_PLAY_NOTRUMP, REAL_PLAY_SUIT};
use bridge_deck::{HandValuation, Suit};

/// What a hand's calls have shown of its points, in high-card points: the
/// ranges of every count that they bound, each taken 1 lower if it is in
/// long or suit high card points, as the count for slams found
/// (`robot/slam-model.md`), and put together.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum Range {
    /// At least the first and at most the second.
    Between(f64, f64),
    /// At least this, with no most.
    AtLeast(f64),
    /// At most this, with no least.
    AtMost(f64),
    /// Nothing.
    Nothing,
}

impl Range {
    /// What the bounds `(min, max)` of a hand's calls show of its points.
    pub(crate) fn of((min, max): &(HandValuation, HandValuation)) -> Range {
        let most = HandValuation::MAX;
        // Each count's least, most, most possible, and how far it reads
        // above high-card points.
        let mut counts = vec![
            (f64::from(min.hcp), f64::from(max.hcp), f64::from(most.hcp), 0.0),
            (f64::from(min.lhcp), f64::from(max.lhcp), f64::from(most.lhcp), 1.0),
            (f64::from(min.shcp2) / 2.0, f64::from(max.shcp2) / 2.0, f64::from(most.shcp2) / 2.0, 1.0),
        ];
        counts.extend(Suit::ALL.map(|suit| (f64::from(min.shcp_in[suit]), f64::from(max.shcp_in[suit]), f64::from(most.shcp_in[suit]), 1.0)));
        let least = counts.iter().filter(|c| c.0 > 0.0).map(|&(lo, _, _, shift)| (lo - shift).max(0.0)).reduce(f64::max);
        let most = counts.iter().filter(|c| c.1 < c.2).map(|&(_, hi, _, shift)| (hi - shift).max(0.0)).reduce(f64::min);
        match (least, most) {
            (Some(lo), Some(hi)) => Range::Between(lo, hi.max(lo)),
            (Some(lo), None) => Range::AtLeast(lo),
            (None, Some(hi)) => Range::AtMost(hi),
            (None, None) => Range::Nothing,
        }
    }

    /// The least and the most points, with none and all 37 where nothing
    /// is shown.
    fn bounds(self) -> (f64, f64) {
        match self {
            Range::Between(lo, hi) => (lo, hi),
            Range::AtLeast(lo) => (lo, 37.0),
            Range::AtMost(hi) => (0.0, hi),
            Range::Nothing => (0.0, 37.0),
        }
    }
}

/// The counts of the three hands that the seat does not see, their points
/// or their cards in each suit, as a normal distribution: dealt from the
/// cards that the seat does not hold, and then conditioned on what each
/// hand's calls have shown of each count in turn ([`Normal::restrict`]).
/// Its covariance carries what the deal fixes, that the hands' points and
/// a suit's cards add up to what the seat does not hold and a hand's cards
/// to 13, so a count that the calls push up pushes the others down.
struct Normal {
    mean: Vec<f64>,
    covariance: Vec<Vec<f64>>,
}

impl Normal {
    /// The counts of the three hands, each the sum over 13 cards dealt from
    /// the seat's 39 unseen cards of a quantity whose mean over those cards
    /// is `per_card[k]` for the count `k` of a hand, and whose covariance
    /// between the counts `k` and `l` is `between(k, l)`.  The hands are
    /// dealt without replacement, so a hand's covariances are 13 · 26/38
    /// those of a card, and two hands' are minus half a hand's.
    fn dealt(per_card: &[f64], between: impl Fn(usize, usize) -> f64) -> Normal {
        let counts = per_card.len();
        let hand = 13.0 * 26.0 / 38.0;
        let mean = (0..3).flat_map(|_| per_card.iter().map(|m| 13.0 * m)).collect();
        let covariance = (0..3 * counts)
            .map(|i| (0..3 * counts).map(|j| hand * between(i % counts, j % counts) * if i / counts == j / counts { 1.0 } else { -0.5 }).collect())
            .collect();
        Normal { mean, covariance }
    }

    /// Conditions the distribution on the `i`th count lying from `lo` to
    /// `hi` (counted as whole numbers, so half a unit beyond each end):
    /// that count's distribution cut to the range, kept as normal with the
    /// mean and variance of the cut one, and the others moved with it by
    /// their covariances.
    fn restrict(&mut self, i: usize, (lo, hi): (f64, f64), (least, most): (f64, f64)) {
        let (mean, variance) = (self.mean[i], self.covariance[i][i]);
        if variance <= 1e-9 || (lo <= least && hi >= most) {
            return;
        }
        let spread = variance.sqrt();
        // The ends in units of the spread, their densities and the share of
        // the distribution between them; an end at the edge is no end.
        let end = |x: f64, open: bool| if open { None } else { Some((x - mean) / spread) };
        let (a, b) = (end(lo - 0.5, lo <= least), end(hi + 0.5, hi >= most));
        let (pa, pb) = (a.map_or(0.0, density), b.map_or(0.0, density));
        let (xa, xb) = (a.map_or(0.0, |a| a * density(a)), b.map_or(0.0, |b| b * density(b)));
        let within = b.map_or(1.0, normal) - a.map_or(0.0, normal);
        let (shift, kept) = if within > 1e-12 {
            let r = (pa - pb) / within;
            (spread * r, (1.0 + (xa - xb) / within - r * r).max(0.0))
        } else {
            (mean.clamp(lo, hi) - mean, 0.0)
        };
        let column: Vec<f64> = self.covariance.iter().map(|row| row[i]).collect();
        for (j, row) in self.covariance.iter_mut().enumerate() {
            self.mean[j] += column[j] / variance * shift;
            for (k, c) in row.iter_mut().enumerate() {
                *c -= column[j] * column[k] / variance * (1.0 - kept);
            }
        }
    }
}

/// The chances of none, one and two cards in a suit of whole numbers of
/// cards from `least` to `most`, normal with `mean` and `variance`.
fn short_chances(mean: f64, variance: f64, (least, most): (u8, u8)) -> [f64; 3] {
    let held = least..=most;
    let chance = |n: u8| {
        if variance < 1e-6 {
            if (f64::from(n) - mean).abs() < 0.5 { 1.0 } else { 0.0 }
        } else {
            let spread = variance.sqrt();
            normal((f64::from(n) + 0.5 - mean) / spread) - normal((f64::from(n) - 0.5 - mean) / spread)
        }
    };
    let all: f64 = held.clone().map(chance).sum();
    if all <= 0.0 {
        let n = mean.round().clamp(f64::from(least), f64::from(most));
        return [0, 1, 2].map(|k| if (f64::from(k) - n).abs() < 0.5 { 1.0 } else { 0.0 });
    }
    [0, 1, 2].map(|k| if held.contains(&k) { chance(k) / all } else { 0.0 })
}

/// Partner as the calls have told it, for the count for people.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Told {
    /// Partner's high-card points: their mean when the three other hands
    /// are dealt the points that the seat does not hold, each within the
    /// range its calls have shown ([`Normal`]); to the nearest half point,
    /// as people count.  An opener shown 11 to 21 counts about 13½, and a
    /// hand that has shown nothing what the passes of the others leave it.
    pub(crate) points: f64,
    /// How far either way of `points` partner's points go: a quarter of
    /// the width of its range, the middles of its lower and its upper half,
    /// as for a range of 4 points where it has none.
    pub(crate) spread: f64,
    /// Partner's cards in each suit, by the suit's number: their mean when
    /// the three other hands are dealt the cards that the seat does not
    /// hold, each with the cards in each suit that its calls have shown
    /// ([`Normal`]).  Five or more shown counts about 5¼.
    pub(crate) length: [f64; 4],
    /// The chances that partner holds none, one and two cards in each
    /// suit, by the suit's number: the same distribution of its cards in
    /// the suit as [`Told::length`]'s mean, taken as normal over whole
    /// numbers within what partner has shown.
    pub(crate) short: [[f64; 3]; 4],
    /// The most cards that partner may hold in each suit, which say which
    /// short suits it has shown.
    pub(crate) most: [u8; 4],
    /// The suits in which partner has shown the ace, or a void.
    pub(crate) controls: [bool; 4],
    /// The suits in which partner has shown the ace.
    pub(crate) aces: [bool; 4],
}

impl Told {
    /// Partner as the calls have `shown` the hands on the left, partner's,
    /// on the right and the seat's own tell it, to the seat holding `mine`.
    pub(crate) fn new(shown: &[(HandValuation, HandValuation); 4], mine: &HandValuation) -> Told {
        let left = 40.0 - f64::from(mine.hcp);
        let ranges = [Range::of(&shown[0]), Range::of(&shown[1]), Range::of(&shown[2])];
        let bounds = ranges.map(|range| range.bounds());
        // A card's points, 4 for an ace down to 1 for a jack, have a mean
        // over the unseen cards of what the seat does not hold over 39, and
        // a mean square of their squares, of which the pack holds 120.
        let queens: u8 = Suit::ALL.into_iter().map(|suit| mine.queen_in_suit[suit]).sum();
        let jacks = mine.hcp - 4 * mine.aces - 3 * mine.kings - 2 * queens;
        let squares = 120.0 - f64::from(16 * u32::from(mine.aces) + 9 * u32::from(mine.kings) + 4 * u32::from(queens) + u32::from(jacks));
        let per_card = left / 39.0;
        let mut points = Normal::dealt(&[per_card], |_, _| squares / 39.0 - per_card * per_card);
        for (hand, range) in bounds.into_iter().enumerate() {
            points.restrict(hand, range, Range::Nothing.bounds());
        }
        let spread = match ranges[1] {
            Range::Between(lo, hi) => (hi - lo) / 4.0,
            _ => 1.0,
        };
        // The cards of each suit among the unseen 39, as a hand's 13 are
        // dealt from them.
        let share = Suit::ALL.map(|suit| f64::from(13 - mine.length[suit]) / 39.0);
        let mut lengths = Normal::dealt(&share, |k, l| share[k] * (if k == l { 1.0 } else { 0.0 } - share[l]));
        for (hand, (min, max)) in [&shown[0], &shown[1], &shown[2]].into_iter().enumerate() {
            for suit in Suit::ALL {
                lengths.restrict(4 * hand + suit as usize, (f64::from(min.length[suit]), f64::from(max.length[suit])), (0.0, 13.0));
            }
        }
        let (min, max) = &shown[1];
        Told {
            points: halves(points.mean[1].clamp(bounds[1].0, bounds[1].1).clamp(0.0, left)),
            spread,
            length: Suit::ALL.map(|suit| lengths.mean[4 + suit as usize].clamp(f64::from(min.length[suit]), f64::from(max.length[suit]))),
            most: Suit::ALL.map(|suit| max.length[suit]),
            short: Suit::ALL.map(|suit| {
                let i = 4 + suit as usize;
                short_chances(lengths.mean[i], lengths.covariance[i][i], (min.length[suit], max.length[suit]))
            }),
            controls: Suit::ALL.map(|suit| min.first_round_control[suit] > 0),
            aces: Suit::ALL.map(|suit| min.ace_in_suit[suit] > 0),
        }
    }

    /// The same partner with `by` more points.
    pub(crate) fn plus(self, by: f64) -> Told {
        Told { points: halves((self.points + by).max(0.0)), ..self }
    }

    /// The trumps that the seat holding `mine` counts our side, or theirs
    /// if not `ours`, as having in `strain` (none at notrump).
    pub(crate) fn fit(&self, mine: &HandValuation, strain: Option<Suit>, ours: bool) -> Option<usize> {
        strain.map(|suit| {
            let our = (f64::from(mine.length[suit]) + self.length[suit as usize]).round() as usize;
            if ours { our } else { 13usize.saturating_sub(our) }
        })
    }
}

/// `x` to the nearest half.
fn halves(x: f64) -> f64 {
    (2.0 * x).round() / 2.0
}

/// What the count for people takes off for a missing control, for the
/// contracts up to game and for slams: nothing up to game, where it does
/// not help (`ap_as_asp`), and for slams 1 if any first-round control is
/// missing, the ace of trumps too, as a key-card ask finds, and 1 for each
/// suit with no ace at notrump.
pub(crate) const MISSING_CONTROL: [f64; 2] = [0.0, 1.0];

/// The count for people of the declaring side in `strain` (`None` for
/// notrump), ours if `ours`, from the seat's hand `mine` and partner as
/// `told`, up to game or for a slam if `slam`.  At a suit of ours: the
/// seat's [`own_count`] (its suit high card points there, unrounded),
/// partner's points, partner's short suits at the rates of the seat's own,
/// each as likely as the calls make it ([`Told::short`]; for a slam, only
/// those it has shown), less half of the seat's kings, queens and jacks
/// where partner holds one card or none, and [`MISSING_CONTROL`]; at notrump of ours, the two hands'
/// high-card points less [`MISSING_CONTROL`] for each suit with no ace; and
/// when they declare, 40 less our high-card points, less a point for each
/// trump of our stack in their suit.  The trumps of the two hands are
/// counted by the lines, which go by the fit.
pub(crate) fn people_count(mine: &HandValuation, told: &Told, strain: Option<Suit>, ours: bool, slam: bool) -> f64 {
    let ours_points = f64::from(mine.hcp) + told.points;
    let missing = MISSING_CONTROL[usize::from(slam)];
    if !ours {
        let stacked = strain.map_or(0.0, |suit| stack(usize::from(mine.length[suit]), told.length[suit as usize].round() as usize));
        return 40.0 - ours_points - stacked;
    }
    let Some(trumps) = strain else {
        let no_ace = Suit::ALL.into_iter().filter(|&suit| mine.ace_in_suit[suit] == 0 && !told.aces[suit as usize]).count() as f64;
        return ours_points - missing * no_ace;
    };
    let partner_trumps = told.length[trumps as usize].round() as usize;
    // Partner's short suits, each as likely as the calls make it up to
    // game, and for slams only those it has shown, as the slam lines were
    // set; less half the seat's honours below the ace there when partner
    // has at most one card.
    let short: f64 = Suit::ALL
        .into_iter()
        .filter(|&suit| suit != trumps)
        .map(|suit| {
            let most = told.most[suit as usize];
            let chances = if slam {
                if most <= 1 { [0, 1, 2].map(|n| if n == usize::from(most) { 1.0 } else { 0.0 }) } else { [0.0; 3] }
            } else {
                told.short[suit as usize]
            };
            let honours = f64::from(mine.hcp_in_suit[suit]) - 4.0 * f64::from(mine.ace_in_suit[suit]);
            let value: f64 = (0..3).map(|n| chances[n] * f64::from(short_halves(partner_trumps, n))).sum();
            value / 2.0 - (chances[0] + chances[1]) * honours / 2.0
        })
        .sum();
    // To the nearest half point, as people count.
    let short = halves(short);
    let controlled = |suit: Suit| {
        let mine = if suit == trumps { mine.ace_in_suit[suit] } else { mine.first_round_control[suit] };
        mine > 0 || if suit == trumps { told.aces[suit as usize] } else { told.controls[suit as usize] }
    };
    let any_missing = Suit::ALL.into_iter().any(|suit| !controlled(suit));
    own_count(mine, strain) + told.points + short - missing * f64::from(u8::from(any_missing))
}

/// The lines of the count for people for a small and a grand slam, with
/// eight trumps or fewer: one fewer for each trump beyond eight, as the
/// count for slams adds a point for each.
pub(crate) const SLAM_LINES: [f64; 2] = [30.0, 34.0];

/// The widths of [`SLAM_LINES`], at a suit and at notrump.
pub(crate) const SLAM_WIDTHS: [[f64; 2]; 2] = [[3.75, 4.25], [3.0, 3.75]];

/// The chance that the declaring side, ours if `ours`, with `fit` trumps
/// (`None` at notrump) and the count for people `count`, takes `tricks`
/// tricks in real play: by the lines of [`TOLD`] up to eleven tricks at a
/// suit and nine at notrump, and by [`SLAM_LINES`] for twelve and thirteen.
/// `None` above that, or for no tricks.
pub(crate) fn people_chance(ours: bool, fit: Option<usize>, tricks: usize, count: f64) -> Option<f64> {
    let real = if fit.is_some() { REAL_PLAY_SUIT } else { REAL_PLAY_NOTRUMP };
    match tricks {
        12 | 13 => {
            let beyond = fit.map_or(0.0, |fit| fit.saturating_sub(8) as f64);
            let line = SLAM_LINES[tricks - 12] - beyond + real;
            Some(normal((count - line) / SLAM_WIDTHS[usize::from(fit.is_none())][tricks - 12]))
        }
        _ => {
            let (line, width, real) = super::line(&TOLD, ours, fit, tricks)?;
            Some(normal((count - line - real) / width))
        }
    }
}

/// The lines of the count for people up to game, as [`super::WHOLE`]'s
/// are of the whole count, fitted by maximum likelihood to the questions of
/// 2,000 training deals at the calls where the judgement bids
/// (`count_partner_as_told`).  The widths are wider than the whole
/// count's, as partner's hand is told only roughly: what the calls
/// have shown, as each count of partner's is taken to be the mean of the
/// hands that fit it ([`Told`]).
const TOLD: Table = Table {
    suit: [
        [
            ([17.1, 19.5, 21.8, 24.2, 26.5, 28.8, 31.1, 32.8], 4.70),
            ([14.4, 16.6, 18.8, 21.2, 23.6, 26.0, 28.4, 31.0], 4.61),
            ([11.4, 13.9, 16.5, 19.0, 21.5, 24.0, 26.4, 29.6], 4.23),
            ([8.7, 11.2, 14.6, 17.4, 20.1, 22.7, 25.1, 28.0], 3.60),
            ([-6.3, -3.7, 11.7, 13.8, 18.4, 21.4, 24.5, 27.4], 3.91),
        ],
        [
            ([15.3, 17.6, 20.0, 22.4, 24.6, 26.7, 28.9, 30.8], 4.59),
            ([10.7, 13.0, 15.4, 17.9, 20.4, 22.8, 25.2, 27.6], 4.80),
            ([8.3, 10.5, 13.0, 15.3, 17.8, 20.3, 22.9, 25.8], 4.55),
            ([5.1, 7.3, 10.0, 12.4, 15.1, 17.8, 20.5, 23.5], 4.16),
            ([-11.8, 4.7, 7.6, 11.7, 14.5, 16.8, 19.2, 22.2], 4.15),
        ],
    ],
    notrump: [([14.8, 16.7, 18.3, 20.1, 21.9, 23.6], 3.45), ([14.9, 16.7, 18.4, 20.1, 21.9, 23.7], 3.41)],
};
