//! The count for people: the count of our side's points that a player can
//! make at the table, from the seat's own hand and partner's hand as the
//! calls have told it, the same for games and for slams
//! (`robot/slam-model.md`).  Partner's points are a single number from the
//! range its calls have shown, and its cards in a suit the least it has
//! shown and a share of the rest; the seat's own hand is its suit high card
//! points in the trump suit (`shcp_in`, before rounding down), and partner's
//! short suits count once shown.  The count is the same function for every
//! contract; only its weights and its lines differ between the contracts up
//! to game, which are fitted to the deals at which the judgement bids
//! ([`TOLD`]), and slams, at the lines of 30 and 34 points.

use super::{normal, own_count, short_halves, stack, Table, REAL_PLAY_NOTRUMP, REAL_PLAY_SUIT};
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
}

/// Partner as the calls have told it, for the count for people.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Told {
    /// Partner's high-card points: the midpoint of its range; with only a
    /// least, that and 2 (`OPEN_RANGES` in `robot/slam-model.md`); and
    /// with no least, an even share of the points that nobody has shown,
    /// with the other hands that have shown no least, but no more than 2
    /// below its most; to the nearest half point, as people count.
    pub(crate) points: f64,
    /// How far either way of `points` partner's points go: a quarter of
    /// the width of its range, the middles of its lower and its upper half,
    /// as for a range of 4 points where it has none.
    pub(crate) spread: f64,
    /// Partner's cards in each suit, by the suit's number: the least it has
    /// shown, and of the cards in the suit that nobody has shown, a share as
    /// large as partner's share of all the cards that nobody has shown, but
    /// no more than it may hold.
    pub(crate) length: [f64; 4],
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
        // The points of the other hands that show a least, the midpoint or
        // that and 2, and the share of the rest of those that do not.
        let shown_points = |range: Range| match range {
            Range::Between(lo, hi) => Some((lo + hi) / 2.0),
            Range::AtLeast(lo) => Some(lo + 2.0),
            Range::AtMost(_) | Range::Nothing => None,
        };
        let share = || {
            let silent = ranges.iter().filter(|r| shown_points(**r).is_none()).count() as f64;
            (left - ranges.iter().filter_map(|&r| shown_points(r)).sum::<f64>()) / silent
        };
        let (points, spread) = match ranges[1] {
            Range::Between(lo, hi) => ((lo + hi) / 2.0, (hi - lo) / 4.0),
            Range::AtLeast(lo) => (lo + 2.0, 1.0),
            Range::AtMost(hi) => (share().min(hi - 2.0), 1.0),
            Range::Nothing => (share(), 1.0),
        };
        let others = [&shown[0], &shown[1], &shown[2]];
        let unshown = |(min, _): &(HandValuation, HandValuation)| 13.0 - Suit::ALL.into_iter().map(|s| f64::from(min.length[s])).sum::<f64>();
        let free: f64 = others.iter().map(|&h| unshown(h)).sum();
        let part = if free > 0.0 { unshown(&shown[1]) / free } else { 0.0 };
        let (min, max) = &shown[1];
        let length = Suit::ALL.map(|suit| {
            let in_suit = 13.0 - f64::from(mine.length[suit]) - others.iter().map(|h| f64::from(h.0.length[suit])).sum::<f64>();
            (f64::from(min.length[suit]) + in_suit.max(0.0) * part).min(f64::from(max.length[suit]))
        });
        Told {
            points: halves(points.clamp(0.0, left)),
            spread,
            length,
            most: Suit::ALL.map(|suit| max.length[suit]),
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
/// partner's points, partner's short suits that it has shown at the rates
/// of the seat's own, less half of the seat's kings, queens and jacks in
/// them, and [`MISSING_CONTROL`]; at notrump of ours, the two hands'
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
    let short: f64 = Suit::ALL
        .into_iter()
        .filter(|&suit| suit != trumps && told.most[suit as usize] <= 1)
        .map(|suit| {
            let honours = f64::from(mine.hcp_in_suit[suit]) - 4.0 * f64::from(mine.ace_in_suit[suit]);
            f64::from(short_halves(partner_trumps, usize::from(told.most[suit as usize]))) / 2.0 - honours / 2.0
        })
        .sum();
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
/// (`count_partner_as_told`).  The widths are nearly twice the whole
/// count's, as partner's hand is told only roughly.
const TOLD: Table = Table {
    suit: [
        [
            ([15.5, 18.3, 21.1, 24.0, 26.6, 29.3, 32.0, 34.1], 5.84),
            ([12.1, 14.7, 17.2, 19.9, 22.8, 25.6, 28.5, 31.4], 5.62),
            ([9.7, 12.5, 15.4, 18.1, 20.9, 23.8, 26.6, 29.9], 5.29),
            ([7.2, 9.8, 13.0, 16.1, 18.9, 21.8, 24.5, 28.0], 4.57),
            ([4.4, 4.8, 9.7, 12.2, 16.2, 19.6, 22.9, 26.9], 4.76),
        ],
        [
            ([14.4, 17.1, 19.9, 22.7, 25.3, 27.8, 30.3, 32.4], 5.64),
            ([10.2, 12.8, 15.3, 18.1, 20.8, 23.3, 25.9, 28.5], 5.45),
            ([7.1, 9.7, 12.4, 15.2, 18.3, 21.4, 24.3, 27.4], 5.63),
            ([2.6, 6.0, 9.3, 12.4, 15.3, 18.4, 21.8, 25.2], 5.46),
            ([-1.8, 2.6, 6.2, 9.5, 13.4, 17.0, 20.5, 24.5], 5.44),
        ],
    ],
    notrump: [([14.1, 16.2, 18.1, 20.1, 22.1, 24.1], 4.16), ([14.2, 16.3, 18.2, 20.2, 22.2, 24.2], 4.04)],
};
