//! A formula, in points, for the chance that a contract up to game makes:
//! what a player can count at the table, and what a bidder can explain.
//!
//! The declaring side's points, counted from one seat's hand and partner's
//! points and trumps (as [`Knowledge::exact`] tells them), are compared with
//! the points that the contract needs to make half the time, its line, and
//! the chance is the normal curve of the difference over a width:
//!
//! ```text
//! P(make) = Φ((points − line) / width)
//! ```
//!
//! Each line is the count at which the contract made half the time in the
//! double-dummy data, and each width the spread of counts between a quarter
//! and three quarters, over 1.349; they are by the declaring side's trumps
//! and whose side declares, since the count of the seat's own hand is not
//! the same when it declares as when it defends.  Real play takes about a
//! sixth of a trick fewer than double dummy after a robot's lead at a suit
//! and a third at notrump ([`super::tricks::as_experts_play`]), which costs
//! the points of [`REAL_PLAY_SUIT`] and [`REAL_PLAY_NOTRUMP`]; [`Play::Real`]
//! adds them to the lines, and the tests leave them out, as the data are
//! double dummy.  Slams are left to other means.
//!
//! A player counts in whole points ([`Counting::Whole`]) from a sheet
//! ([`Sheet`]) of two small tables: each contract's threshold, the whole
//! count at which it makes half the time ([`threshold`]), and one row of the
//! chance of making by how far the count is above or below the threshold
//! ([`chance_by_offset`]), the normal curve of one width for every contract.
//! The bidder weighs exactly what the sheet prints.

use super::tricks::{Declarer, Knowledge};
use bridge_deck::{Card, HandValuation, Suit};

pub mod pair;
mod sheet;

pub use sheet::{Sheet, SheetBody};

/// How the seat counts the declaring side's points.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Counting {
    /// The two hands' high-card points alone.
    Hcp,
    /// High-card points, adjusted for the seat's hand by values fitted to
    /// the data (see [`count`]).
    Decimal,
    /// The same adjustments in whole points (and halves, for the unprotected points), for a
    /// player to count.
    Whole,
}

/// What the chances are of.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Play {
    /// Double dummy after the opening lead, as the data are.
    DoubleDummy,
    /// Real play.
    Real,
}

/// The points that real play costs the declarer at a suit.
pub const REAL_PLAY_SUIT: f64 = 0.5;
/// The points that real play costs the declarer at notrump.
pub const REAL_PLAY_NOTRUMP: f64 = 0.67;

/// The points that the declaring side counts, with the seat's hand and
/// partner's points and trumps from `knowledge`, for `strain` declared by
/// `declarer`.
///
/// When the seat's side declares a suit, to the two hands' high-card points
/// add partner's trumps beyond three, and the seat's short suits outside
/// trumps (a doubleton 1, a singleton 2, a void 3) by how many trumps the
/// seat has to ruff with, and take away its honours that are not protected;
/// at notrump only the honours that are not protected count.  When the
/// opponents declare, their points are 40 less ours, and the seat's honours
/// that are not protected help them, as do its top trumps against them, and
/// a stack of trumps (more than half of our trumps in their suit in one of
/// our hands) costs them.
///
/// | Adjustment | [`Counting::Decimal`] | [`Counting::Whole`] |
/// |---|---|---|
/// | partner's trumps beyond 3 | 1.04 each | 1 each |
/// | a short suit, by the seat's trumps | 0.28 × (trumps − 1) a point | its short points, less 1 for each trump fewer than 4 |
/// | not protected, at a suit | −0.59 a point | −½ a point, but none in trumps |
/// | the seat's ace, king and queen of trumps | +0.25 each | ⅛ for each of its high-card points in trumps |
/// | not protected, at notrump | −0.35 a point | −½ a point |
/// | defending a suit, not protected | +0.42 a point | +½ a point |
/// | defending a suit, top trumps | −0.31 each | −⅛ for each of the seat's high-card points in their trumps |
/// | defending a suit, a stack | −1.16 a trump | −1 a trump |
/// | defending notrump, not protected | +0.45 a point | +½ a point |
/// | defending notrump, a short point | −0.24 | none |
///
/// The points that are not protected are those that `shcp` leaves out: 2
/// of a singleton king or queen, 1 of a singleton jack or of a doubleton
/// king, queen or jack.  In whole points everything comes from the hands'
/// values ([`whole_count`]), so that a table's entry can weigh it.
pub fn count(counting: Counting, knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer) -> f64 {
    let hand = knowledge.hand;
    let values = hand.values();
    let partner = &knowledge.partner.0;
    let ours = declarer.ours();
    let our_points = f64::from(values.hcp) + f64::from(partner.hcp);
    let points = if ours { our_points } else { 40.0 - our_points };
    match counting {
        Counting::Hcp => return points,
        Counting::Whole => return whole_count(&values, partner, strain, ours),
        Counting::Decimal => {}
    }
    let length = |suit: Suit| hand.in_suit(suit).len();
    let all_short: usize = Suit::ALL.into_iter().map(|s| 3usize.saturating_sub(length(s))).sum();
    let unprotected = unprotected_points(&values);
    let Some(trumps) = strain else {
        return if ours { points - 0.35 * unprotected } else { points + 0.45 * unprotected - 0.24 * all_short as f64 };
    };
    let mine = length(trumps);
    let his = usize::from(partner.length[trumps]);
    let top = [14, 13, 12].iter().filter(|&&rank| hand.contains(Card::new(trumps, rank))).count() as f64;
    if ours {
        let beyond = his.saturating_sub(3) as f64;
        let short: usize = Suit::ALL.into_iter().filter(|&s| s != trumps).map(|s| 3usize.saturating_sub(length(s))).sum();
        points + 1.04 * beyond + 0.28 * (short * mine.saturating_sub(1)) as f64 - 0.59 * unprotected + 0.25 * top
    } else {
        points + 0.42 * unprotected - 0.31 * top - 1.16 * stack(mine, his)
    }
}

/// [`count`] in whole points, from the values of the seat's hand, `mine`,
/// and of partner's, `partner` (of which only the high-card points and the
/// length in trumps are read), for `strain` declared by our side if `ours`.
pub fn whole_count(mine: &HandValuation, partner: &HandValuation, strain: Option<Suit>, ours: bool) -> f64 {
    let (points, parts) = whole_parts(mine, partner, strain, ours);
    points + parts.iter().sum::<f64>()
}

/// A part of the whole count beyond the two hands' high-card points.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Part {
    /// The seat's short suits, as its trumps can ruff in them.
    Short,
    /// Partner's trumps beyond three.
    PartnerTrumps,
    /// The seat's high cards that are not protected.
    Unprotected,
    /// A stack of our trumps in the opponents' suit.
    Stack,
    /// The seat's high cards in trumps, ours or theirs.
    TrumpHonours,
}

impl Part {
    /// Every part, in the order of [`whole_parts`].
    pub(crate) const ALL: [Part; 5] = [Part::Short, Part::PartnerTrumps, Part::Unprotected, Part::Stack, Part::TrumpHonours];
}

/// [`whole_count`] in its parts: the declaring side's high-card points, and
/// what each [`Part`] adds, in the order of [`Part::ALL`].
pub(crate) fn whole_parts(mine: &HandValuation, partner: &HandValuation, strain: Option<Suit>, ours: bool) -> (f64, [f64; 5]) {
    let our_points = f64::from(mine.hcp) + f64::from(partner.hcp);
    let points = if ours { our_points } else { 40.0 - our_points };
    let unprotected = unprotected_points(mine) / 2.0;
    let mut parts = [0.0; 5];
    let mut set = |part: Part, value: f64| parts[part as usize] = value;
    match strain {
        None => set(Part::Unprotected, if ours { -unprotected } else { unprotected }),
        Some(trumps) if ours => {
            let mine_trumps = usize::from(mine.length[trumps]);
            let short: usize = Suit::ALL.into_iter().filter(|&s| s != trumps).map(|s| whole_short_points(mine_trumps, usize::from(mine.length[s]))).sum();
            set(Part::Short, short as f64);
            set(Part::PartnerTrumps, partner.length[trumps].saturating_sub(3) as f64);
            // Honours in trumps are never wasted, whatever their length.
            set(Part::Unprotected, f64::from(mine.unprotected_in_suit[trumps]) / 2.0 - unprotected);
            set(Part::TrumpHonours, trump_points(mine, trumps));
        }
        Some(trumps) => {
            set(Part::Unprotected, unprotected);
            set(Part::Stack, -stack(usize::from(mine.length[trumps]), usize::from(partner.length[trumps])));
            set(Part::TrumpHonours, -trump_points(mine, trumps));
        }
    }
    (points, parts)
}

/// What the high-card points of a hand with `values` in `trumps` add to the
/// side that holds them, beyond their worth as high cards: an eighth of a
/// point each.
pub(crate) fn trump_points(values: &HandValuation, trumps: Suit) -> f64 {
    f64::from(values.hcp_in_suit[trumps]) / 8.0
}

/// `x` to the nearest eighth, written as a whole number and a fraction, as
/// 26⅞ or −⅜.
pub fn in_eighths(x: f64) -> String {
    const EIGHTHS: [&str; 8] = ["", "⅛", "¼", "⅜", "½", "⅝", "¾", "⅞"];
    let eighths = (x.abs() * 8.0).round() as u64;
    let (whole, part) = (eighths / 8, EIGHTHS[(eighths % 8) as usize]);
    let sign = if x < 0.0 && eighths > 0 { "−" } else { "" };
    if whole == 0 && !part.is_empty() { format!("{sign}{part}") } else { format!("{sign}{whole}{part}") }
}

/// The high-card points of a hand with `values` that are not protected, as
/// `shcp` leaves them out.
pub(crate) fn unprotected_points(values: &HandValuation) -> f64 {
    Suit::ALL.into_iter().map(|s| f64::from(values.unprotected_in_suit[s])).sum()
}

/// The trumps of a stack, against the opponents' suit: how many more than
/// half of our `mine` and `his` trumps in it one of our hands holds.
pub(crate) fn stack(mine: usize, his: usize) -> f64 {
    mine.max(his) as f64 - ((mine + his) as f64 / 2.0).ceil()
}

/// The whole points of a side suit of `length` cards when the seat has
/// `trumps` trumps to ruff with: its short points (a doubleton 1, a
/// singleton 2, a void 3) less 1 for each trump fewer than 4.
pub(crate) fn whole_short_points(trumps: usize, length: usize) -> usize {
    3usize.saturating_sub(length).saturating_sub(4usize.saturating_sub(trumps))
}

/// The lines (7 to 11 tricks) and the width at a suit, by the declaring
/// side's trumps (6 or fewer, 7, 8, 9, 10 or more), and at notrump (7 to 9
/// tricks), for our side declaring and for theirs, of one counting.
struct Table {
    suit: [[([f64; 5], f64); 5]; 2],
    notrump: [([f64; 3], f64); 2],
}

/// [`Counting::Hcp`]'s table: the same for either side.
const HCP: Table = Table {
    suit: [HCP_SUIT, HCP_SUIT],
    notrump: [([20.0, 21.8, 23.7], 2.51), ([20.0, 21.8, 23.7], 2.51)],
};
const HCP_SUIT: [([f64; 5], f64); 5] = [
    ([23.6, 26.0, 28.6, 31.1, 33.6], 3.87),
    ([18.2, 20.6, 22.9, 25.3, 27.9], 2.53),
    ([15.2, 17.7, 20.1, 22.8, 25.6], 2.78),
    ([12.0, 15.1, 18.0, 20.9, 23.9], 3.29),
    ([9.2, 12.5, 15.7, 19.2, 22.8], 3.88),
];

/// [`Counting::Decimal`]'s table.
const DECIMAL: Table = Table {
    suit: [
        [
            ([24.1, 26.5, 29.0, 31.3, 33.7], 3.24),
            ([19.9, 22.2, 24.6, 27.1, 29.7], 2.48),
            ([17.6, 20.2, 22.7, 25.4, 28.1], 2.69),
            ([15.7, 18.6, 21.4, 24.4, 27.3], 3.03),
            ([14.3, 17.5, 20.6, 24.1, 27.5], 3.33),
        ],
        [
            ([22.9, 25.3, 27.7, 30.2, 32.4], 3.59),
            ([17.4, 19.7, 22.1, 24.5, 27.0], 2.36),
            ([14.8, 17.4, 19.8, 22.5, 25.3], 2.76),
            ([11.4, 14.4, 17.3, 20.3, 23.2], 3.23),
            ([8.8, 12.4, 15.5, 19.1, 22.5], 3.86),
        ],
    ],
    notrump: [([19.9, 21.7, 23.6], 2.50), ([20.0, 21.8, 23.6], 2.51)],
};

/// [`Counting::Whole`]'s table.  Its lines and widths are fitted by
/// maximum likelihood, one width for the five levels of each fit and side,
/// on the training part of 100,000 deals (the `rules/mle_lines.py` script).
const WHOLE: Table = Table {
    suit: [
        [
            ([24.5, 26.9, 29.3, 31.6, 33.9], 3.01),
            ([20.0, 22.3, 24.7, 27.1, 29.5], 2.47),
            ([17.6, 20.1, 22.7, 25.3, 28.0], 2.68),
            ([15.5, 18.4, 21.3, 24.1, 27.0], 3.01),
            ([13.8, 17.0, 20.2, 23.5, 26.7], 3.40),
        ],
        [
            ([23.1, 25.5, 27.9, 30.2, 32.5], 3.19),
            ([17.3, 19.7, 22.1, 24.4, 26.8], 2.42),
            ([14.7, 17.3, 19.8, 22.4, 25.1], 2.76),
            ([11.4, 14.4, 17.3, 20.2, 23.1], 3.21),
            ([9.0, 12.4, 15.7, 19.0, 22.3], 3.78),
        ],
    ],
    notrump: [([19.9, 21.7, 23.6], 2.59), ([20.4, 22.2, 24.1], 2.57)],
};

/// The most tricks a contract up to game needs in `strain`: 11 in a minor,
/// 10 in a major, 9 at notrump.
pub fn game_tricks(strain: Option<Suit>) -> usize {
    match strain {
        None => 9,
        Some(Suit::Clubs | Suit::Diamonds) => 11,
        Some(_) => 10,
    }
}

/// The chance that `declarer`'s side takes at least `tricks` tricks in
/// `strain`, by the seat's `knowledge` counted by `counting`, for a contract
/// from the one level (7 tricks) to game (in a major, the four level), or
/// `None` for any other.  In whole points it is the chance that the
/// [`Sheet`] prints, so that what the bidder weighs is what it can explain.
pub fn chance_of_making(counting: Counting, play: Play, knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer, tricks: usize) -> Option<f64> {
    if tricks > game_tricks(strain) {
        return None;
    }
    let fit = strain.map(|trumps| {
        let ours = knowledge.hand.in_suit(trumps).len() + usize::from(knowledge.partner.0.length[trumps]);
        if declarer.ours() { ours } else { 13usize.saturating_sub(ours) }
    });
    chance_at(counting, play, declarer.ours(), fit, tricks, count(counting, knowledge, strain, declarer))
}

/// The chance that the declaring side, with `fit` trumps (`None` at
/// notrump), takes at least `tricks` tricks when it counts `points`, as
/// [`chance_of_making`] gives it; `ours` is whether the seat's side
/// declares.  A suit goes to the five level, a minor's game.  In whole
/// points it is the [`Sheet`]'s chance: the [`chance_by_offset`] of the count
/// less the contract's [`threshold`].
pub fn chance_at(counting: Counting, play: Play, ours: bool, fit: Option<usize>, tricks: usize, points: f64) -> Option<f64> {
    if counting == Counting::Whole {
        let threshold = threshold(play, ours, fit, tricks)?;
        return Some(chance_by_offset(points - f64::from(threshold)));
    }
    curve(counting, play, ours, fit, tricks, points)
}

/// The width, in points, of the sheet's one row of chances: the width of
/// the normal curve for every contract that fits the data best by log loss
/// (the contracts' own widths are 2.35 to 3.76).
pub const SHEET_WIDTH: f64 = 2.8;

/// How far from the threshold the sheet's row of chances goes either way:
/// beyond it the chance stays at 1% or 99%.
pub const SHEET_OFFSETS: i32 = 7;

/// The whole count at which a contract of `tricks` tricks makes half the
/// time, as the [`Sheet`] prints it: the line of [`Counting::Whole`], with
/// what real play costs for [`Play::Real`], to the nearest whole point.  The
/// arguments are as for [`chance_at`].
pub fn threshold(play: Play, ours: bool, fit: Option<usize>, tricks: usize) -> Option<i32> {
    let (line, _, real) = line(Counting::Whole, ours, fit, tricks)?;
    let line = if play == Play::Real { line + real } else { line };
    Some(line.round() as i32)
}

/// The chance, in whole percent, of making a contract when the count is
/// `offset` points above its threshold (below when negative): the normal
/// curve of the offset over [`SHEET_WIDTH`], from 1% to 99%.
pub fn percent_by_offset(offset: i32) -> u8 {
    (100.0 * normal(f64::from(offset) / SHEET_WIDTH)).round().clamp(1.0, 99.0) as u8
}

/// The chance of making a contract when the count is `offset` points above
/// its threshold, as the [`Sheet`] prints it ([`percent_by_offset`]); a
/// count can end in a fraction, for unprotected points and points in trumps,
/// which takes the chance as far between those of the whole counts on
/// either side.
pub fn chance_by_offset(offset: f64) -> f64 {
    let below = f64::from(percent_by_offset(offset.floor() as i32));
    let above = f64::from(percent_by_offset(offset.ceil() as i32));
    let between = offset - offset.floor();
    ((1.0 - between) * below + between * above) / 100.0
}

/// The normal curve of the count less the contract's line, over its width.
fn curve(counting: Counting, play: Play, ours: bool, fit: Option<usize>, tricks: usize, points: f64) -> Option<f64> {
    let (line, width, real) = line(counting, ours, fit, tricks)?;
    let line = if play == Play::Real { line + real } else { line };
    Some(normal((points - line) / width))
}

/// The line and the width of a contract of `tricks` tricks with `fit`
/// trumps (`None` at notrump), by `counting`, and the points that real play
/// costs, or `None` for a contract below the one level or above the five
/// (at notrump, above game).
fn line(counting: Counting, ours: bool, fit: Option<usize>, tricks: usize) -> Option<(f64, f64, f64)> {
    let game = match fit {
        None => 9,
        Some(_) => 11,
    };
    if !(7..=game).contains(&tricks) {
        return None;
    }
    let table = match counting {
        Counting::Hcp => &HCP,
        Counting::Decimal => &DECIMAL,
        Counting::Whole => &WHOLE,
    };
    let side = usize::from(!ours);
    Some(match fit {
        None => {
            let (lines, width) = table.notrump[side];
            (lines[tricks - 7], width, REAL_PLAY_NOTRUMP)
        }
        Some(fit) => {
            let (lines, width) = table.suit[side][fit.clamp(6, 10) - 6];
            (lines[tricks - 7], width, REAL_PLAY_SUIT)
        }
    })
}

/// The standard normal distribution's chance of a value below `x`.
pub(crate) fn normal(x: f64) -> f64 {
    0.5 * erfc(-x / std::f64::consts::SQRT_2)
}

/// The complementary error function, to a relative error below 1.2e-7
/// (Numerical Recipes' `erfcc`).
fn erfc(x: f64) -> f64 {
    let z = x.abs();
    let t = 1.0 / (1.0 + 0.5 * z);
    let poly = -z * z - 1.265_512_23
        + t * (1.000_023_68
            + t * (0.374_091_96
                + t * (0.096_784_18 + t * (-0.186_288_06 + t * (0.278_868_07 + t * (-1.135_203_98 + t * (1.488_515_87 + t * (-0.822_152_23 + t * 0.170_872_77))))))));
    let r = t * poly.exp();
    if x >= 0.0 { r } else { 2.0 - r }
}

#[cfg(test)]
mod tests;
