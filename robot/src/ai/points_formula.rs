//! A formula, in points, for the chance that a contract up to game makes:
//! what a player can count at the table, and what a bidder can explain.
//!
//! The declaring side's points, counted from one seat's hand and partner's
//! (as [`Knowledge::exact`] tells it), are compared with
//! the points that the contract needs to make half the time, its line, and
//! the chance is the normal curve of the difference over a width:
//!
//! ```text
//! P(make) = Φ((points − line) / width)
//! ```
//!
//! The weights of the count's parts ([`WEIGHTS`]), its lines and its widths
//! are fitted to the double-dummy data by maximum likelihood, by the ignored
//! test `fit_points_formula` (in `fit.rs`), which also says what each weight
//! is worth to the fit.  The lines and widths are by the declaring side's
//! trumps and whose side declares, since the count of the seat's own hand is
//! not the same when it declares as when it defends.  Real play takes about
//! a sixth of a trick fewer than double dummy after a robot's lead at a suit
//! and a third at notrump ([`SUIT_EXPERT_LOSS`] and [`NOTRUMP_EXPERT_LOSS`]),
//! which costs the points of [`REAL_PLAY_SUIT`] and [`REAL_PLAY_NOTRUMP`];
//! [`Play::Real`] adds them to the lines, and the tests leave them out, as
//! the data are double dummy.  Slams are left to other means.
//!
//! A player counts in whole points ([`Counting::Whole`]) from a sheet
//! ([`Sheet`]) of two small tables: each contract's threshold, the whole
//! count at which it makes half the time ([`threshold`]), and one row of the
//! chance of making by how far the count is above or below the threshold
//! ([`chance_by_offset`]), the normal curve of one width for every contract.
//! The bidder weighs exactly what the sheet prints.

use super::knowledge::{Declarer, Knowledge};
use bridge_deck::{HandValuation, Suit};

#[cfg(test)]
mod fit;
/// Only the tests use it, until the judgement weighs it.
#[cfg(test)]
mod losers;
/// Only the tests use it: the count worked from what has been shown.
#[cfg(test)]
mod shown;
mod sheet;

pub use sheet::{Sheet, SheetBody};

/// How the seat counts the declaring side's points.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Counting {
    /// The two hands' high-card points alone.
    Hcp,
    /// High-card points, adjusted for the shapes and honours of the two
    /// hands by the parts of [`WEIGHTS`], for a player to count.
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

/// The chance that experts' play costs the declarer a trick against double
/// dummy after a robot's opening lead, at notrump.  Experts, in
/// Pavlicek's count of tournament deals (<https://www.rpbridge.net/8j45.htm>),
/// take 0.20 tricks fewer than double dummy after the opening lead, and
/// their leads give the declarer 0.36 more than double dummy would; our
/// robot's leads give 0.47, or 0.11 more than experts'.  So the declarer
/// takes 0.31 fewer with experts than double dummy after our lead.  It is
/// only a mean from published counts, the same for every deal, and for all
/// contracts (games lose 0.21 after the lead, against 0.16 for all), so it
/// is rough.
pub const NOTRUMP_EXPERT_LOSS: f64 = 0.31;

/// [`NOTRUMP_EXPERT_LOSS`] in a suit: experts take 0.15 tricks fewer than
/// double dummy after the lead, and our leads give the declarer 0.01 more
/// than theirs.
pub const SUIT_EXPERT_LOSS: f64 = 0.16;

/// The points that real play costs the declarer at a suit, when the
/// declarer takes a trick fewer with the chance [`SUIT_EXPERT_LOSS`].  It
/// came from the model of tricks that the formula grew out of; refitted on
/// the formula's own lines (`fit_points_formula`), it is 0.37, and 0.55 at
/// notrump.
pub const REAL_PLAY_SUIT: f64 = 0.5;
/// The points that real play costs the declarer at notrump, with the chance
/// [`NOTRUMP_EXPERT_LOSS`].
pub const REAL_PLAY_NOTRUMP: f64 = 0.67;

/// The points that the declaring side counts, with the seat's hand and
/// partner's from `knowledge`, for `strain` declared by `declarer`.  Partner's
/// values are those of a whole hand ([`Knowledge::exact`]): bounds on what
/// partner may hold will not do, so a seat that does not know partner's hand
/// counts every hand that partner may hold and averages the chances.
///
/// When the seat's side declares a suit, to the two hands' high-card points
/// add, for each hand, its short suits outside trumps (a doubleton 1½, a
/// singleton 3, a void 4½, each less 1 for each trump the hand holds fewer
/// than 4), ¼ for each of its high-card points in trumps, and take ½ for each
/// of its points outside trumps that are not protected; add ½ for each of
/// partner's trumps beyond three; take 1 for each king or queen opposite the
/// other hand's singleton or void, and for each ace opposite a void; and add
/// ½ for each ace opposite a singleton.  At notrump only the seat's honours
/// that are not protected count.  When the opponents declare, their points
/// are 40 less ours, and the seat's honours that are not protected help them,
/// as do its top trumps against them, and a stack of trumps (more than half
/// of our trumps in their suit in one of our hands) costs them.
///
/// | Part | we declare a suit | we declare notrump | they declare a suit | they declare notrump |
/// |---|---|---|---|---|
/// | the seat's short points, and partner's | 1 | | | |
/// | partner's trumps beyond 3 | ½ | | | |
/// | the seat's points not protected (outside trumps, at our suit) | −½ | −½ | +½ | +½ |
/// | partner's, outside trumps | −½ | | | |
/// | a stack, by its trumps | | | −1 | |
/// | the seat's high-card points in trumps | +¼ | | −⅛ | |
/// | partner's | +¼ | | | |
/// | honours that could have been ruffed anyway | −1 | | | |
/// | aces opposite a singleton | +½ | | | |
///
/// These are the [`WEIGHTS`] of the parts.
/// The points that are not protected are those that `shcp` leaves out: 2
/// of a singleton king or queen, 1 of a singleton jack or of a doubleton
/// king, queen or jack.  Everything comes from the hands' values
/// ([`whole_count`]), so that a table's entry can weigh it.
pub fn count(counting: Counting, knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer) -> f64 {
    let values = knowledge.hand.values();
    let partner = &knowledge.partner.0;
    match counting {
        Counting::Hcp => points(&values, partner, declarer.ours()),
        Counting::Whole => whole_count(&values, partner, strain, declarer.ours()),
    }
}

/// [`count`] in whole points, from the values of the seat's hand, `mine`,
/// and of partner's whole hand, `partner`, for `strain` declared by our side
/// if `ours`.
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
    /// Partner's short suits, as partner's trumps can ruff in them.
    PartnerShort,
    /// Partner's high cards that are not protected.
    PartnerUnprotected,
    /// Partner's high cards in our trumps.
    PartnerTrumpHonours,
    /// The honours of either hand that the other could have ruffed anyway.
    Unneeded,
    /// The aces of either hand opposite a singleton.
    AceBySingleton,
}

/// How many [`Part`]s there are.
pub(crate) const PARTS: usize = 10;

impl Part {
    /// Every part, in the order of [`whole_parts`].
    pub(crate) const ALL: [Part; PARTS] = [
        Part::Short,
        Part::PartnerTrumps,
        Part::Unprotected,
        Part::Stack,
        Part::TrumpHonours,
        Part::PartnerShort,
        Part::PartnerUnprotected,
        Part::PartnerTrumpHonours,
        Part::Unneeded,
        Part::AceBySingleton,
    ];
}

/// The kinds of question that the parts weigh differently: we declare a
/// suit, we declare notrump, they declare a suit, they declare notrump.
#[cfg(test)]
pub(crate) const KINDS: [&str; 4] = ["we declare a suit", "we declare notrump", "they declare a suit", "they declare notrump"];

/// The kind of a question at notrump or not, declared by our side if
/// `ours`: an index into [`KINDS`].
pub(crate) fn kind(notrump: bool, ours: bool) -> usize {
    2 * usize::from(!ours) + usize::from(notrump)
}

/// What each [`Part`] adds to the count for each unit of its [`amounts`], by
/// the [`kind`] of question.  The short suits' amounts are in half points, so
/// their weight of ½ counts them in full.  Left free to fit the double-dummy
/// data (`fit_points_formula`, on the training part of 100,000 deals), they
/// are, at our suit and in the order of [`Part::ALL`], 0.62, 0.67, −0.62,
/// 0.27, 0.46, −0.68, 0.23, −0.94 and 0.45; −0.40 at our notrump; 0.44,
/// −1.18 and −0.18 at their suit; and 0.41 at their notrump, which lowers the
/// log loss by 0.0009 a question, against 0.018 for all the parts together.
/// These are rounded for a player to count.
pub(crate) const WEIGHTS: [[f64; PARTS]; 4] = [
    [0.5, 0.5, -0.5, 0.0, 0.25, 0.5, -0.5, 0.25, -1.0, 0.5],
    [0.0, 0.0, -0.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0],
    [0.0, 0.0, 0.5, -1.0, -0.125, 0.0, 0.0, 0.0, 0.0, 0.0],
    [0.0, 0.0, 0.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0],
];

/// The amounts of the [`Part`]s, in whole numbers, from the values of the
/// seat's hand, `mine`, and of partner's, `partner`, for `strain` declared by
/// our side if `ours`.  At a suit of ours, which is where partner's whole
/// hand is read: each hand's short points in its side suits, in halves
/// ([`short_halves`]); partner's trumps beyond three; each hand's points
/// outside trumps that are not protected, and its high-card points in trumps;
/// the kings and queens opposite the other hand's singleton or void, and the
/// aces opposite a void; and the aces opposite a singleton.  Elsewhere: the
/// seat's points that are not protected, its high-card points in their
/// trumps, and the trumps of a stack.  An amount counts only where
/// [`WEIGHTS`] weighs it for the kind of question.
pub(crate) fn amounts(mine: &HandValuation, partner: &HandValuation, strain: Option<Suit>, ours: bool) -> [u8; PARTS] {
    let mut amounts = [0; PARTS];
    let unprotected = |hand: &HandValuation| -> u8 { Suit::ALL.into_iter().map(|s| hand.unprotected_in_suit[s]).sum() };
    amounts[Part::Unprotected as usize] = unprotected(mine);
    let Some(trumps) = strain else { return amounts };
    amounts[Part::TrumpHonours as usize] = mine.hcp_in_suit[trumps];
    if !ours {
        amounts[Part::Stack as usize] = stack(usize::from(mine.length[trumps]), usize::from(partner.length[trumps])) as u8;
        return amounts;
    }
    debug_assert_eq!(13, Suit::ALL.into_iter().map(|s| partner.length[s]).sum::<u8>(), "partner's values must be a whole hand's");
    // Honours in trumps are never wasted, whatever their length.
    amounts[Part::Unprotected as usize] -= mine.unprotected_in_suit[trumps];
    amounts[Part::PartnerUnprotected as usize] = unprotected(partner) - partner.unprotected_in_suit[trumps];
    amounts[Part::PartnerTrumpHonours as usize] = partner.hcp_in_suit[trumps];
    amounts[Part::PartnerTrumps as usize] = partner.length[trumps].saturating_sub(3);
    for suit in Suit::ALL.into_iter().filter(|&s| s != trumps) {
        for (hand, other, short) in [(mine, partner, Part::Short), (partner, mine, Part::PartnerShort)] {
            amounts[short as usize] += short_halves(usize::from(hand.length[trumps]), usize::from(hand.length[suit]));
            // What the other hand's honours in the suit are worth opposite
            // this one's shortness in it.
            match hand.length[suit] {
                0 => amounts[Part::Unneeded as usize] += other.ace_in_suit[suit] + other.king_in_suit[suit] + other.queen_in_suit[suit],
                1 => {
                    amounts[Part::Unneeded as usize] += other.king_in_suit[suit] + other.queen_in_suit[suit];
                    amounts[Part::AceBySingleton as usize] += other.ace_in_suit[suit];
                }
                _ => {}
            }
        }
    }
    amounts
}

/// The declaring side's high-card points, from the seat's hand `mine` and
/// partner's: ours if `ours`, else 40 less ours.
pub(crate) fn points(mine: &HandValuation, partner: &HandValuation, ours: bool) -> f64 {
    let our_points = f64::from(mine.hcp) + f64::from(partner.hcp);
    if ours { our_points } else { 40.0 - our_points }
}

/// [`whole_count`] in its parts: the declaring side's high-card points, and
/// what each [`Part`] adds, in the order of [`Part::ALL`].
pub(crate) fn whole_parts(mine: &HandValuation, partner: &HandValuation, strain: Option<Suit>, ours: bool) -> (f64, [f64; PARTS]) {
    let points = points(mine, partner, ours);
    let amounts = amounts(mine, partner, strain, ours);
    let weights = WEIGHTS[kind(strain.is_none(), ours)];
    (points, std::array::from_fn(|p| weights[p] * f64::from(amounts[p])))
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

/// The trumps of a stack, against the opponents' suit: how many more than
/// half of our `mine` and `his` trumps in it one of our hands holds.
pub(crate) fn stack(mine: usize, his: usize) -> f64 {
    mine.max(his) as f64 - ((mine + his) as f64 / 2.0).ceil()
}

/// The short points, in halves, of a side suit of `length` cards in a hand
/// with `trumps` trumps to ruff with: a doubleton 1½, a singleton 3, a void
/// 4½, each less 1 for each trump fewer than 4, never below 0.
pub(crate) fn short_halves(trumps: usize, length: usize) -> u8 {
    let shape: usize = match length {
        0 => 9,
        1 => 6,
        2 => 3,
        _ => 0,
    };
    shape.saturating_sub(2 * 4usize.saturating_sub(trumps)) as u8
}

/// The fewest tricks that a table has a fitted line for, so that the
/// chances of going down several tricks are fitted too.  The lines for
/// fewer, down to one trick, go on down by the spacing of the lowest two:
/// a side with nine trumps or more takes them nearly always, and the data
/// do not place a line that is nearly never failed.
pub const FEWEST_TRICKS: usize = 4;

/// The lines (4 to 11 tricks) and the width at a suit, by the declaring
/// side's trumps (6 or fewer, 7, 8, 9, 10 or more), and at notrump (4 to 9
/// tricks), for our side declaring and for theirs, of one count.
#[derive(Clone, Debug)]
struct Table {
    suit: [[([f64; 8], f64); 5]; 2],
    notrump: [([f64; 6], f64); 2],
}

impl Table {
    /// The lines and the width when the declaring side has `fit` trumps
    /// (`None` at notrump) and is ours if `ours`.
    fn column(&self, ours: bool, fit: Option<usize>) -> (&[f64], f64) {
        let side = usize::from(!ours);
        match fit {
            Some(fit) => {
                let (lines, width) = &self.suit[side][fit.clamp(6, 10) - 6];
                (lines, *width)
            }
            None => {
                let (lines, width) = &self.notrump[side];
                (lines, *width)
            }
        }
    }
}

impl Counting {
    /// Its table of lines and widths.
    fn table(self) -> &'static Table {
        match self {
            Counting::Hcp => &HCP,
            Counting::Whole => &WHOLE,
        }
    }
}

/// [`Counting::Hcp`]'s table: the same for either side.  Its lines for 4
/// to 6 tricks are from `fit_points_formula`, the others from an earlier
/// fit.
const HCP: Table = Table {
    suit: [HCP_SUIT, HCP_SUIT],
    notrump: [([14.7, 16.5, 18.3, 20.0, 21.8, 23.7], 2.51), ([14.7, 16.5, 18.3, 20.0, 21.8, 23.7], 2.51)],
};
const HCP_SUIT: [([f64; 8], f64); 5] = [
    ([16.4, 19.0, 21.4, 23.6, 26.0, 28.6, 31.1, 33.6], 3.87),
    ([11.2, 13.5, 15.9, 18.2, 20.6, 22.9, 25.3, 27.9], 2.53),
    ([7.2, 9.8, 12.4, 15.2, 17.7, 20.1, 22.8, 25.6], 2.78),
    ([2.7, 5.8, 9.1, 12.0, 15.1, 18.0, 20.9, 23.9], 3.29),
    ([-2.3, 1.5, 5.3, 9.2, 12.5, 15.7, 19.2, 22.8], 3.88),
];

/// [`Counting::Whole`]'s table.  Its lines and widths are fitted by
/// maximum likelihood, one width for the eight numbers of tricks of each
/// fit and side (six at notrump), on the training part of 100,000 deals
/// (`fit_points_formula`).
const WHOLE: Table = Table {
    suit: [
        [
            ([18.5, 21.1, 23.6, 26.1, 28.6, 31.1, 33.6, 35.9], 3.03),
            ([14.7, 17.1, 19.7, 22.2, 24.6, 27.1, 29.6, 32.1], 2.46),
            ([11.9, 14.6, 17.4, 20.2, 22.8, 25.4, 28.2, 30.9], 2.53),
            ([8.8, 12.0, 15.4, 18.4, 21.5, 24.4, 27.4, 30.3], 2.79),
            ([5.3, 9.6, 13.5, 17.4, 20.7, 23.9, 27.2, 30.4], 3.06),
        ],
        [
            ([15.7, 18.2, 20.7, 23.1, 25.6, 28.0, 30.4, 32.8], 3.38),
            ([10.3, 12.6, 15.0, 17.4, 19.7, 22.1, 24.4, 26.8], 2.41),
            ([6.7, 9.4, 12.1, 14.7, 17.3, 19.8, 22.4, 25.1], 2.74),
            ([1.9, 5.0, 8.4, 11.4, 14.4, 17.3, 20.2, 23.1], 3.21),
            ([-2.7, 1.2, 5.1, 9.0, 12.4, 15.7, 19.0, 22.3], 3.77),
        ],
    ],
    notrump: [([14.5, 16.3, 18.0, 19.9, 21.7, 23.5], 2.56), ([15.0, 16.8, 18.5, 20.4, 22.2, 24.1], 2.56)],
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
/// `strain`, by the seat's `knowledge` counted by `counting`, for any number
/// of tricks from one up to game (in a major, the four level), below the one
/// level as the lines go on down ([`FEWEST_TRICKS`]), or `None` for no tricks
/// or above game.  In whole points it is the chance that the
/// [`Sheet`] prints, so that what the bidder weighs is what it can explain.
pub fn chance_of_making(counting: Counting, play: Play, knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer, tricks: usize) -> Option<f64> {
    if tricks > game_tricks(strain) {
        return None;
    }
    chance_at(counting, play, declarer.ours(), knowledge.trumps(strain, declarer), tricks, count(counting, knowledge, strain, declarer))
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
    curve(counting.table(), play, ours, fit, tricks, points)
}

/// The width, in points, of the sheet's one row of chances: about the width
/// of the normal curve for every contract that fits the data best by log
/// loss (2.9 by `fit_points_formula`; the contracts' own widths are 2.41 to
/// 3.77).
pub const SHEET_WIDTH: f64 = 2.8;

/// How far from the threshold the sheet's row of chances goes either way:
/// as far as the chance rounds to 0% and 100%, where it stays beyond.  A
/// floor of 1% and a ceiling of 99% would leave every contract a chance of
/// taking no tricks at all.
pub const SHEET_OFFSETS: i32 = 8;

/// The whole count at which a contract of `tricks` tricks makes half the
/// time, as the [`Sheet`] prints it: the line of [`Counting::Whole`], with
/// what real play costs for [`Play::Real`], to the nearest whole point.  The
/// arguments are as for [`chance_at`].
pub fn threshold(play: Play, ours: bool, fit: Option<usize>, tricks: usize) -> Option<i32> {
    let (line, _, real) = line(&WHOLE, ours, fit, tricks)?;
    let line = if play == Play::Real { line + real } else { line };
    Some(line.round() as i32)
}

/// The chance, in whole percent, of making a contract when the count is
/// `offset` points above its threshold (below when negative): the normal
/// curve of the offset over [`SHEET_WIDTH`], from 0% to 100%.
pub fn percent_by_offset(offset: i32) -> u8 {
    // Beyond [`SHEET_OFFSETS`] it stays at 0% or 100%, so the chances are
    // worked out once, for the offsets up to it either way.
    static PERCENTS: std::sync::LazyLock<Vec<u8>> = std::sync::LazyLock::new(|| {
        (-SHEET_OFFSETS..=SHEET_OFFSETS).map(|offset| (100.0 * normal(f64::from(offset) / SHEET_WIDTH)).round() as u8).collect()
    });
    PERCENTS[(offset.clamp(-SHEET_OFFSETS, SHEET_OFFSETS) + SHEET_OFFSETS) as usize]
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
fn curve(table: &Table, play: Play, ours: bool, fit: Option<usize>, tricks: usize, points: f64) -> Option<f64> {
    let (line, width, real) = line(table, ours, fit, tricks)?;
    let line = if play == Play::Real { line + real } else { line };
    Some(normal((points - line) / width))
}

/// The line and the width in `table` of a contract of `tricks` tricks with
/// `fit` trumps (`None` at notrump), and the points that real play costs,
/// or `None` for no tricks or a contract above the five (at notrump, above
/// game).  Below [`FEWEST_TRICKS`] the lines go on by the spacing of the
/// lowest two.
fn line(table: &Table, ours: bool, fit: Option<usize>, tricks: usize) -> Option<(f64, f64, f64)> {
    let (lines, width) = table.column(ours, fit);
    let real = if fit.is_some() { REAL_PLAY_SUIT } else { REAL_PLAY_NOTRUMP };
    let line = match tricks.checked_sub(FEWEST_TRICKS) {
        Some(above) => *lines.get(above)?,
        None if tricks > 0 => lines[0] - (FEWEST_TRICKS - tricks) as f64 * (lines[1] - lines[0]),
        None => return None,
    };
    Some((line, width, real))
}

/// The standard normal distribution's chance of a value below `x`.
pub(crate) fn normal(x: f64) -> f64 {
    0.5 * erfc(-x / std::f64::consts::SQRT_2)
}

/// The standard normal density.
#[cfg(test)]
pub(crate) fn density(x: f64) -> f64 {
    (-x * x / 2.0).exp() / (2.0 * std::f64::consts::PI).sqrt()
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
