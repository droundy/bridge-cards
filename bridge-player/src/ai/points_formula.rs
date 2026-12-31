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
//! the data are double dummy.
//!
//! Slams have a count and lines of their own, below.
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
mod convention;
#[cfg(test)]
pub(crate) mod fit;
mod losers;
pub(crate) mod people;
mod sheet;

pub(crate) use losers::{fewest_quick_losers, quick_losers};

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
/// When the seat's side declares a suit, the seat counts its own hand as its
/// suit high card points in the trump suit (`shcp_in`, unrounded): its
/// high-card points, less ½ for each point of an honour outside trumps that
/// is not protected, and its short suits outside trumps (a doubleton 1½, a
/// singleton 3, a void 4½, each less 1 for each trump it holds fewer than
/// 4).  To that add partner's high-card points, 1 for each of partner's
/// trumps beyond three, and, counted as the seat's own are,
/// by partner's trumps, each side suit that the calls have shown partner to
/// have at most one card of (which this takes to be none: [`whole_count`] is
/// told what has been shown).  So the two partners count the same contract
/// differently, each from its own seat.  At notrump the high-card
/// points are the count.  When the opponents declare, their points are 40
/// less ours, less 1 at a suit for each trump of a stack of ours (more than
/// half of our trumps in their suit in one of our hands).  These are the
/// [`WEIGHTS`] of the parts; everything comes from the hands' values
/// ([`whole_count`]), so that a table's entry can weigh it.
pub fn count(counting: Counting, knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer) -> f64 {
    let values = knowledge.hand.values();
    let partner = &knowledge.partner.0;
    match counting {
        Counting::Hcp => points(&values, partner, declarer.ours()),
        Counting::Whole => whole_count(&values, partner, &HandValuation::MAX, strain, declarer.ours()),
    }
}

/// [`count`] in whole points, from the values of the seat's hand, `mine`,
/// and of partner's whole hand, `partner`, for `strain` declared by our side
/// if `ours`.  `shown` is the most that the calls have shown of partner's
/// hand ([`HandValuation::MAX`] when nothing), which says which of partner's
/// short suits the seat knows of.
pub fn whole_count(mine: &HandValuation, partner: &HandValuation, shown: &HandValuation, strain: Option<Suit>, ours: bool) -> f64 {
    count_by(&WEIGHTS, mine, partner, shown, strain, ours, None)
}

/// What a hand brings of its own to our side's count up to game in `strain`
/// (`None` for notrump), as [`whole_count`] counts it from that hand's seat:
/// at a suit its suit high card points there, unrounded (its high-card
/// points, its short suits outside trumps, [`Part::Short`], and ½ off for
/// each point of its honours outside trumps that are not protected,
/// [`Part::Unprotected`]), and at notrump its high-card points.  The rest of
/// that count is read from partner's hand.
pub(crate) fn own_count(hand: &HandValuation, strain: Option<Suit>) -> f64 {
    let short = strain.map_or(0, |trumps| {
        let side = Suit::ALL.into_iter().filter(|&suit| suit != trumps);
        side.map(|suit| short_halves(usize::from(hand.length[trumps]), usize::from(hand.length[suit]))).sum()
    });
    let unprotected: u8 = Suit::ALL.into_iter().filter(|&suit| Some(suit) != strain).map(|suit| hand.unprotected_in_suit[suit]).sum();
    let weights = WEIGHTS[kind(strain.is_none(), true)];
    f64::from(hand.hcp) + weights[Part::Short as usize] * f64::from(short) + weights[Part::Unprotected as usize] * f64::from(unprotected)
}

/// A part of a count beyond the two hands' high-card points.  The first
/// four make the count up to game ([`WEIGHTS`]), which reads of partner only
/// what the auction tends to tell, points and trumps, and the short suits
/// that it has told; the rest are taken off for slams, where there is time to
/// go through the hand suit by suit.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Part {
    /// The seat's short suits, as its trumps can ruff in them.
    Short,
    /// Partner's trumps beyond three.
    PartnerTrumps,
    /// A stack of our trumps in the opponents' suit.
    Stack,
    /// Partner's short suits that have been shown, as partner's trumps can
    /// ruff in them.
    PartnerShort,
    /// The seat's high cards that are not protected.
    Unprotected,
    /// Partner's high cards that are not protected.
    PartnerUnprotected,
    /// The suits in which neither hand holds the ace, or at a suit a void:
    /// the side suits, at a suit.  A small slam that is missing one ace can
    /// spare no other trick (more such suits are quick losers, which
    /// [`fewest_quick_losers`] counts).
    Uncontrolled,
    /// The trumps that the declaring side's fit is short of six, which the
    /// lines, going no lower than six trumps, cannot tell.
    ShortFit,
}

/// How many [`Part`]s there are.
pub(crate) const PARTS: usize = 8;

impl Part {
    /// Every part, in the order of [`amounts`].
    pub(crate) const ALL: [Part; PARTS] = [Part::Short, Part::PartnerTrumps, Part::Stack, Part::PartnerShort, Part::Unprotected, Part::PartnerUnprotected, Part::Uncontrolled, Part::ShortFit];
}

/// What the [`Sheet`] has a player add when partner may hold more trumps
/// than the auction has shown: the whole points that fit best
/// (`fit_points_formula`).
pub(crate) const UNSHOWN_TRUMPS: u8 = 1;

/// The kinds of question that the parts weigh differently: we declare a
/// suit, we declare notrump, they declare a suit, they declare notrump.
#[cfg(test)]
pub(crate) const KINDS: [&str; 4] = ["we declare a suit", "we declare notrump", "they declare a suit", "they declare notrump"];

/// The kind of a question at notrump or not, declared by our side if
/// `ours`: an index into [`KINDS`].
pub(crate) fn kind(notrump: bool, ours: bool) -> usize {
    2 * usize::from(!ours) + usize::from(notrump)
}

/// What each [`Part`] adds to the count up to game for each unit of its
/// [`amounts`], by the [`kind`] of question.  Each trump that the declaring
/// side's fit is short of six takes 2 off, ours or theirs, as the lines go
/// no lower than six trumps (left free, 2.12 and 2.42; it takes the log
/// loss from 0.2327 a question to 0.2146, and the "6 or fewer" columns'
/// lines down about 1.2 points, to those of six trumps).  The short suits' amounts are in
/// half points, so their weight of ½ counts them in full.  A player can
/// seldom tell partner's short suits, so they count only once shown, and
/// partner's trumps beyond three stand for the rest (left free to fit, a
/// trump is worth about 1½).  At a suit the seat's own parts, its short
/// suits and ½ off for each point of its honours outside trumps that are
/// not protected, make its own hand its suit high card points in the trump
/// suit (`shcp_in`), as players count it (left free, the ½ is 0.62).  The
/// other parts for slams add little here.
pub(crate) const WEIGHTS: [[f64; PARTS]; 4] = [
    [0.5, 1.0, 0.0, 0.5, -0.5, 0.0, 0.0, -2.0],
    [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0],
    [0.0, 0.0, -1.0, 0.0, 0.0, 0.0, 0.0, -2.0],
    [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0],
];

/// The [`WEIGHTS`] of the count for slams: those up to game, which take ½
/// off for each point of the seat's honours outside trumps that are not
/// protected, at a suit, with the same for partner's, and the suits that neither hand controls: 1½ a side suit at a suit
/// and 1 a suit at notrump.  The suits are the one thing that a count from
/// both hands most lacked against everything that both hands hold (the
/// ceiling of `points_formula/convention.rs`), and these weights, with the
/// slam lines refitted, bid slams best of those tried; each part was kept
/// only if leaving it out and refitting cost the slams it bids
/// (`human_slam_counts`; `bridge-player/slam-model.md` says how).
pub(crate) const SLAM_WEIGHTS: [[f64; PARTS]; 4] = {
    let mut weights = WEIGHTS;
    // The seat's unprotected honours count against its side's contract, as
    // up to game, and so for the opponents'.
    let unprotected = Part::Unprotected as usize;
    (weights[2][unprotected], weights[3][unprotected]) = (0.5, 0.5);
    weights[0][Part::PartnerUnprotected as usize] = -0.5;
    (weights[0][Part::Uncontrolled as usize], weights[1][Part::Uncontrolled as usize]) = (-1.5, -1.0);
    weights
};

/// The count for slams: [`whole_count`] by [`SLAM_WEIGHTS`].
#[cfg(test)]
pub(crate) fn slam_count(mine: &HandValuation, partner: &HandValuation, shown: &HandValuation, strain: Option<Suit>, ours: bool) -> f64 {
    count_by(&SLAM_WEIGHTS, mine, partner, shown, strain, ours, None)
}

/// The declaring side's count by `weights`, [`WEIGHTS`] or [`SLAM_WEIGHTS`],
/// with the part `without` left out.
pub(crate) fn count_by(weights: &[[f64; PARTS]; 4], mine: &HandValuation, partner: &HandValuation, shown: &HandValuation, strain: Option<Suit>, ours: bool, without: Option<Part>) -> f64 {
    let (points, parts) = parts_by(weights, mine, partner, shown, strain, ours);
    let left_out = without.map_or(0.0, |part| parts[part as usize]);
    points + parts.iter().sum::<f64>() - left_out
}

/// The amounts of the [`Part`]s, in whole numbers, from the values of the
/// seat's hand, `mine`, and of partner's, `partner`, for `strain` declared by
/// our side if `ours`.  At a suit of ours, which is where partner's whole
/// hand is read: partner's trumps beyond three; each hand's short points in
/// its side suits, in halves ([`short_halves`]); each hand's points outside
/// trumps that are not
/// protected; and the side suits in which neither hand has the ace or a void.
/// Partner's short suits are only those in which `shown` allows partner one
/// card at most.  Elsewhere: the seat's points that are not protected, the
/// suits in which neither hand has the ace at notrump of ours, and at a suit of theirs the trumps of our stack
/// ([`stack`]).  Every amount is 0 where no count weighs it for the kind of
/// question.
pub(crate) fn amounts(mine: &HandValuation, partner: &HandValuation, shown: &HandValuation, strain: Option<Suit>, ours: bool) -> [u8; PARTS] {
    let mut amounts = [0; PARTS];
    let unprotected = |hand: &HandValuation| -> u8 { Suit::ALL.into_iter().map(|s| hand.unprotected_in_suit[s]).sum() };
    amounts[Part::Unprotected as usize] = unprotected(mine);
    if ours {
        // At notrump a void stops nothing.
        let controls = |hand: &HandValuation, suit: Suit| if strain.is_some() { hand.first_round_control[suit] } else { hand.ace_in_suit[suit] };
        amounts[Part::Uncontrolled as usize] =
            Suit::ALL.into_iter().filter(|&suit| Some(suit) != strain && controls(mine, suit) + controls(partner, suit) == 0).count() as u8;
    }
    let Some(trumps) = strain else { return amounts };
    let our_fit = mine.length[trumps] + partner.length[trumps];
    let fit = if ours { our_fit } else { 13u8.saturating_sub(our_fit) };
    amounts[Part::ShortFit as usize] = 6u8.saturating_sub(fit);
    if !ours {
        amounts[Part::Stack as usize] = stack(usize::from(mine.length[trumps]), usize::from(partner.length[trumps])) as u8;
        return amounts;
    }
    debug_assert_eq!(13, Suit::ALL.into_iter().map(|s| partner.length[s]).sum::<u8>(), "partner's values must be a whole hand's");
    // Honours in trumps are never wasted, whatever their length.
    amounts[Part::Unprotected as usize] -= mine.unprotected_in_suit[trumps];
    amounts[Part::PartnerUnprotected as usize] = unprotected(partner) - partner.unprotected_in_suit[trumps];
    amounts[Part::PartnerTrumps as usize] = trumps_beyond_three(partner.length[trumps]);
    for suit in Suit::ALL.into_iter().filter(|&s| s != trumps) {
        for (hand, short) in [(mine, Part::Short), (partner, Part::PartnerShort)] {
            if short == Part::PartnerShort && shown.length[suit] > 1 {
                continue;
            }
            amounts[short as usize] += short_halves(usize::from(hand.length[trumps]), usize::from(hand.length[suit]));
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

/// [`count_by`] in its parts: the declaring side's high-card points, and
/// what each [`Part`] adds by `weights`, in the order of [`Part::ALL`].
pub(crate) fn parts_by(weights: &[[f64; PARTS]; 4], mine: &HandValuation, partner: &HandValuation, shown: &HandValuation, strain: Option<Suit>, ours: bool) -> (f64, [f64; PARTS]) {
    let points = points(mine, partner, ours);
    let weights = weights[kind(strain.is_none(), ours)];
    if weights.iter().all(|&w| w == 0.0) {
        // A kind of question that no part is weighed for, such as the game
        // count at notrump, is its points alone.
        return (points, [0.0; PARTS]);
    }
    let amounts = amounts(mine, partner, shown, strain, ours);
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

/// Partner's trumps beyond three, with `length` cards in the trump suit
/// ([`Part::PartnerTrumps`]).
fn trumps_beyond_three(length: u8) -> u8 {
    length.saturating_sub(3)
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
struct Table<const SUIT: usize = 8, const NOTRUMP: usize = 6> {
    suit: [[([f64; SUIT], f64); 5]; 2],
    notrump: [([f64; NOTRUMP], f64); 2],
}

impl<const SUIT: usize, const NOTRUMP: usize> Table<SUIT, NOTRUMP> {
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
            ([15.7, 18.3, 20.8, 23.3, 25.7, 28.2, 30.6, 32.9], 2.72),
            ([13.1, 15.5, 17.9, 20.2, 22.6, 25.0, 27.4, 29.8], 2.50),
            ([10.1, 12.7, 15.4, 18.0, 20.5, 23.0, 25.6, 28.3], 2.64),
            ([6.8, 9.8, 13.1, 16.0, 18.9, 21.7, 24.6, 27.4], 2.91),
            ([3.3, 7.2, 10.8, 14.5, 17.7, 20.8, 24.0, 27.2], 3.22),
        ],
        [
            ([14.2, 16.8, 19.2, 21.6, 24.0, 26.4, 28.8, 31.0], 2.70),
            ([10.4, 12.7, 15.1, 17.4, 19.7, 22.1, 24.4, 26.8], 2.42),
            ([6.8, 9.5, 12.1, 14.8, 17.3, 19.8, 22.4, 25.0], 2.73),
            ([2.0, 5.1, 8.4, 11.4, 14.4, 17.3, 20.1, 23.0], 3.20),
            ([-2.7, 1.2, 5.0, 8.9, 12.2, 15.5, 18.9, 22.2], 3.79),
        ],
    ],
    notrump: [([14.7, 16.5, 18.3, 20.1, 22.0, 23.8], 2.60), ([14.7, 16.5, 18.3, 20.1, 22.0, 23.8], 2.60)],
};

/// The lines and widths of the count for slams ([`SLAM_WEIGHTS`]), fitted
/// as [`WHOLE`]'s are, but to the tricks beyond WHOLE's lines (12 and 13 at
/// a suit, 10 to 13 at notrump), the only ones that the bidder reads by this
/// count, with nothing shown of partner's short suits, and to deals solved
/// double dummy from before the opening lead (`bid-data --resolve`), since a
/// slam should count on good defence: after the robot's lead, a quarter to
/// two fifths of the slams that make would fail against the best one.  They
/// are fitted to the 60,000 training deals of the 80,000 published ones
/// ([`best_lead_records`](crate::ai::datagen)), leaving out our slams that
/// have more quick losers than they can spare, which are given no chance
/// whatever the count (`fit_slam_lines` prints them).  The lines below those
/// are WHOLE's, carried on, where the fit starts; nothing reads them.  A
/// width fitted with the lower levels too, as these once were, was narrower
/// and put the 13-trick lines at a suit about ½ point lower than the deals
/// with slams in reach say (`slam_lines_against_the_redeals`).
const SLAM: Table<10, 10> = Table {
    suit: [
        [
            ([15.7, 18.3, 20.8, 23.3, 25.7, 28.2, 30.6, 32.9, 36.8, 40.0], 3.64),
            ([13.1, 15.5, 17.9, 20.2, 22.6, 25.0, 27.4, 29.8, 33.0, 36.2], 3.69),
            ([10.1, 12.7, 15.4, 18.0, 20.5, 23.0, 25.6, 28.3, 31.0, 34.5], 3.70),
            ([6.8, 9.8, 13.1, 16.0, 18.9, 21.7, 24.6, 27.4, 29.2, 32.9], 4.09),
            ([3.3, 7.2, 10.8, 14.5, 17.7, 20.8, 24.0, 27.2, 28.2, 32.2], 4.30),
        ],
        [
            ([14.2, 16.8, 19.2, 21.6, 24.0, 26.4, 28.8, 31.0, 34.6, 37.5], 2.91),
            ([10.4, 12.7, 15.1, 17.4, 19.7, 22.1, 24.4, 26.8, 30.7, 33.8], 2.90),
            ([6.8, 9.5, 12.1, 14.8, 17.3, 19.8, 22.4, 25.0, 29.4, 33.0], 3.19),
            ([2.0, 5.1, 8.4, 11.4, 14.4, 17.3, 20.1, 23.0, 27.6, 31.7], 3.64),
            ([-2.7, 1.2, 5.0, 8.9, 12.2, 15.5, 18.9, 22.2, 27.0, 31.4], 4.00),
        ],
    ],
    notrump: [([14.7, 16.5, 18.3, 20.1, 22.0, 23.8, 25.3, 27.4, 29.5, 31.9], 2.65), ([14.7, 16.5, 18.3, 20.1, 22.0, 23.8, 26.8, 28.6, 30.4, 32.9], 2.29)],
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

/// The whole count for slams ([`SLAM_WEIGHTS`]) at which a contract of
/// `tricks` tricks makes half the time, as [`threshold`] is of the count up
/// to game, for any number of tricks to thirteen.  It says what a slam
/// makes, and how many tricks short of one a contract above game does.
pub fn slam_threshold(play: Play, ours: bool, fit: Option<usize>, tricks: usize) -> Option<i32> {
    rounded_line(&SLAM, play, ours, fit, tricks)
}

/// The chance of `tricks` tricks by the count for slams, `count`: the normal
/// curve of the count less the contract's line in [`SLAM`], over its width,
/// as fitted.  The sheet reads the same line to the whole point
/// ([`slam_threshold`]) with its one width.
pub fn slam_chance_at(play: Play, ours: bool, fit: Option<usize>, tricks: usize, count: f64) -> Option<f64> {
    curve(&SLAM, play, ours, fit, tricks, count)
}

/// The width, in points, of the sheet's one row of chances: about the width
/// of the normal curve for every contract that fits the data best by log
/// loss (2.9 by `fit_points_formula`; the contracts' own widths are 2.41 to
/// 3.77).
pub const SHEET_WIDTH: f64 = 2.9;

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
    rounded_line(&WHOLE, play, ours, fit, tricks)
}

/// The line of `table` for a contract, with what real play costs for
/// [`Play::Real`], to the nearest whole point.
fn rounded_line<const S: usize, const N: usize>(table: &Table<S, N>, play: Play, ours: bool, fit: Option<usize>, tricks: usize) -> Option<i32> {
    let (line, _, real) = line(table, ours, fit, tricks)?;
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
/// count can end in a half, for a short suit,
/// which takes the chance as far between those of the whole counts on
/// either side.
pub fn chance_by_offset(offset: f64) -> f64 {
    let below = f64::from(percent_by_offset(offset.floor() as i32));
    let above = f64::from(percent_by_offset(offset.ceil() as i32));
    let between = offset - offset.floor();
    ((1.0 - between) * below + between * above) / 100.0
}

/// The normal curve of the count less the contract's line, over its width.
fn curve<const S: usize, const N: usize>(table: &Table<S, N>, play: Play, ours: bool, fit: Option<usize>, tricks: usize, points: f64) -> Option<f64> {
    let (line, width, real) = line(table, ours, fit, tricks)?;
    let line = if play == Play::Real { line + real } else { line };
    Some(normal((points - line) / width))
}

/// What real play adds to a line at `fit` trumps (`None` at notrump).
fn real_play(fit: Option<usize>) -> f64 {
    if fit.is_some() { REAL_PLAY_SUIT } else { REAL_PLAY_NOTRUMP }
}

/// The line and the width in `table` of a contract of `tricks` tricks with
/// `fit` trumps (`None` at notrump), and the points that real play costs,
/// or `None` for no tricks or a contract above the five (at notrump, above
/// game).  Below [`FEWEST_TRICKS`] the lines go on by the spacing of the
/// lowest two.
fn line<const S: usize, const N: usize>(table: &Table<S, N>, ours: bool, fit: Option<usize>, tricks: usize) -> Option<(f64, f64, f64)> {
    let (lines, width) = table.column(ours, fit);
    let real = real_play(fit);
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
