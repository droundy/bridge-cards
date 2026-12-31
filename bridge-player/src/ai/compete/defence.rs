//! Defence points: how the judgement counts the chance of setting the
//! opponents' contract of game or more, to double it, or of their making it,
//! to outbid it in sacrifice.  It is a count a player can make at the table:
//!
//! ```text
//! defence = own suit high card points in their trumps (high-card points at notrump)
//!         + PARTNER × partner's high-card points
//!         + QUICK × own quick tricks
//! ```
//!
//! Quick tricks are the aces and the kings under them outside their trumps,
//! and the top trumps in a row from the ace; at notrump the top cards in a
//! row from the ace of each suit.  The chance that they take at least so many
//! tricks is a normal curve of the defence, with a line for each number of
//! tricks from the contract down to three down and a width, for each kind of
//! their contract ([`Kind`]).
//!
//! The lines are fitted ([`tests::fit_defence_points`]) on the positions of
//! the robots' own auctions in which the opponents have bid the contract and
//! it is the seat's call, with partner's hand as dealt, so that what their
//! bidding shows of their strength is in the lines: they know their hands
//! better than we do, and a contract that they chose makes more often than
//! one that their points alone would say.  The judgement does not know
//! partner's points, so it counts partner at the least that the calls have
//! shown to double.  A bid over their contract is weighed with each hand
//! dealt to partner, and has to gain with partner's weaker hands and with
//! the stronger ([`Situation::weigh_over`]).  The booklet words all this
//! from the constants ([`explanation`]).

use super::*;
use crate::ai::points_formula::normal;
use crate::ai::Explanation;

/// The kinds of the opponents' contract that the defence has lines for: a
/// game in a major, a contract of five in a suit, a game or more in notrump
/// below a slam, and a slam.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Kind {
    MajorGame,
    Five,
    Notrump,
    Slam,
}

impl Kind {
    #[cfg(test)]
    pub(crate) const ALL: [Kind; 4] = [Kind::MajorGame, Kind::Five, Kind::Notrump, Kind::Slam];

    /// The kind of the contract `contract`, if it is a game or more.
    pub(crate) fn of(contract: Bid) -> Option<Kind> {
        let level = contract.level()?;
        match (level, trump(contract)) {
            (6.., _) => Some(Kind::Slam),
            (3.., None) => Some(Kind::Notrump),
            (5, Some(_)) => Some(Kind::Five),
            (4, Some(Suit::Hearts | Suit::Spades)) => Some(Kind::MajorGame),
            _ => None,
        }
    }
}

/// What each of partner's high-card points adds to the defence: 1.17 fitted
/// freely on 31,250 positions of 40,000 deals, rounded to halves.
pub(crate) const PARTNER: f64 = 1.0;

/// What each quick trick adds to the defence: 0.99 fitted freely, rounded.
/// Fitted freely, the two weights take the log loss from 0.19450 a question
/// to 0.19321.
pub(crate) const QUICK: f64 = 1.0;

/// For each [`Kind`], the defence at which they take at least the tricks of
/// the contract, and one, two and three fewer, half the time; and the width
/// of the curve.  Fitted by [`tests::fit_defence_points`], with the weights
/// rounded.  On the test deals, with partner's points as dealt, each tenth
/// of the chance that the contract makes is within 3% of how often it did.
/// They make three times in four, whatever the kind: they know their hands.
pub(crate) const LINES: [([f64; 4], f64); 4] =
    [([22.1, 27.1, 31.7, 36.0], 5.82), ([21.3, 29.3, 35.2, 40.5], 11.32), ([17.5, 19.7, 21.8, 24.1], 3.26), ([16.9, 24.5, 29.4, 33.6], 7.50)];

/// The quick tricks of `hand` against a contract in `strain`.
pub(crate) fn quick_tricks(hand: &HandValuation, strain: Option<Suit>) -> u8 {
    let in_a_row = |suit: Suit| {
        let (a, k, q) = (hand.ace_in_suit[suit], hand.king_in_suit[suit], hand.queen_in_suit[suit]);
        a + a * k + a * k * q
    };
    Suit::ALL
        .into_iter()
        .map(|suit| match strain {
            Some(trumps) if suit == trumps => in_a_row(suit),
            Some(_) => hand.ace_in_suit[suit] * (1 + hand.king_in_suit[suit]),
            None => in_a_row(suit),
        })
        .sum()
}

/// The seat's own part of the defence against a contract in `strain`, by
/// the weights `quick`: its suit high card points there, or high-card points
/// at notrump, and its quick tricks.
pub(crate) fn own_defence(hand: &HandValuation, strain: Option<Suit>, quick: f64) -> f64 {
    let points = strain.map_or(hand.hcp, |suit| hand.shcp_in[suit]);
    f64::from(points) + quick * f64::from(quick_tricks(hand, strain))
}

/// The defence of the seat's hand `hand` with partner holding `partner`
/// high-card points, against a contract in `strain`.
pub(crate) fn defence(hand: &HandValuation, partner: f64, strain: Option<Suit>) -> f64 {
    own_defence(hand, strain, QUICK) + PARTNER * partner
}

/// The chances that the opponents take at least each number of tricks from
/// none to thirteen and one more, in `contract`, against `defence`, by the
/// `lines` of its kind; `None` if it is below game.  Below three down the
/// lines go on by the spacing of the last two, and above the contract, whose
/// overtricks do not count, by that of the first two.
pub(crate) fn chances_by(lines: &[([f64; 4], f64); 4], contract: Bid, defence: f64) -> Option<Vec<f64>> {
    let kind = Kind::of(contract)?;
    let (lines, width) = &lines[kind as usize];
    let need = contract.level()? + 6;
    let line = |down: i64| -> f64 {
        match down {
            ..0 => lines[0] + down as f64 * (lines[1] - lines[0]),
            0..=3 => lines[down as usize],
            _ => lines[3] + (down - 3) as f64 * (lines[3] - lines[2]),
        }
    };
    let mut least_so_far: f64 = 1.0;
    Some(
        (0..=14)
            .map(|tricks: usize| {
                let chance = match tricks {
                    0 => 1.0,
                    14 => 0.0,
                    t => normal((line(need as i64 - t as i64) - defence) / width),
                };
                least_so_far = least_so_far.min(chance);
                least_so_far
            })
            .collect(),
    )
}

/// [`chances_by`] by the fitted [`LINES`].
pub(crate) fn chances(contract: Bid, defence: f64) -> Option<Vec<f64>> {
    chances_by(&LINES, contract, defence)
}

/// What the long cards add to a hand's high-card points, at most, nine times
/// in ten: a call that bounds only the high-card points with the long cards
/// (`lhcp`) is taken to show at least this many fewer high-card points.  Of
/// partner's hands where the calls bound only those, in
/// [`tests::fit_defence_points`], the median adds 1, and nine in ten 3 or
/// fewer.
pub(crate) const LONG_POINTS: u8 = 3;

/// The most high-card points that bounds `(min, max)` allow, which the long
/// cards' bound caps too, as they only add to them.
fn hcp_most((_, max): &(HandValuation, HandValuation)) -> u8 {
    max.hcp.min(max.lhcp)
}

/// The bounds `shown` of the hands on the left, partner's, on the right and
/// the seat's own, each hand's high-card points held to what the others'
/// bounds leave of the 40.
pub(crate) fn within_forty(shown: &mut [(HandValuation, HandValuation); 4]) {
    let (least, most): (Vec<u8>, Vec<u8>) = shown.iter().map(|b| (b.0.hcp, hcp_most(b))).unzip();
    for (k, (min, max)) in shown.iter_mut().enumerate() {
        let others = |of: &[u8]| -> u8 { (0..4).filter(|&o| o != k).map(|o| of[o]).sum() };
        min.hcp = min.hcp.max(40u8.saturating_sub(others(&most)));
        max.hcp = max.hcp.min(40u8.saturating_sub(others(&least))).max(min.hcp);
    }
}

/// The least high-card points that partner may hold when the seat holds
/// `mine`, by `shown` ([`within_forty`]): where partner's calls bound only
/// the points with the long cards, those less [`LONG_POINTS`].
pub(crate) fn partner_least(shown: &[(HandValuation, HandValuation); 4], mine: &HandValuation) -> f64 {
    let [left, partner, right, _] = shown;
    let left_over = 40i32 - i32::from(mine.hcp) - i32::from(hcp_most(left)) - i32::from(hcp_most(right));
    let from_long = i32::from(partner.0.lhcp) - i32::from(LONG_POINTS);
    f64::from(i32::from(partner.0.hcp).max(from_long).max(left_over).max(0))
}

/// The most high-card points that partner may hold when the seat holds
/// `mine`, by `shown` ([`within_forty`]).
#[cfg(test)]
pub(crate) fn partner_most(shown: &[(HandValuation, HandValuation); 4], mine: &HandValuation) -> f64 {
    let [left, partner, right, _] = shown;
    let left_over = 40i32 - i32::from(mine.hcp) - i32::from(left.0.hcp) - i32::from(right.0.hcp);
    f64::from(i32::from(hcp_most(partner)).min(left_over).max(0))
}

#[cfg(test)]
mod tests;

/// `points` to the nearest half, as people write it: "7" or "7½".
fn halves(points: f64) -> String {
    let halves = (2.0 * points).round() as i64;
    match (halves / 2, halves % 2) {
        (0, 1) => "½".to_string(),
        (whole, 1) => format!("{whole}½"),
        (whole, _) => whole.to_string(),
    }
}

/// `weight` times a count, in words: nothing for one.
fn times(weight: f64) -> String {
    if weight == 1.0 { String::new() } else { format!("{} times ", halves(weight)) }
}

/// The defence in words, for the booklet: how it is counted, the defence
/// points at which each result of each kind of their contract is the
/// likeliest ([`LINES`]), and how the judgement doubles and bids over it.
pub(crate) fn explanation() -> Explanation {
    let kinds = [(Kind::MajorGame, "four of a major"), (Kind::Five, "five of a suit"), (Kind::Notrump, "3NT, 4NT or 5NT"), (Kind::Slam, "a slam")];
    let marks: Vec<String> = kinds
        .iter()
        .map(|&(kind, name)| {
            let [make, one, two, three] = LINES[kind as usize].0.map(|line| line.round());
            format!("against {name}, they make it with fewer than {make}, go down one from {make}, two from {one}, three from {two} and four or more from {three}")
        })
        .collect();
    let mut widths: Vec<String> = kinds.iter().map(|&(kind, name)| format!("{} for {name}", halves(LINES[kind as usize].1))).collect();
    let last = widths.pop().unwrap();
    let widths = format!("{} and {last}", widths.join(", "));
    let ([set, ..], spread) = LINES[Kind::MajorGame as usize];
    let (set, spread) = (set.round(), spread.round());
    Explanation::new(
        "Against their game: defence points",
        [
            format!(
                "Against the opponents' contract of game or more (four of a major, five of any suit, \
                 3NT and up, or a slam), the judgement counts defence points instead of their points: \
                 your suit high card points in their trump suit (at notrump, your high card points), \
                 plus {}partner's high card points, plus {}your quick tricks.  A quick trick is an ace \
                 outside their trumps, or a king outside them with its ace, and each card at the top of their \
                 trump suit with all the higher ones, as the ace, or the ace and king; at notrump, the \
                 top cards in a row of each suit.",
                times(PARTNER),
                times(QUICK)
            ),
            format!(
                "The more defence points, the more tricks they lose.  Most likely, {}.  Each \
                 mark is where they lose that many tricks as often as not, and the chance changes \
                 gradually across it: against four of a major, with {set} defence points you set \
                 them half the time, with {} one time in six, and with {} five times in six.  That \
                 spread is {widths}.",
                marks.join("; "),
                set - spread,
                set + spread
            ),
            "The marks come from the robots' own auctions in which the opponents bid game or more. \
             Since they chose to bid it, knowing their own hands, their contract makes more often than their \
             points alone would say: about three times in four."
                .to_string(),
            format!(
                "A double that nothing else describes, of their game or more, is for penalty.  It \
                 counts partner at the fewest high card points that the calls have shown, so that you \
                 double only when partner's weakest hand would still set them; where partner's calls \
                 have shown only long high card points, {LONG_POINTS} fewer than those.  Each hand's \
                 high card points are held to what the calls of the other three leave of the 40.  \
                 Doubled, their contract takes the same tricks, and the judgement doubles when that \
                 gains more IMPs than passing and than any bid.  Once somebody has redoubled, a \
                 double of their part-score is for penalty too, and is weighed by their points, as \
                 passing it is, with each hand dealt to partner."
            ),
            "A bid of ours over their game is weighed with each hand dealt to partner, with \
             that hand's high card points in the defence: when partner is weak their contract \
             makes more often and ours less, and when partner is strong the other way round.  \
             The bid counts the lesser of what it gains with the weaker half of those hands and \
             with the stronger, so that it has to be good either way."
                .to_string(),
        ],
    )
}
