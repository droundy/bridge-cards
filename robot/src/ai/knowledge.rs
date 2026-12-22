//! What one seat knows during the auction ([`Knowledge`]): its own hand,
//! and what the calls so far show of the other three; who of the four might
//! declare ([`Declarer`]); and what a contract scores ([`score`], [`imps`]).
//! The points formula ([`super::points_formula`]) and the competitive
//! judgement ([`super::compete`]) count from these, and the formula's own
//! tests fit and score it on the double-dummy data that `bid-data` writes
//! ([`super::datagen`]).

#[cfg(test)]
use super::opening_lead::Unseen;
use super::Convention;
use crate::{Bid, Seat};
use bridge_deck::{Cards, HandValuation, Suit};
#[cfg(test)]
use rand::Rng;

/// What a seat knows when it is about to call: its hand, and what the calls
/// so far show of the other three hands, by its system's table.
#[derive(Clone, Debug)]
pub struct Knowledge {
    /// The seat's own hand.
    pub hand: Cards,
    /// The least and the most that the calls so far show of partner's hand,
    /// of the opponent on the left's and of the opponent on the right's.
    pub partner: (HandValuation, HandValuation),
    pub left: (HandValuation, HandValuation),
    pub right: (HandValuation, HandValuation),
}

impl Knowledge {
    /// What `seat`, with `hand`, knows after the calls `history` from
    /// `dealer`, by what `table` says that they show.
    pub fn new(table: &Convention, dealer: Seat, history: &[Bid], seat: Seat, hand: Cards) -> Knowledge {
        let shown = |who: Seat| {
            let first = (who as usize + 4 - dealer as usize) % 4;
            table.shown_bounds(history, (history.len() + 4 - first) % 4)
        };
        Knowledge { hand, partner: shown(seat + 2), left: shown(seat + 1), right: shown(seat + 3) }
    }

    /// The seat's `hand`, and partner's hand counted exactly (`partner`'s
    /// values as both bounds), as the points formula is fitted and its sheet
    /// printed; nothing of the opponents.
    pub fn exact(hand: Cards, partner: Cards) -> Knowledge {
        let partner = partner.values();
        Knowledge { hand, partner: (partner, partner), left: (HandValuation::MIN, HandValuation::MAX), right: (HandValuation::MIN, HandValuation::MAX) }
    }

    /// The declaring side's trumps in `strain` (`None` at notrump) when
    /// `declarer` declares: the seat's and the fewest that partner has shown,
    /// or the rest of the thirteen when the opponents declare.
    pub fn trumps(&self, strain: Option<Suit>, declarer: Declarer) -> Option<usize> {
        strain.map(|trumps| {
            let ours = self.hand.in_suit(trumps).len() + usize::from(self.partner.0.length[trumps]);
            if declarer.ours() { ours } else { 13usize.saturating_sub(ours) }
        })
    }

    /// `count` deals of the three hands that the seat cannot see, at random,
    /// each fitting what the calls so far have shown of it, as the four
    /// hands from the seat: its own, the one on its left, partner's and the
    /// one on its right.  When many tries give no deal that fits, one that
    /// does not is taken, as for the opening lead.
    #[cfg(test)]
    pub fn deals(&self, rng: &mut impl Rng, count: usize) -> Vec<[Cards; 4]> {
        Unseen::within(self.hand, [self.left, self.partner, self.right]).ensemble(rng, self.hand, count, None)
    }
}

/// Who declares a contract, from the seat that asks.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Declarer {
    Me,
    Partner,
    Left,
    Right,
}

impl Declarer {
    /// All four, in order.
    pub const ALL: [Declarer; 4] = [Declarer::Me, Declarer::Partner, Declarer::Left, Declarer::Right];

    /// The declarer's seat when `seat` asks.
    pub fn seat(self, seat: Seat) -> Seat {
        match self {
            Declarer::Me => seat,
            Declarer::Partner => seat + 2,
            Declarer::Left => seat + 1,
            Declarer::Right => seat + 3,
        }
    }

    /// Whether the asking seat's side declares.
    pub fn ours(self) -> bool {
        matches!(self, Declarer::Me | Declarer::Partner)
    }
}

/// The score of the declaring side of a contract of `level` in `strain`,
/// `doubled` or not, that takes `tricks` tricks, when the declaring side is
/// `vulnerable` or not.
pub fn score(vulnerable: bool, level: usize, strain: Option<Suit>, doubled: bool, tricks: usize) -> i32 {
    score_times(vulnerable, level, strain, if doubled { 2 } else { 1 }, tricks)
}

/// [`score`] for a contract that counts `times` over: 1, 2 when doubled or 4
/// when redoubled.  This is the one scorer of contracts: the table's results,
/// the comparison after a hand, the points formula and the robots'
/// judgement all score with it.
pub fn score_times(vulnerable: bool, level: usize, strain: Option<Suit>, times: i32, tricks: usize) -> i32 {
    let doubled = times > 1;
    let need = level + 6;
    if tricks < need {
        let down = (need - tricks) as i32;
        return if !doubled {
            -(if vulnerable { 100 } else { 50 }) * down
        } else if vulnerable {
            // 200 for the first, then 300 each.
            -(200 + 300 * (down - 1)) * times / 2
        } else {
            // 100 for the first, 200 each for the next two, then 300 each.
            -(100 + 200 * (down - 1).min(2) + 300 * (down - 3).max(0)) * times / 2
        };
    }
    let per = match strain {
        None | Some(Suit::Hearts | Suit::Spades) => 30,
        Some(_) => 20,
    };
    let contracted = times * (per * level as i32 + if strain.is_none() { 10 } else { 0 });
    let over = (tricks - need) as i32
        * if doubled {
            (if vulnerable { 100 } else { 50 }) * times
        } else {
            per
        };
    let bonus = match (contracted >= 100, vulnerable) {
        (true, true) => 500,
        (true, false) => 300,
        (false, _) => 50,
    };
    let slam = match (level, vulnerable) {
        (6, false) => 500,
        (6, true) => 750,
        (7, false) => 1000,
        (7, true) => 1500,
        _ => 0,
    };
    contracted + over + bonus + slam + if doubled { 25 * times } else { 0 }
}

/// International match points for a difference of `points`.
pub fn imps(points: i32) -> i32 {
    const STEPS: [i32; 24] =
        [20, 50, 90, 130, 170, 220, 270, 320, 370, 430, 500, 600, 750, 900, 1100, 1300, 1500, 1750, 2000, 2250, 2500, 3000, 3500, 4000];
    let n = STEPS.partition_point(|&s| s <= points.abs()) as i32;
    n * points.signum()
}

#[cfg(test)]
mod tests;
