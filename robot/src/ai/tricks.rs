//! What one seat knows during the auction ([`Knowledge`]): its own hand,
//! and what the calls so far show of the other three; who of the four might
//! declare ([`Declarer`]); and what a contract scores ([`score`], [`imps`]).
//! The points formula ([`super::points_formula`]) and the competitive
//! judgement ([`super::compete`]) count from these, and the formula's own
//! tests fit and score it on the double-dummy data that `bid-data` writes
//! ([`super::datagen`]).

use super::opening_lead::Unseen;
use super::Convention;
use crate::{Bid, Seat};
use bridge_deck::{Cards, HandValuation, Suit};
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
    /// Who opened: 0 the seat, 1 its partner, 2 an opponent, 3 nobody yet.
    pub opener: u8,
    /// How many seats after the dealer the seat sits.
    pub position: u8,
    /// How many calls other than passes the seat and its partner have made,
    /// at most 3 each.
    pub calls: (u8, u8),
}

impl Knowledge {
    /// What `seat`, with `hand`, knows after the calls `history` from
    /// `dealer`, by what `table` says that they show.
    pub fn new(table: &Convention, dealer: Seat, history: &[Bid], seat: Seat, hand: Cards) -> Knowledge {
        let shown = |who: Seat| {
            let first = (who as usize + 4 - dealer as usize) % 4;
            table.shown_bounds(history, (history.len() + 4 - first) % 4)
        };
        let calls_by = |who: Seat| {
            history.iter().enumerate().filter(|&(i, &b)| dealer + i == who && b != Bid::Pass).count().min(3) as u8
        };
        let opener = match history.iter().position(|&b| b != Bid::Pass) {
            None => 3,
            Some(i) if dealer + i == seat => 0,
            Some(i) if dealer + i == seat + 2 => 1,
            Some(_) => 2,
        };
        Knowledge {
            hand,
            partner: shown(seat + 2),
            left: shown(seat + 1),
            right: shown(seat + 3),
            opener,
            position: ((seat as usize + 4 - dealer as usize) % 4) as u8,
            calls: (calls_by(seat), calls_by(seat + 2)),
        }
    }

    /// The least and the most points that `shown` bounds a hand to, whichever
    /// count the bounds are in: a table bounds an opening by `lhcp`, a raise
    /// by `shcp` and most else by `hcp`, and a player counts them all as
    /// points.  The least is the largest of the three least, and the most the
    /// smallest of the three most, but not below the least.
    pub fn points(shown: &(HandValuation, HandValuation)) -> (u8, u8) {
        let (least, most) = shown;
        let least = least.hcp.max(least.lhcp).max(least.shcp);
        (least, most.hcp.min(most.lhcp).min(most.shcp).max(least))
    }

    /// What [`Shape::Exact`] is told: the seat's `hand`, and partner's hand
    /// counted exactly (`partner`'s values as both bounds), of which it reads
    /// only the points and the length in trumps; nothing of the opponents.
    pub fn exact(hand: Cards, partner: Cards) -> Knowledge {
        let partner = partner.values();
        Knowledge {
            hand,
            partner: (partner, partner),
            left: (HandValuation::MIN, HandValuation::MAX),
            right: (HandValuation::MIN, HandValuation::MAX),
            opener: 3,
            position: 0,
            calls: (0, 0),
        }
    }

    /// `count` deals of the three hands that the seat cannot see, at random,
    /// each fitting what the calls so far have shown of it, as the four
    /// hands from the seat: its own, the one on its left, partner's and the
    /// one on its right.  When many tries give no deal that fits, one that
    /// does not is taken, as for the opening lead.
    pub fn deals(&self, rng: &mut impl Rng, count: usize) -> Vec<[Cards; 4]> {
        Unseen::within(self.hand, [self.left, self.partner, self.right]).ensemble(rng, self.hand, count, None)
    }

    /// Whether the three hands of `deal` that the seat cannot see, as
    /// [`Knowledge::deals`] gives them, fit what the calls have shown.
    pub fn fits(&self, deal: &[Cards; 4]) -> bool {
        [self.left, self.partner, self.right].iter().zip(&deal[1..]).all(|((min, max), hand)| {
            let values = hand.values();
            !min.exceeds(values) && !values.exceeds(*max)
        })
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

/// The score of the declaring side, not vulnerable, of a contract of `level`
/// in `strain`, `doubled` or not, that takes `tricks` tricks.
pub fn score(level: usize, strain: Option<Suit>, doubled: bool, tricks: usize) -> i32 {
    let need = level + 6;
    if tricks < need {
        let down = (need - tricks) as i32;
        return if doubled { -(100 + 200 * (down - 1).min(2) + 300 * (down - 3).max(0)) } else { -50 * down };
    }
    let per = match strain {
        None | Some(Suit::Hearts | Suit::Spades) => 30,
        Some(_) => 20,
    };
    let factor = if doubled { 2 } else { 1 };
    let contracted = factor * (per * level as i32 + if strain.is_none() { 10 } else { 0 });
    let over = (tricks - need) as i32 * if doubled { 100 } else { per };
    let bonus = if contracted >= 100 { 300 } else { 50 };
    let slam = match level {
        6 => 500,
        7 => 1000,
        _ => 0,
    };
    contracted + over + bonus + slam + if doubled { 50 } else { 0 }
}

/// International match points for a difference of `points`.
pub fn imps(points: i32) -> i32 {
    const STEPS: [i32; 24] =
        [20, 50, 90, 130, 170, 220, 270, 320, 370, 430, 500, 600, 750, 900, 1100, 1300, 1500, 1750, 2000, 2250, 2500, 3000, 3500, 4000];
    let n = STEPS.iter().filter(|&&s| points.abs() >= s).count() as i32;
    n * points.signum()
}

#[cfg(test)]
mod tests;
