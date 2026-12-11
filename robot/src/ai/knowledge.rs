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
    /// The most that the calls have shown of partner's hand, which stays when
    /// a hand is dealt for partner ([`Knowledge::dealt`]).
    pub partner_shows: HandValuation,
}

impl Knowledge {
    /// What `seat`, with `hand`, knows after the calls `history` from
    /// `dealer`, by what `table` says that they show.
    pub fn new(table: &Convention, dealer: Seat, history: &[Bid], seat: Seat, hand: Cards) -> Knowledge {
        let shown = |who: Seat| {
            let first = (who as usize + 4 - dealer as usize) % 4;
            table.shown_bounds(history, (history.len() + 4 - first) % 4)
        };
        let partner = shown(seat + 2);
        Knowledge { hand, partner, left: shown(seat + 1), right: shown(seat + 3), partner_shows: partner.1 }
    }

    /// The seat's `hand`, and partner's hand counted exactly (`partner`'s
    /// values as both bounds), as the points formula is fitted and its sheet
    /// printed; nothing of the opponents.
    pub fn exact(hand: Cards, partner: Cards) -> Knowledge {
        let partner = partner.values();
        Knowledge { hand, partner: (partner, partner), left: (HandValuation::MIN, HandValuation::MAX), right: (HandValuation::MIN, HandValuation::MAX), partner_shows: HandValuation::MAX }
    }

    /// [`Knowledge::exact`] of a hand dealt or found for partner, with what
    /// the calls have shown of partner kept.
    pub fn dealt(&self, partner: Cards) -> Knowledge {
        Knowledge { partner_shows: self.partner_shows, ..Knowledge::exact(self.hand, partner) }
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

/// The score of the declaring side, not vulnerable, of a contract of `level`
/// in `strain`, `doubled` or not, that takes `tricks` tricks.
pub fn score(level: usize, strain: Option<Suit>, doubled: bool, tricks: usize) -> i32 {
    score_times(level, strain, if doubled { 2 } else { 1 }, tricks)
}

/// [`score`] for a contract that counts `times` over: 1, 2 when doubled or 4
/// when redoubled.
pub fn score_times(level: usize, strain: Option<Suit>, times: i32, tricks: usize) -> i32 {
    let doubled = times > 1;
    let need = level + 6;
    if tricks < need {
        let down = (need - tricks) as i32;
        return if doubled { -(100 + 200 * (down - 1).min(2) + 300 * (down - 3).max(0)) * times / 2 } else { -50 * down };
    }
    let per = match strain {
        None | Some(Suit::Hearts | Suit::Spades) => 30,
        Some(_) => 20,
    };
    let contracted = times * (per * level as i32 + if strain.is_none() { 10 } else { 0 });
    let over = (tricks - need) as i32 * if doubled { 50 * times } else { per };
    let bonus = if contracted >= 100 { 300 } else { 50 };
    let slam = match level {
        6 => 500,
        7 => 1000,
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
