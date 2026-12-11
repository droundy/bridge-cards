//! Invitations: a raise of partner's contract below game.
//!
//! Passing partner's contract, not doubled, was open, so raising it short of game asks
//! partner to go on (unless partner's bid was the judgement's own, whose
//! raises are weighed by the IMPs they gain): partner bids game with a hand
//! whose own count in that strain ([`own_count`]: its high-card points, and
//! at a suit its short suits) is at least the median of the hands that
//! partner's calls have shown, and otherwise passes.  Nothing about the
//! hands that make the raise is needed, so a player can do the same at the
//! table.  The judgement weighs such a raise, for each of partner's hands,
//! as the contract that partner would leave.  No other bid invites: a jump
//! into a new strain is as likely meant to keep the opponents out.

use super::*;
use crate::ai::points_formula::own_count;

/// What an invitation in a situation asks of partner.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Invitation {
    /// The suit raised, or notrump.
    pub(crate) strain: Option<Suit>,
    /// Partner goes on with a hand whose [`own_count`] in `strain` is at
    /// least this: whole and half points often tie with the middle hand, and
    /// leaving the ties out would leave far more than half behind.
    pub(crate) threshold: f64,
    /// The game that partner goes on to.
    pub(crate) game: Bid,
}

impl Invitation {
    /// Whether partner goes on to game with `hand`.
    pub(super) fn accepts(&self, hand: &HandValuation) -> bool {
        own_count(hand, self.strain) >= self.threshold
    }
}

/// The game in the strain of `contract`, if `contract` is below it.
fn game_after(contract: Bid) -> Option<Bid> {
    let strain = trump(contract);
    let level = game_tricks(strain) - 6;
    (contract.level()? < level).then_some(match strain {
        Some(suit) => Bid::Suit(level, suit),
        None => Bid::NT(level),
    })
}

impl Situation {
    /// The invitation that a raise makes here: where the contract that
    /// passing leaves is partner's, below game, and the seat may pass it.
    pub(super) fn invitation(&self) -> Option<Invitation> {
        if !(matches!(self.kind, Kind::Compete { .. }) && self.ours && self.passable && !self.doubled) {
            return None;
        }
        let game = game_after(self.standing)?;
        let strain = trump(self.standing);
        let mut own: Vec<f64> = self.public().partners.iter().map(|p| own_count(p, strain)).collect();
        own.sort_by(f64::total_cmp);
        let threshold = *own.get(own.len() / 2)?;
        Some(Invitation { strain, threshold, game })
    }

    /// Whether bidding `call` here invites partner to game.
    pub(crate) fn invites(&self, call: Bid) -> bool {
        self.ours && self.passable && !self.doubled && matches!(self.kind, Kind::Compete { .. }) && call.is_contract() && trump(call) == trump(self.standing) && game_after(call).is_some()
    }

    /// In response to partner's judged bid, the invitation that it made, if
    /// it was one.
    pub(crate) fn invited(&self) -> Option<Invitation> {
        let Kind::Respond { bidder } = &self.kind else { return None };
        if !bidder.invites(self.standing) {
            return None;
        }
        bidder.invitation()
    }
}
