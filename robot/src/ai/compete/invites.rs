//! Invitations: a raise of partner's contract below game.
//!
//! Passing partner's contract, not doubled, was open, so raising it short of game asks
//! partner to go on (unless partner's bid was the judgement's own, whose
//! raises are weighed by the IMPs they gain): partner bids game with a hand
//! whose own count in that strain ([`own_count`]: at a suit its suit high
//! card points there, unrounded, and at notrump its high-card points) is at
//! least the median of the hands that partner's calls have shown, and
//! otherwise passes.  Nothing about the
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
    /// What partner does with the invitation, as a player can follow it.
    pub(crate) fn asks(&self) -> String {
        let count = if self.strain.is_some() { "high card points and short suits" } else { "high card points" };
        format!(
            "Partner goes on to game with a count of at least {} ({count}), the middle of what partner might hold; with less, partner passes.",
            crate::ai::points_formula::in_eighths(self.threshold)
        )
    }

    /// Whether partner goes on to game with `hand`, which it counts by
    /// `aggression`.
    pub(super) fn accepts(&self, hand: &HandValuation, aggression: crate::ai::Aggression) -> bool {
        own_count(hand, self.strain) + aggression.points(self.strain) >= self.threshold
    }
}

/// The game in the strain of `contract`, if `contract` is below it.
fn game_after(contract: Bid) -> Option<Bid> {
    let game = game_in(trump(contract));
    (contract.level()? < game.level()?).then_some(game)
}

impl Situation {
    /// Whether a raise here can invite: the seat competes, the contract that
    /// passing leaves is partner's and not doubled, and the seat may pass it.
    fn may_invite(&self) -> bool {
        matches!(self.kind, Kind::Compete) && self.ours && self.passable && !self.doubled
    }

    /// The invitation that a raise makes here: where the seat
    /// [`may_invite`](Situation::may_invite) and the contract is below game.
    pub(crate) fn invitation(&self) -> Option<Invitation> {
        *self.invitation.get_or_init(|| self.find_invitation())
    }

    fn find_invitation(&self) -> Option<Invitation> {
        if !self.may_invite() {
            return None;
        }
        let game = game_after(self.standing)?;
        let strain = trump(self.standing);
        let mut own: Vec<f64> = self.as_read().public().partners.iter().map(|p| own_count(p, strain)).collect();
        own.sort_by(f64::total_cmp);
        let threshold = *own.get(own.len() / 2)?;
        Some(Invitation { strain, threshold, game })
    }

    /// The invitation that bidding `call` makes here, if it invites.
    pub(crate) fn invitation_by(&self, call: Bid) -> Option<Invitation> {
        self.invites(call).then(|| self.invitation()).flatten()
    }

    /// Whether bidding `call` here invites partner to game.
    pub(crate) fn invites(&self, call: Bid) -> bool {
        self.may_invite() && call.is_contract() && trump(call) == trump(self.standing) && game_after(call).is_some()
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
