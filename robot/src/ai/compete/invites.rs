//! Invitations: a raise of partner's contract below game, or of partner's
//! notrump to 4NT.
//!
//! Passing partner's contract, not doubled, was open, so raising it short of game asks
//! partner to go on (unless partner's bid was the judgement's own, whose
//! raises are weighed by the IMPs they gain), and so does raising partner's
//! notrump to 4NT, which asks partner to go on to 6NT, as the booklet has
//! it: partner bids game (or 6NT) with a hand
//! whose own count in that strain ([`own_count`]: at a suit its suit high
//! card points there, unrounded, and at notrump its high-card points) is at
//! least the median of the hands that partner's calls have shown, and
//! otherwise passes.  Nothing about the
//! hands that make the raise is needed, so a player can do the same at the
//! table.  The judgement weighs such a raise, for each of partner's hands,
//! as the contract that partner would leave.  No other bid invites: a jump
//! into a new strain is as likely meant to keep the opponents out, and a
//! raise of partner's preempt is to play.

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
    /// The game that partner goes on to, or after 4NT, 6NT.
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

/// The contract that raising partner's `standing` to `call` invites partner
/// to bid: the game, from below it, or 6NT from 4NT.
fn invited_by(standing: Bid, call: Bid) -> Option<Bid> {
    if !call.is_contract() || call <= standing || trump(call) != trump(standing) {
        return None;
    }
    goes_on_to(call)
}

/// The contract that partner may go on to after our `call`: the game, from
/// below it, or 6NT from 4NT.  Partner answers only these of the
/// judgement's bids ([`super::responding`]), and only these raises invite.
pub(super) fn goes_on_to(call: Bid) -> Option<Bid> {
    match call {
        QUANTITATIVE => Some(Bid::NT(6)),
        _ => game_after(call),
    }
}

/// The raise of partner's notrump that invites 6NT.
const QUANTITATIVE: Bid = Bid::NT(4);

/// Whether raising partner's `standing`, which the seat may pass, to `call`
/// may invite ([`invited_by`]), as [`Situation::new`] needs to know before
/// there is a situation: a raise below game, or to 4NT.
pub(super) fn may_raise_to(standing: Bid, call: Bid) -> bool {
    invited_by(standing, call).is_some()
}

impl Situation {
    /// Whether a raise here can invite: the seat competes, the contract that
    /// passing leaves is partner's and not doubled, and the seat may pass
    /// it, and it is not a preempt, whose raise is to play, as the SAYC
    /// booklet has it.
    fn may_invite(&self) -> bool {
        matches!(self.kind, Kind::Compete) && self.ours && self.passable && !self.doubled && !self.preempt
    }

    /// What partner makes of a raise here, where the seat
    /// [`may_invite`](Situation::may_invite) and some raise invites, with the
    /// game of the cheapest raise.
    fn invitation(&self) -> Option<Invitation> {
        *self.invitation.get_or_init(|| self.find_invitation())
    }

    fn find_invitation(&self) -> Option<Invitation> {
        if !self.may_invite() {
            return None;
        }
        let game = game_after(self.standing).or_else(|| invited_by(self.standing, QUANTITATIVE))?;
        let strain = trump(self.standing);
        let mut own: Vec<f64> = self.as_read().public().partners.iter().map(|p| own_count(p, strain)).collect();
        own.sort_by(f64::total_cmp);
        let threshold = *own.get(own.len() / 2)?;
        Some(Invitation { strain, threshold, game })
    }

    /// The invitation that bidding `call` makes here, if it invites.
    pub(crate) fn invitation_by(&self, call: Bid) -> Option<Invitation> {
        let game = invited_by(self.standing, call)?;
        self.invitation().map(|i| Invitation { game, ..i })
    }

    /// Whether bidding `call` here invites partner to game, or to 6NT.
    pub(crate) fn invites(&self, call: Bid) -> bool {
        self.invitation_by(call).is_some()
    }

    /// In response to partner's judged bid, the invitation that it made, if
    /// it was one.
    pub(crate) fn invited(&self) -> Option<Invitation> {
        let Kind::Respond { bidder } = &self.kind else { return None };
        bidder.invitation_by(self.standing)
    }
}
