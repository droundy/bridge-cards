//! Bidders that are bolder or more careful than the system, because they
//! count their hand for more or less than it is worth.
use super::{Convention, Forcing, Hand};
use crate::Bid;
use bridge_deck::{HandValuation, Suit};
use std::hash::{Hash, Hasher};
use std::sync::Arc;

/// How many points too many a bidder counts for its hand, or for a negative
/// number too few: apart for contracts in a suit and in notrump, since a
/// player may be bold in one and careful in the other.  With none it bids
/// the system as it is.
///
/// The numbers need not be whole.  The judgement (`compete`) adds them to
/// its count of our contracts as they are, so that the chances that it sees
/// move smoothly.  The entries of a table compare whole points, so for them
/// half a point is a whole one with half of all hands: the hand says which,
/// so the same bidder always counts a hand the same.
///
/// A bidder with an aggression reads everyone's bids as the system has them,
/// its own too: an opening that shows 13 points may be made with 12, and
/// partner is misled a little, as people are.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct Aggression {
    pub suits: f64,
    pub notrump: f64,
}

impl Aggression {
    /// The same number of points for suits and notrump.
    pub fn both(points: f64) -> Self {
        Aggression { suits: points, notrump: points }
    }

    /// What is added to the count of our contract in `strain`, in eighths of
    /// a point, as the judgement counts.
    pub(super) fn points(self, strain: Option<Suit>) -> f64 {
        let points = if strain.is_some() { self.suits } else { self.notrump };
        (8.0 * points).round() / 8.0
    }

    /// The points added to a hand to see whether it fits `bid`.  A pass says
    /// that the hand has too little for any bid, so it goes by the bolder
    /// count.
    fn points_for(self, bid: Bid) -> f64 {
        match bid {
            Bid::NT(_) => self.notrump,
            Bid::Pass => self.suits.max(self.notrump),
            _ => self.suits,
        }
    }

    /// Whether a high card count may be taken for one of `least` to `most`
    /// in `strain`, as it is or as this bidder counts it.
    pub(super) fn may_count(self, hcp: u8, strain: Option<Suit>, least: u8, most: u8) -> bool {
        let points = self.points(strain);
        let whole = if points > 0.0 { points.ceil() } else { points.floor() };
        (least..=most).contains(&hcp) || (least..=most).contains(&hcp.saturating_add_signed(whole as i8))
    }
}

/// How a bidder counts a hand, given its [`Aggression`].
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub(super) enum Count {
    /// By its aggression, for suits or notrump as the bid is.
    #[default]
    Own,
    /// The same, but for no more than the hand is worth.
    NoMore,
    /// By the bolder of its aggressions, whatever the bid.
    Bolder,
    /// For what it is worth.
    Worth,
}

/// `values` with `points` more in every count of the hand's points.  What
/// it holds in each suit stays as it is.
fn adding(mut values: HandValuation, points: i8) -> HandValuation {
    let most = HandValuation::MAX;
    values.hcp = values.hcp.saturating_add_signed(points).min(most.hcp);
    values.lhcp = values.lhcp.saturating_add_signed(points).min(most.lhcp);
    values.shcp2 = values.shcp2.saturating_add_signed(2 * points).min(most.shcp2);
    for suit in Suit::ALL {
        values.shcp_in[suit] = values.shcp_in[suit].saturating_add_signed(points).min(most.shcp_in[suit]);
    }
    values
}

impl Hand {
    /// The hand as a bidder of `aggression` counts it for `bid`.
    fn counted_for(&self, aggression: Aggression, bid: Bid) -> Hand {
        let points = match self.count {
            Count::Own => aggression.points_for(bid),
            Count::NoMore => aggression.points_for(bid).min(0.0),
            Count::Bolder => aggression.points_for(Bid::Pass),
            Count::Worth => 0.0,
        };
        if points == 0.0 {
            return *self;
        }
        let mut hasher = std::hash::DefaultHasher::new();
        self.cards.hash(&mut hasher);
        // From 0 up to 1, spread evenly over the hands.
        let spread = (hasher.finish() >> 11) as f64 / (1u64 << 53) as f64;
        Hand { values: adding(self.values, (points + spread).floor() as i8), ..*self }
    }
}

impl Convention {
    /// This system for a bidder who counts its hand by `aggression`.  Such
    /// bidders share what they find that bids mean, in the system's table.
    pub fn with_aggression(self: &Arc<Self>, aggression: Aggression) -> Convention {
        let mut table = (**self).clone();
        if let Convention::Ordered { counting, .. } = &mut table {
            let system = counting.take().map_or_else(|| self.clone(), |(_, system)| system);
            *counting = Some((aggression, system));
        }
        table
    }

    /// How this table's bidder counts its hand.
    pub(super) fn aggression(&self) -> Aggression {
        match self {
            Convention::Ordered { counting: Some((aggression, _)), .. } => *aggression,
            _ => Aggression::default(),
        }
    }

    /// The other counts by which this table's bidder looks for a bid after
    /// `history`, when it would pass by its own.  Over partner's forcing bid
    /// it may not: a hand that opened light for its suits, say, may then be
    /// too weak for any rebid in notrump as the bidder counts it for that.
    /// Elsewhere a bold bidder makes the bid that the hand is worth, such as
    /// a weak two with 10 points, which are too many for one counted as 11.
    pub(super) fn other_counts(&self, history: &[Bid]) -> &'static [Count] {
        let Aggression { suits, notrump } = self.aggression();
        let forced = || matches!(history, [partners @ .., Bid::Pass] if self.check_forcing(partners) >= Forcing::Forcing);
        if suits == 0.0 && notrump == 0.0 {
            &[]
        } else if forced() {
            &[Count::Bolder, Count::Worth]
        } else if suits.max(notrump) > 0.0 {
            &[Count::NoMore]
        } else {
            &[]
        }
    }

    /// `hand` as this table's bidder counts it for `bid`.
    pub(super) fn counting(&self, hand: &Hand, bid: Bid) -> Hand {
        hand.counted_for(self.aggression(), bid)
    }
}

#[cfg(test)]
mod tests {
    use super::super::{holes, BiddingSystem};
    use super::*;

    /// However a bidder counts its hand, it does not pass partner's forcing
    /// bid for want of a bid (see `sayc_has_no_holes`).
    #[test]
    fn nobody_passes_a_forcing_bid() {
        for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
            for (suits, notrump) in [(-1.0, -1.0), (0.5, 0.5), (1.0, 1.0), (1.0, -1.0), (-1.0, 1.0)] {
                let table = system.table().with_aggression(Aggression { suits, notrump });
                let holes = holes(&table.into(), 100);
                let passes: Vec<&String> = holes.iter().filter(|h| h.contains("passes a forcing bid")).collect();
                assert!(passes.is_empty(), "{system:?} {suits}/{notrump}: {passes:#?}");
            }
        }
    }
}
