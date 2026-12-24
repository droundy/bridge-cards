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

    /// The aggression to the nearest eighths of a point, in which the
    /// judgement counts.
    pub(super) fn in_eighths(self) -> Self {
        let round = |points: f64| (8.0 * points).round() / 8.0;
        Aggression { suits: round(self.suits), notrump: round(self.notrump) }
    }

    /// What is added to the count of our contract in `strain`.
    pub(super) fn points(self, strain: Option<Suit>) -> f64 {
        if strain.is_some() { self.suits } else { self.notrump }
    }

    /// Whether a high card count may be taken for one of `least` to `most`
    /// in `strain`, as it is or as this bidder counts it.
    pub(super) fn may_count(self, hcp: u8, strain: Option<Suit>, least: u8, most: u8) -> bool {
        let points = self.points(strain);
        let whole = if points > 0.0 { points.ceil() } else { points.floor() };
        (least..=most).contains(&hcp) || (least..=most).contains(&hcp.saturating_add_signed(whole as i8))
    }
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
    /// The whole points that `aggression` adds to this hand, for a bid in a
    /// suit and in notrump.
    fn whole_points(&self, aggression: Aggression) -> (i8, i8) {
        if aggression == Aggression::default() {
            return (0, 0);
        }
        let mut hasher = std::hash::DefaultHasher::new();
        self.cards.hash(&mut hasher);
        // From 0 up to 1, spread evenly over the hands.
        let spread = (hasher.finish() >> 11) as f64 / (1u64 << 53) as f64;
        let whole = |points: f64| (points + spread).floor() as i8;
        (whole(aggression.suits), whole(aggression.notrump))
    }

    /// This hand counted by `aggression` whatever the table's bidder has.
    pub(super) fn counted_by(&self, aggression: Aggression) -> Hand {
        Hand { counted_by: Some(aggression), ..*self }
    }
}

impl Convention {
    /// This system for a bidder who counts its hand by `aggression`.  Such
    /// bidders share what they find that bids mean, in the system's table.
    pub fn with_aggression(self: &Arc<Self>, aggression: Aggression) -> Convention {
        let mut table = (**self).clone();
        if let Convention::Ordered { counting, .. } = &mut table {
            *counting = Some((aggression, self.clone()));
        }
        table
    }

    /// The system that this table's bidder reads everyone's bids by, if it
    /// is not this table itself.
    pub(super) fn system(&self) -> Option<&Arc<Convention>> {
        match self {
            Convention::Ordered { counting: Some((_, system)), .. } => Some(system),
            _ => None,
        }
    }

    /// This table on a board where `vulnerable` says who is vulnerable,
    /// which its judgement scores contracts by.  It finds what bids mean
    /// afresh, since the judgement's calls mean other hands at another
    /// vulnerability.
    pub(super) fn at(self: &Arc<Self>, vulnerable: crate::Vulnerable) -> Convention {
        let mut table = (**self).clone();
        if let Convention::Ordered { vulnerable: v, .. } = &mut table {
            *v = Some((vulnerable, self.clone()));
        }
        table
    }

    /// Who is vulnerable on the board that this table bids.
    pub(super) fn vulnerable(&self) -> crate::Vulnerable {
        match self {
            Convention::Ordered { vulnerable: Some((vulnerable, _)), .. } => *vulnerable,
            _ => crate::Vulnerable::default(),
        }
    }

    /// This table with nobody vulnerable.
    pub(super) fn nobody_vulnerable(&self) -> &Convention {
        match self {
            Convention::Ordered { vulnerable: Some((_, table)), .. } => table,
            _ => self,
        }
    }

    /// How this table's bidder counts its hand.
    pub(super) fn aggression(&self) -> Aggression {
        match self {
            Convention::Ordered { counting: Some((aggression, _)), .. } => *aggression,
            _ => Aggression::default(),
        }
    }

    /// `hand` counted in the other ways in which this table's bidder looks
    /// for a bid after `history`, when it would pass by its own.  Over
    /// partner's forcing bid it may not: a hand that opened light for its
    /// suits, say, may then be too weak for any rebid in notrump as the
    /// bidder counts it for that, so it goes by the bolder of its counts, and
    /// then by what the hand is worth.  Elsewhere a bold bidder makes the bid
    /// that the hand is worth, such as a weak two with 10 points, which are
    /// too many for one counted as 11.  This is for the entries of the table:
    /// the judgement always counts by the aggression itself.
    pub(super) fn other_counts(&self, history: &[Bid], hand: &Hand) -> Vec<Hand> {
        let own = self.aggression();
        if hand.whole_points(own) == (0, 0) {
            return Vec::new();
        }
        let forced = matches!(history, [partners @ .., Bid::Pass] if self.check_forcing(partners) >= Forcing::Forcing);
        let others = if forced {
            vec![Aggression::both(own.suits.max(own.notrump)), Aggression::default()]
        } else {
            vec![Aggression { suits: own.suits.min(0.0), notrump: own.notrump.min(0.0) }]
        };
        // A count that comes to the same whole points finds the same bid.
        others.into_iter().filter(|&other| hand.whole_points(other) != hand.whole_points(own)).map(|other| hand.counted_by(other)).collect()
    }

    /// `hand` as this table's bidder counts it for `bid`.  A pass says that
    /// the hand has too little for any bid, so it goes by the bolder count.
    pub(super) fn counting(&self, hand: &Hand, bid: Bid) -> Hand {
        let (suits, notrump) = hand.whole_points(hand.counted_by.unwrap_or(self.aggression()));
        let points = match bid {
            Bid::NT(_) => notrump,
            Bid::Pass => suits.max(notrump),
            _ => suits,
        };
        Hand { values: adding(hand.values, points), ..*hand }
    }
}

#[cfg(test)]
mod tests {
    use super::super::{datagen, holes, BiddingSystem};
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

    /// A bidder with no aggression bids as the system's own table does, on
    /// the tournament's boards, so that a persona's runs show nothing but
    /// its aggression and its card play.
    #[test]
    fn no_aggression_bids_the_system() {
        let table = BiddingSystem::Sayc.table();
        let without = table.with_aggression(Aggression::default());
        let seeds = include_str!("../../../tournament/boards-v1.txt").lines().filter_map(|line| line.trim().parse().ok());
        for seed in seeds {
            let (hands, dealer) = datagen::deal(seed);
            assert_eq!(datagen::table_auction(table, hands, dealer), datagen::table_auction(&without, hands, dealer), "seed {seed}");
        }
    }
}
