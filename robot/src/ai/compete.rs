//! Competitive judgement: when the opponents have bid and the table of
//! conventions has nothing to say, the robot weighs passing against each
//! natural bid up to game, by the chances of the points formula
//! ([`super::points_formula`]) averaged over the hands that partner may hold
//! (the second stage of the model of tricks, [`Knowledge::deals`]).
//!
//! Partner's hands are dealt to fit what the calls have shown and kept when
//! they come closest to being bid as the auction was by the robot's own
//! table.  For each, the seat's hand and partner's give the whole count of
//! the points formula, in real play, and the chances of making the
//! opponents' contract and each of ours are the means over those hands.  The
//! expected score of passing is less that of the opponents' contract, and of
//! a bid that of our contract, each as if it were the last contract, not
//! doubled, and taking its tricks exactly, one fewer or two fewer; the robot
//! makes whichever is best.  Partner's further calls, the opponents' and
//! doubles are left out, as are notrump and slams.

use super::ensemble::{closest, Replay, OVERSAMPLE};
use super::points_formula::{chance_of_making, game_tricks, Counting, Play};
use super::tricks::{score, Declarer, Knowledge};
use super::{legal_bids, Convention};
use crate::{Bid, Seat};
use bridge_deck::{Cards, Suit};
use rand::rngs::StdRng;
use rand::SeedableRng;
use std::hash::{Hash, Hasher};

/// How many of partner's hands the judgement weighs.
const DEALT: usize = 200;

/// A call weighed: the call, the contract it leaves (and whether it is
/// ours), the chance that the contract makes, and our side's expected score.
#[derive(Clone, Debug)]
pub(crate) struct Weighed {
    pub(crate) call: Bid,
    #[cfg_attr(not(test), expect(dead_code, reason = "kept to explain the judgement, which only the tests read so far"))]
    pub(crate) contract: Bid,
    #[cfg_attr(not(test), expect(dead_code, reason = "kept to explain the judgement, which only the tests read so far"))]
    pub(crate) ours: bool,
    #[cfg_attr(not(test), expect(dead_code, reason = "kept to explain the judgement, which only the tests read so far"))]
    pub(crate) chance: f64,
    pub(crate) score: f64,
}

/// What the judgement chose, and every call it weighed, passing first.
#[derive(Clone, Debug)]
pub(crate) struct Judgement {
    pub(crate) choice: Bid,
    #[cfg_attr(not(test), expect(dead_code, reason = "kept to explain the judgement, which only the tests read so far"))]
    pub(crate) weighed: Vec<Weighed>,
}

impl Convention {
    /// The competitive judgement of the seat holding `hand` after `history`,
    /// when the last contract was the opponents' and nobody has doubled it,
    /// and it is no higher than game; or `None`.  Our bids are in suits where
    /// the seat has six cards or more, or where it and partner are known to
    /// have eight.
    pub(crate) fn judge(&self, history: &[Bid], hand: Cards) -> Option<Judgement> {
        let n = history.len();
        let last = history.iter().rposition(|b| b.is_contract())?;
        if (n - last).is_multiple_of(2) || history[last + 1..].iter().any(|&b| b != Bid::Pass) {
            return None;
        }
        let theirs = history[last];
        let strain = |bid: Bid| match bid {
            Bid::Suit(_, suit) => Some(suit),
            _ => None,
        };
        if theirs.level()? + 6 > game_tricks(strain(theirs)) {
            return None;
        }
        // The seat is South, and the dealer whoever's call came first.
        let seat = Seat::South;
        let dealer = seat + (4 - n % 4) % 4;
        let knowledge = Knowledge::new(self, dealer, history, seat, hand);
        let mut hasher = std::hash::DefaultHasher::new();
        format!("{hand:?} {history:?}").hash(&mut hasher);
        let mut rng = StdRng::seed_from_u64(hasher.finish());
        let calls = [1, 2, 3].map(|k| (0..n).filter(|&i| dealer + i == seat + k).collect::<Vec<_>>());
        let replay = Replay::new(self, history, &calls, [Cards::EMPTY; 3]);
        let deals = closest(knowledge.deals(&mut rng, DEALT * OVERSAMPLE), DEALT, |d| replay.calls_missed(&[d[1], d[2], d[3]]));
        let partners: Vec<Knowledge> = deals.iter().map(|d| Knowledge::exact(hand, d[2])).collect();
        // The chance that `declarer`'s side takes `tricks` in `strain`: 1
        // below the one level, where the formula does not go.
        let chance = |strain: Option<Suit>, declarer: Declarer, tricks: usize| {
            if tricks < 7 {
                return 1.0;
            }
            let sum: f64 = partners.iter().map(|p| chance_of_making(Counting::Whole, Play::Real, p, strain, declarer, tricks).unwrap_or(0.0)).sum();
            sum / partners.len() as f64
        };
        // A contract's chance of making and its declaring side's expected score.
        let expected = |contract: Bid, declarer: Declarer| {
            let (level, strain) = (contract.level().unwrap(), strain(contract));
            let need = level + 6;
            let (made, short) = (chance(strain, declarer, need), chance(strain, declarer, need - 1));
            let at = |tricks| f64::from(score(level, strain, false, tricks));
            (made, made * at(need) + (short - made) * at(need - 1) + (1.0 - short) * at(need - 2))
        };
        let (chance_theirs, score_theirs) = expected(theirs, Declarer::Left);
        let mut weighed = vec![Weighed { call: Bid::Pass, contract: theirs, ours: false, chance: chance_theirs, score: -score_theirs }];
        for bid in legal_bids(history) {
            let Bid::Suit(level, suit) = bid else { continue };
            let mine = hand.in_suit(suit).len();
            if level + 6 > game_tricks(Some(suit)) || (mine < 6 && mine + usize::from(knowledge.partner.0.length[suit]) < 8) {
                continue;
            }
            let (chance, score) = expected(bid, Declarer::Me);
            weighed.push(Weighed { call: bid, contract: bid, ours: true, chance, score });
        }
        let best = weighed.iter().max_by(|a, b| a.score.total_cmp(&b.score))?;
        Some(Judgement { choice: best.call, weighed })
    }
}

#[cfg(test)]
mod tests;
