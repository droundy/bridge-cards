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
pub(crate) use super::points_formula::Part;
use super::points_formula::{chance_at, chance_of_making, game_tricks, normal, whole_parts, Counting, Play};
use super::rules::trump;
use super::tricks::{imps, score, Declarer, Knowledge};
use super::{legal_bids, Convention};
use crate::{Bid, Seat};
use bridge_deck::{Cards, HandValuation, Suit};
use rand::rngs::StdRng;
use rand::SeedableRng;
use std::hash::{Hash, Hasher};

/// How many of partner's hands the judgement weighs.
const DEALT: usize = 200;

/// A call weighed: the call, the contract it leaves (ours unless the call
/// is a pass), the chance that the contract makes, and our side's expected
/// score.
#[derive(Clone, Debug)]
pub(crate) struct Weighed {
    pub(crate) call: Bid,
    pub(crate) contract: Bid,
    pub(crate) chance: f64,
    pub(crate) score: f64,
    /// The declaring side's count for the contract.
    pub(crate) count: f64,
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
        let strain = trump;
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
        let mut weighed = vec![Weighed { call: Bid::Pass, contract: theirs, chance: chance_theirs, score: -score_theirs, count: 0.0 }];
        for bid in legal_bids(history) {
            let Bid::Suit(level, suit) = bid else { continue };
            let mine = hand.in_suit(suit).len();
            if level + 6 > game_tricks(Some(suit)) || (mine < 6 && mine + usize::from(knowledge.partner.0.length[suit]) < 8) {
                continue;
            }
            let (chance, score) = expected(bid, Declarer::Me);
            weighed.push(Weighed { call: bid, contract: bid, chance, score, count: 0.0 });
        }
        Some(Judgement { choice: best_of(&weighed), weighed })
    }
}

/// What the judgement of a contested auction, as a table's entry makes it
/// ([`Convention::Judging`]), knows of the auction, worked out once for it:
/// the opponents' contract, what partner's calls have shown, and the calls
/// that it weighs, passing and each legal bid in a suit up to game.  It
/// weighs them by a hand's values alone, so that partner, replaying the
/// auction, and the advice see what the robot does: partner's high-card
/// points are those that partner's calls allow, as many as they are likely
/// to be given the seat's own, and partner's trumps the fewest shown.
#[derive(Clone, Debug)]
pub struct Situation {
    theirs: Bid,
    /// The fewest and the most points that partner's calls show.
    partner_points: (u8, u8),
    /// The fewest cards that partner's calls show in each suit.
    partner_lengths: HandValuation,
    calls: Vec<Bid>,
}

/// Whether the competitive judgement weighs the calls after `history`: the
/// last contract was the opponents', no higher than game, nobody has doubled
/// it, and our side has not redoubled, after which the table's doubles for
/// penalty, which the judgement does not know, are what to weigh.
pub(crate) fn judges(history: &[Bid]) -> bool {
    let n = history.len();
    if history.iter().enumerate().any(|(i, &b)| b == Bid::Redouble && (n - i).is_multiple_of(2)) {
        return false;
    }
    let Some(last) = history.iter().rposition(|b| b.is_contract()) else { return false };
    let level = history[last].level().unwrap();
    let strain = trump(history[last]);
    !(history.len() - last).is_multiple_of(2) && history[last + 1..].iter().all(|&b| b == Bid::Pass) && level + 6 <= game_tricks(strain)
}

/// The call of the most expected IMPs of those `weighed`.
fn best_of(weighed: &[Weighed]) -> Bid {
    weighed.iter().max_by(|a, b| a.score.total_cmp(&b.score)).map_or(Bid::Pass, |w| w.call)
}

/// Whether a pass after `history` would end the auction.  The judgement
/// does not take that pass for its own: it knows no doubles, and the table's
/// last resort there may be one.
pub(crate) fn passes_out(history: &[Bid]) -> bool {
    history.len() >= 3 && history.ends_with(&[Bid::Pass, Bid::Pass]) && history[history.len() - 3].is_contract()
}

impl Situation {
    /// The situation after `history`, as `table` reads it, if the judgement
    /// weighs it ([`judges`]), weighing passing and those of `calls` that are
    /// bids in a suit up to game.
    pub(crate) fn new(table: &Convention, history: &[Bid], calls: Vec<Bid>) -> Option<Situation> {
        if !judges(history) {
            return None;
        }
        let theirs = *history.iter().rev().find(|b| b.is_contract())?;
        let shown = table.shown_bounds(history, 2);
        // Partner's points are weighed apart, by `partner_hcp`.
        let mut partner_lengths = shown.0;
        partner_lengths.hcp = 0;
        let calls = std::iter::once(Bid::Pass)
            .chain(calls.into_iter().filter(|&b| matches!(b, Bid::Suit(level, suit) if level + 6 <= game_tricks(Some(suit)))))
            .collect();
        Some(Situation { theirs, partner_points: Knowledge::points(&shown), partner_lengths, calls })
    }

    /// Partner's likely high-card points when the seat holds `mine`: the
    /// mean of a normal curve for a hand of 13 of the other 39 cards, cut to
    /// what partner's calls show.
    pub(crate) fn partner_hcp(&self, mine: u8) -> f64 {
        let rest = 40.0 - f64::from(mine);
        let per_card = rest / 39.0;
        // The full deck's high cards square to 120 points; a share of them
        // is left.
        let square = 120.0 * rest / 40.0 / 39.0;
        let spread = (13.0 * (square - per_card * per_card) * 26.0 / 38.0).sqrt();
        let mean = 13.0 * per_card;
        let (lo, hi) = (f64::from(self.partner_points.0) - 0.5, f64::from(self.partner_points.1) + 0.5);
        let (a, b) = ((lo - mean) / spread, (hi - mean) / spread);
        let density = |z: f64| (-z * z / 2.0).exp() / (2.0 * std::f64::consts::PI).sqrt();
        let mass = normal(b) - normal(a);
        if mass < 1e-9 {
            return mean.clamp(lo + 0.5, hi - 0.5);
        }
        mean + spread * (density(a) - density(b)) / mass
    }

    /// Each call that the judgement weighs for a hand with the values
    /// `mine`, passing first: our bids are in suits where the hand has six
    /// cards, or where it and partner's fewest shown make eight.  Its score
    /// is the IMPs it is expected to gain over passing: each contract's
    /// tricks are spread as the chances of the points sheet give them, from
    /// six or fewer to eleven or more (nine at notrump), ours and theirs
    /// apart.
    pub(crate) fn weigh(&self, mine: &HandValuation) -> Vec<Weighed> {
        self.weigh_without(mine, None)
    }

    /// The fewest cards that partner's calls show in `suit`.
    pub(crate) fn fewest(&self, suit: Suit) -> usize {
        usize::from(self.partner_lengths.length[suit])
    }

    /// What `part` adds to the declaring side's count of a contract in
    /// `strain`, ours if `ours`, for a hand with the values `mine`.
    pub(crate) fn part(&self, mine: &HandValuation, part: Part, strain: Option<Suit>, ours: bool) -> f64 {
        whole_parts(mine, &self.partner_lengths, strain, ours).1[part as usize]
    }

    /// [`Situation::weigh`] with the count's `without` part left out, to tell
    /// whether it made the choice.
    pub(crate) fn weigh_without(&self, mine: &HandValuation, without: Option<Part>) -> Vec<Weighed> {
        let lengths = &self.partner_lengths;
        let partner = self.partner_hcp(mine.hcp);
        // The declaring side's count of a contract in `strain`.
        let count = |ours: bool, strain: Option<Suit>| {
            let (points, parts) = whole_parts(mine, lengths, strain, ours);
            let left_out = without.map_or(0.0, |part| parts[part as usize]);
            points + parts.iter().sum::<f64>() - left_out + if ours { partner } else { -partner }
        };
        // The chances that the declaring side takes at least 6 to the most
        // tricks and one more, for a count: 1 below the one level, where the
        // formula does not go, and 0 above the most.
        let at_least = |ours: bool, strain: Option<Suit>, count: f64| -> Vec<f64> {
            let fit = strain.map(|suit| {
                let our = usize::from(mine.length[suit]) + usize::from(lengths.length[suit]);
                if ours { our } else { 13usize.saturating_sub(our) }
            });
            let most = if strain.is_some() { 11 } else { 9 };
            (6..=most + 1)
                .map(|tricks| match tricks {
                    t if t < 7 => 1.0,
                    t if t > most => 0.0,
                    t => chance_at(Counting::Whole, Play::Real, ours, fit, t, count).unwrap_or(0.0),
                })
                .collect()
        };
        // Our side's scores of a contract, with their chances, from those
        // of taking at least each number of tricks.
        let outcomes = |contract: Bid, ours: bool, at_least: &[f64]| -> Vec<(f64, i32)> {
            let (level, strain) = (contract.level().unwrap(), trump(contract));
            (0..at_least.len() - 1)
                .map(|i| {
                    let points = score(level, strain, false, i + 6);
                    (at_least[i] - at_least[i + 1], if ours { points } else { -points })
                })
                .collect()
        };
        let made = |outcomes: &[(f64, i32)], contract: Bid| {
            let need = contract.level().unwrap() + 6;
            outcomes[need - 6..].iter().map(|(p, _)| p).sum::<f64>()
        };
        let theirs = self.theirs;
        let their_count = count(false, trump(theirs));
        let pass = outcomes(theirs, false, &at_least(false, trump(theirs), their_count));
        let gain = |outcomes: &[(f64, i32)]| -> f64 {
            outcomes.iter().flat_map(|&(p, ours)| pass.iter().map(move |&(q, theirs)| p * q * f64::from(imps(ours - theirs)))).sum()
        };
        let mut weighed = vec![Weighed { call: Bid::Pass, contract: theirs, chance: made(&pass, theirs), score: 0.0, count: their_count }];
        // Each suit's count and chances, once for all its levels.
        let mut by_suit: [Option<(f64, Vec<f64>)>; 4] = Default::default();
        for &call in &self.calls {
            let Bid::Suit(_, suit) = call else { continue };
            if mine.length[suit] < self.shortest(suit) {
                continue;
            }
            let (count, chances) = by_suit[suit as usize].get_or_insert_with(|| {
                let count = count(true, Some(suit));
                (count, at_least(true, Some(suit), count))
            });
            let ours = outcomes(call, true, chances);
            weighed.push(Weighed { call, contract: call, chance: made(&ours, call), score: gain(&ours), count: *count });
        }
        weighed
    }

    /// The call that the judgement makes with the values `mine`.
    pub(crate) fn best(&self, mine: &HandValuation) -> Bid {
        best_of(&self.weigh(mine))
    }

    /// The parts of the count that made the judgement's `chosen` call with
    /// the values `mine`: those without which it would make another call,
    /// with that call.
    pub(crate) fn deciding(&self, mine: &HandValuation, chosen: Bid) -> Vec<(Part, Bid)> {
        Part::ALL
            .into_iter()
            .filter_map(|part| {
                let instead = best_of(&self.weigh_without(mine, Some(part)));
                (instead != chosen).then_some((part, instead))
            })
            .collect()
    }

    /// The fewest cards with which the judgement bids `suit`: six, or enough
    /// for eight with partner's fewest.
    fn shortest(&self, suit: Suit) -> u8 {
        6u8.min(8u8.saturating_sub(self.partner_lengths.length[suit]))
    }

    /// What a bid of `call` shows, as bounds: in a suit, six cards or enough
    /// for eight with partner's fewest.
    pub(crate) fn bounds(&self, call: Bid) -> (HandValuation, HandValuation) {
        let mut min = HandValuation::MIN;
        if let Bid::Suit(_, suit) = call {
            min.length[suit] = self.shortest(suit);
        }
        (min, HandValuation::MAX)
    }
}

#[cfg(test)]
mod tests;
