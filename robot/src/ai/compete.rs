//! Competitive judgement: in an auction where the opponents have bid last,
//! a table's `Judged` entry weighs passing against each natural bid in a
//! suit or notrump up to game, by the chances of the points formula
//! ([`super::points_formula`]), and fits the hand with which its call is the
//! best ([`Situation`]).
//!
//! Partner's hand is dealt [`DEALT`] times from the cards that the seat does
//! not hold, each fitting what the calls have shown of the three hands that
//! the seat cannot see, in whatever count each bound is in.  Each contract's
//! tricks are spread as the chances of the points sheet give them for the
//! seat's hand and each of partner's, and a call's score is the IMPs it is
//! expected to gain over passing, averaged over partner's hands, each
//! contract as if it were the last, not doubled.  Partner's further calls,
//! the opponents' and doubles are left out, as are slams.

pub(crate) use super::points_formula::Part;
use super::knowledge::{imps, score};
use super::points_formula::{chance_at, game_tricks, whole_parts, Counting, Play};
use super::rules::trump;
use super::{Convention, Hand};
use crate::Bid;
use bridge_deck::{Card, Cards, HandValuation, Suit};
use rand::{Rng, SeedableRng};
use std::collections::HashMap;
use std::hash::{Hash, Hasher};
use std::sync::{Arc, Mutex};

/// How many of partner's hands the judgement deals.
pub(crate) const DEALT: usize = 200;

/// How many deals the judgement tries for each of partner's hands that it
/// wants, at most, of which those that fit what the calls have shown are
/// kept: 20,000 in all, a few milliseconds, which finds a handful even when
/// only one deal in a few thousand fits.
const ATTEMPTS: usize = 100;

/// How many hands a situation remembers partner's hands for before it
/// forgets them all.
const REMEMBERED: usize = 1000;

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

/// What the judgement of a contested auction, as a table's entry makes it
/// ([`Convention::Judging`]), knows of the auction, worked out once for it:
/// the opponents' contract, what the calls have shown of the other three
/// hands, and the calls that it weighs, passing and each legal bid in a suit
/// up to game that no other entry describes.  For each hand that it weighs it
/// deals partner's hands, from a seed of the hand and the auction, so that
/// partner, replaying the auction, and the advice see what the robot does,
/// and remembers them.
#[derive(Debug)]
pub struct Situation {
    theirs: Bid,
    /// The least and the most that the calls have shown of the hands on the
    /// left, partner's and on the right.
    shown: [(HandValuation, HandValuation); 3],
    calls: Vec<Bid>,
    /// A seed of the auction, for dealing partner's hands.
    seed: u64,
    /// What the judgement has worked out for each hand weighed so far.
    judged: Mutex<HashMap<Cards, Arc<Judged>>>,
}

/// What the judgement works out for one hand: the values of partner's hands
/// that it deals, and its call, once it is asked for.
#[derive(Debug)]
struct Judged {
    partners: Vec<HandValuation>,
    best: std::sync::OnceLock<Bid>,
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
    /// bids in a suit or notrump up to game.
    pub(crate) fn new(table: &Convention, history: &[Bid], calls: Vec<Bid>) -> Option<Situation> {
        if !judges(history) {
            return None;
        }
        let theirs = *history.iter().rev().find(|b| b.is_contract())?;
        // The hands on the left, partner's and on the right called 3, 2
        // and 1 calls before the seat.
        let shown = [3, 2, 1].map(|back| table.shown_bounds(history, back));
        let calls = std::iter::once(Bid::Pass)
            .chain(calls.into_iter().filter(|&b| match b {
                Bid::Suit(level, suit) => level + 6 <= game_tricks(Some(suit)),
                Bid::NT(level) => level + 6 <= game_tricks(None),
                _ => false,
            }))
            .collect();
        let mut hasher = std::hash::DefaultHasher::new();
        format!("{history:?}").hash(&mut hasher);
        Some(Situation { theirs, shown, calls, seed: hasher.finish(), judged: Mutex::default() })
    }

    /// What the judgement works out when the seat holds `hand`, remembered:
    /// the values of [`DEALT`] of partner's hands, each dealt with the
    /// opponents' to fit what the calls have shown, from a seed of the hand
    /// and the auction.
    fn judged(&self, hand: &Hand) -> Arc<Judged> {
        if let Some(judged) = self.judged.lock().unwrap().get(&hand.cards) {
            return judged.clone();
        }
        let mut hasher = std::hash::DefaultHasher::new();
        (self.seed, hand.cards).hash(&mut hasher);
        let mut rng = rand::rngs::StdRng::seed_from_u64(hasher.finish());
        let partners = self.deal_partners(hand.cards, &mut rng);
        let judged = Arc::new(Judged { partners, best: std::sync::OnceLock::new() });
        let mut remembered = self.judged.lock().unwrap();
        if remembered.len() >= REMEMBERED {
            remembered.clear();
        }
        remembered.insert(hand.cards, judged.clone());
        judged
    }

    /// The values of [`DEALT`] of partner's hands when the seat holds
    /// `held`: the cards that it does not hold are dealt to the other three
    /// hands at random, and the deal is kept if each fits what its calls have
    /// shown.  Partner's hand is drawn first, then the opponent's on the
    /// right, then the one's on the left, each only once the hands before it
    /// fit, which keeps the same deals as dealing all three at once, but
    /// faster.  After [`DEALT`] × [`ATTEMPTS`] tries it keeps however many fit;
    /// if none do, the calls are as good as impossible with the seat's hand,
    /// and partner's hands are dealt to fit partner's calls alone, or if
    /// that cannot be done either, at random.
    fn deal_partners(&self, held: Cards, rng: &mut impl Rng) -> Vec<HandValuation> {
        let [left, partner, right] = &self.shown;
        let fits = |hand: Cards, (min, max): &(HandValuation, HandValuation)| {
            let lengths = Suit::ALL.into_iter().all(|suit| (min.length[suit]..=max.length[suit]).contains(&(hand.in_suit(suit).len() as u8)));
            lengths && ((*min, *max) == (HandValuation::MIN, HandValuation::MAX) || {
                let values = hand.values();
                !min.exceeds(values) && !values.exceeds(*max)
            })
        };
        let mut cards: Vec<Card> = (Cards::ALL - held).into_iter().collect();
        let mut partners = Vec::with_capacity(DEALT);
        for _ in 0..DEALT * ATTEMPTS {
            let hand = draw(&mut cards, 0, rng);
            if fits(hand, partner) && fits(draw(&mut cards, 13, rng), right) && fits(cards[26..].iter().fold(Cards::EMPTY, |hand, &card| hand.insert(card)), left) {
                partners.push(hand.values());
                if partners.len() == DEALT {
                    return partners;
                }
            }
        }
        if partners.is_empty() {
            for _ in 0..DEALT * ATTEMPTS {
                let hand = draw(&mut cards, 0, rng);
                if fits(hand, partner) {
                    partners.push(hand.values());
                    if partners.len() == DEALT {
                        break;
                    }
                }
            }
        }
        if partners.is_empty() {
            partners = (0..DEALT).map(|_| draw(&mut cards, 0, rng).values()).collect();
        }
        partners
    }

    /// Partner's likely high-card points when the seat holds `hand`: the
    /// mean of partner's hands that the judgement deals.
    pub(crate) fn partner_hcp(&self, hand: &Hand) -> f64 {
        let partners = &self.judged(hand).partners;
        partners.iter().map(|p| f64::from(p.hcp)).sum::<f64>() / partners.len() as f64
    }

    /// Each call that the judgement weighs for `hand`, passing first: our
    /// bids are in suits where the hand has six cards, or where it and
    /// partner's fewest shown make eight, and in notrump when the hand stops
    /// the opponents' suits ([`Situation::stops_their_suits`]).  Its score is the IMPs it is
    /// expected to gain over passing: for each of partner's hands, each
    /// contract's tricks are spread as the chances of the points sheet give
    /// them, from six or fewer to eleven or more (nine at notrump), ours and
    /// theirs apart, and the chances, scores and counts are the means over
    /// partner's hands.
    pub(crate) fn weigh(&self, hand: &Hand) -> Vec<Weighed> {
        self.weigh_without(hand, None)
    }

    /// The fewest cards that partner's calls show in `suit`.
    pub(crate) fn fewest(&self, suit: Suit) -> usize {
        usize::from(self.shown[1].0.length[suit])
    }

    /// What `part` adds to the declaring side's count of a contract in
    /// `strain`, ours if `ours`, for `hand`: the mean over partner's hands.
    pub(crate) fn part(&self, hand: &Hand, part: Part, strain: Option<Suit>, ours: bool) -> f64 {
        let partners = &self.judged(hand).partners;
        partners.iter().map(|p| whole_parts(hand, p, strain, ours).1[part as usize]).sum::<f64>() / partners.len() as f64
    }

    /// [`Situation::weigh`] with the count's `without` part left out, to tell
    /// whether it made the choice.
    pub(crate) fn weigh_without(&self, hand: &Hand, without: Option<Part>) -> Vec<Weighed> {
        let mine: &HandValuation = hand;
        let judged = self.judged(hand);
        let partners = &judged.partners;
        let share = 1.0 / partners.len() as f64;
        let theirs = self.theirs;
        let mut pass = Weighed { call: Bid::Pass, contract: theirs, chance: 0.0, score: 0.0, count: 0.0 };
        let mut bids: Vec<Weighed> = self
            .calls
            .iter()
            .filter(|&&call| match call {
                Bid::Suit(_, suit) => mine.length[suit] >= self.shortest(suit),
                Bid::NT(_) => self.stops_their_suits(hand.cards),
                _ => false,
            })
            .map(|&call| Weighed { call, contract: call, chance: 0.0, score: 0.0, count: 0.0 })
            .collect();
        for partner in partners.iter() {
            // The declaring side's count of a contract in `strain`.
            let count = |ours: bool, strain: Option<Suit>| {
                let (points, parts) = whole_parts(mine, partner, strain, ours);
                let left_out = without.map_or(0.0, |part| parts[part as usize]);
                points + parts.iter().sum::<f64>() - left_out
            };
            // The chances that the declaring side takes at least 6 to the
            // most tricks and one more, for a count: 1 below the one level,
            // where the formula does not go, and 0 above the most.
            let at_least = |ours: bool, strain: Option<Suit>, count: f64| -> Vec<f64> {
                let fit = strain.map(|suit| {
                    let our = usize::from(mine.length[suit]) + usize::from(partner.length[suit]);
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
            let their_count = count(false, trump(theirs));
            let passed = outcomes(theirs, false, &at_least(false, trump(theirs), their_count));
            pass.chance += share * made(&passed, theirs);
            pass.count += share * their_count;
            // Each strain's count and chances, once for all its levels, the
            // suits by their number and notrump after them.
            let mut by_strain: [Option<(f64, Vec<f64>)>; 5] = Default::default();
            for w in &mut bids {
                let strain = trump(w.call);
                let (count, chances) = by_strain[strain.map_or(4, |suit| suit as usize)].get_or_insert_with(|| {
                    let count = count(true, strain);
                    (count, at_least(true, strain, count))
                });
                let ours = outcomes(w.call, true, chances);
                let gain: f64 = ours.iter().flat_map(|&(p, ours)| passed.iter().map(move |&(q, theirs)| p * q * f64::from(imps(ours - theirs)))).sum();
                w.chance += share * made(&ours, w.call);
                w.score += share * gain;
                w.count += share * *count;
            }
        }
        std::iter::once(pass).chain(bids).collect()
    }

    /// The call that the judgement makes with `hand`.
    pub(crate) fn best(&self, hand: &Hand) -> Bid {
        *self.judged(hand).best.get_or_init(|| best_of(&self.weigh(hand)))
    }

    /// The parts of the count that made the judgement's `chosen` call with
    /// `hand`: those without which it would make another call, with that
    /// call.
    pub(crate) fn deciding(&self, hand: &Hand, chosen: Bid) -> Vec<(Part, Bid)> {
        Part::ALL
            .into_iter()
            .filter_map(|part| {
                let instead = best_of(&self.weigh_without(hand, Some(part)));
                (instead != chosen).then_some((part, instead))
            })
            .collect()
    }

    /// Whether `held` stops every suit that the opponents have shown four
    /// cards or more in, as the judgement asks of a hand before it weighs
    /// notrump: the points formula counts notrump by points alone, and knows
    /// nothing of the suit that the opponents can run.  (Double dummy, on
    /// 10,000 test deals, the judgement gains 0.86 IMPs a deal with this and
    /// 0.88 without; it is kept so that a judged notrump shows the stoppers.)  A suit is stopped by
    /// the ace, the king with one more card, the queen with two or the jack
    /// with three.
    fn stops_their_suits(&self, held: Cards) -> bool {
        let theirs = [self.shown[0].0, self.shown[2].0];
        Suit::ALL.into_iter().filter(|&suit| theirs.iter().any(|shown| shown.length[suit] >= 4)).all(|suit| stops(held, suit))
    }

    /// The fewest cards with which the judgement bids `suit`: six, or enough
    /// for eight with partner's fewest.
    fn shortest(&self, suit: Suit) -> u8 {
        6u8.min(8u8.saturating_sub(self.shown[1].0.length[suit]))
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

/// Whether `held` stops `suit`: the ace, the king with one more card, the
/// queen with two or the jack with three.
fn stops(held: Cards, suit: Suit) -> bool {
    let cards = held.in_suit(suit);
    let has = |rank: u8| cards.contains(Card::new(suit, rank));
    let length = cards.len();
    has(14) || (has(13) && length >= 2) || (has(12) && length >= 3) || (has(11) && length >= 4)
}

/// The 13 cards from `from` in `cards`, drawn at random from those at `from`
/// and after by the steps of a Fisher-Yates shuffle, which draw at random
/// whatever order the cards are in, so that `cards` need not be put back.
fn draw(cards: &mut [Card], from: usize, rng: &mut impl Rng) -> Cards {
    (from..from + 13).fold(Cards::EMPTY, |hand, k| {
        cards.swap(k, rng.gen_range(k..cards.len()));
        hand.insert(cards[k])
    })
}

/// Our side's scores of `contract`, declared by our side if `ours`, with
/// their chances, from the chances of taking at least each number of tricks
/// from six.
fn outcomes(contract: Bid, ours: bool, at_least: &[f64]) -> Vec<(f64, i32)> {
    let (level, strain) = (contract.level().unwrap(), trump(contract));
    (0..at_least.len() - 1)
        .map(|i| {
            let points = score(level, strain, false, i + 6);
            (at_least[i] - at_least[i + 1], if ours { points } else { -points })
        })
        .collect()
}

/// The chance that `contract` makes, of `outcomes`.
fn made(outcomes: &[(f64, i32)], contract: Bid) -> f64 {
    let need = contract.level().unwrap() + 6;
    outcomes[need - 6..].iter().map(|(p, _)| p).sum()
}

#[cfg(test)]
mod tests;
