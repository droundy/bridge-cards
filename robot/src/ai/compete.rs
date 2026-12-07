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
//! contract as if it were the last.  The opponents' contract counts without
//! its overtricks, since strength that takes them would be shown by bidding
//! on, and the judgement weighs again when it is.  A game of ours that fails
//! is scored doubled once the opponents have shown any strength, and
//! nothing else is doubled.  On 10,000 test deals, double dummy, against
//! the tables without the judgement, that gains 0.65 IMPs a deal scored
//! undoubled, and nothing (−0.002) with every contract that goes two or
//! more down doubled; counting their overtricks and doubling nothing, it
//! gained 0.88 and lost 0.81.  Partner's further calls, the opponents' and
//! slams are left out.
//!
//! After our judged bid and a pass, partner weighs passing against raising
//! it up to game ([`Situation::new`]) without dealing the bidder's hands.
//! The judgement also deals partner's hands once for the auction as anybody
//! can, knowing none of the bidder's cards ([`Situation::public`]), which
//! tells partner what the bidder took partner's part of the count to be;
//! and the bid reads as a band of the bidder's strength
//! ([`Situation::reading`]): the numbers of high-card points with which a
//! typical hand that could make it does make it, weighed against those
//! hands.  Partner adds its own part to the bidder's in the band, as the
//! pair count of [`super::points_formula::pair`].  The bidder itself still
//! weighs against partner's hands dealt from the cards that it does not
//! hold: on 10,000 test deals that gains 0.883 IMPs a deal, against 0.871
//! weighing against the public hands, though partner then reads the bid a
//! little less exactly.

pub(crate) use super::points_formula::Part;
use super::knowledge::{imps, score};
use super::points_formula::pair::pair_chance;
use super::points_formula::{chance_at, game_tricks, whole_count, whole_parts, Counting, Play};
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
    /// The contract that passing leaves: the opponents', or when partner's
    /// judged bid stands, partner's.
    theirs: Bid,
    /// The least and the most that the calls have shown of the hands on the
    /// left, partner's and on the right.
    shown: [(HandValuation, HandValuation); 3],
    /// What the seat's own calls have shown.
    own: (HandValuation, HandValuation),
    calls: Vec<Bid>,
    /// A seed of the auction, for dealing partner's hands.
    seed: u64,
    /// What the judgement has worked out for each hand weighed so far.
    judged: Mutex<HashMap<Cards, Arc<Judged>>>,
    kind: Kind,
}

/// Which judgement a situation weighs.
#[derive(Debug)]
enum Kind {
    /// The opponents bid last: passing, and so leaving their contract,
    /// against our bids; with what each bid of ours tells partner, once it
    /// is read.
    Compete { public: std::sync::OnceLock<Vec<HandValuation>>, readings: Mutex<Vec<(Bid, Arc<Reading>)>> },
    /// Partner's judged bid, made in `bidder`, stands: passing against
    /// raising it.
    Respond { bidder: Arc<Situation> },
}

/// How a judged bid reads to partner: the band of the bidder's strength
/// with which the judgement makes it, weighing a typical hand against the
/// public partner's hands ([`Situation::reading`]).
#[derive(Debug)]
pub(crate) struct Reading {
    /// Each of the bidder's high-card points with which the judgement makes
    /// the bid, with the bidder's own part of the count in the bid's strain
    /// ([`pair::own_points`](super::points_formula::pair::own_points)) and
    /// its chance, the chances adding up to one.
    pub(crate) band: Vec<(u8, f64, f64)>,
    /// The bidder's typical length in the bid's suit, or 0 at notrump.
    length: usize,
    /// Whether the judgement makes the bid with any number of points in
    /// the band; if not, the band is every number that the hands dealt
    /// have, and shows nothing.
    made: bool,
    /// What the bidder assumed of partner's part of the count in the bid's
    /// strain ([`pair::partner_points`](super::points_formula::pair::partner_points)):
    /// the mean over the public partner's hands.
    assumed: f64,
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

/// The bid of partner's that the seat to call after `history` would respond
/// to, if partner's last call was a bid that the judgement made against the
/// opponents ([`Kind::Compete`]), below game, and the opponent on the right
/// has passed it; with the situation that partner bid in.
fn responding(table: &Convention, history: &[Bid]) -> Option<(Bid, Arc<Situation>)> {
    let n = history.len();
    if n < 2 || history[n - 1] != Bid::Pass {
        return None;
    }
    let call = history[n - 2];
    let tricks = match call {
        Bid::Suit(level, _) | Bid::NT(level) => level + 6,
        _ => return None,
    };
    if tricks >= game_tricks(trump(call)) {
        return None;
    }
    match table.refine(&history[..n - 1])? {
        Convention::Judging { situation, .. } if matches!(situation.kind, Kind::Compete { .. }) => Some((call, situation)),
        _ => None,
    }
}

/// Whether the judgement weighs `call` after `history` as a response to
/// partner's judged bid: passing, or raising it in its strain.
pub(crate) fn responds(table: &Convention, history: &[Bid], call: Bid) -> bool {
    let raises = |bid: Bid| match (call, bid) {
        (Bid::Pass, _) => true,
        (Bid::Suit(_, a), Bid::Suit(_, b)) => a == b,
        (Bid::NT(_), Bid::NT(_)) => true,
        _ => false,
    };
    responding(table, history).is_some_and(|(bid, _)| raises(bid))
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
    ///
    /// Or, when partner's last call was a bid of the judgement's and the
    /// opponent on the right has passed it, the situation in which the
    /// judgement weighs passing against those of `calls` that raise it up to
    /// game.
    pub(crate) fn new(table: &Convention, history: &[Bid], calls: Vec<Bid>) -> Option<Situation> {
        let (theirs, kind) = if judges(history) {
            (*history.iter().rev().find(|b| b.is_contract())?, Kind::Compete { public: Default::default(), readings: Mutex::default() })
        } else {
            let (bid, bidder) = responding(table, history)?;
            (bid, Kind::Respond { bidder })
        };
        // The hands on the left, partner's and on the right called 3, 2
        // and 1 calls before the seat, and the seat 4.
        let shown = [3, 2, 1].map(|back| table.shown_bounds(history, back));
        let own = table.shown_bounds(history, 0);
        let calls = std::iter::once(Bid::Pass)
            .chain(calls.into_iter().filter(|&b| match b {
                Bid::Suit(level, suit) => level + 6 <= game_tricks(Some(suit)),
                Bid::NT(level) => level + 6 <= game_tricks(None),
                _ => false,
            }))
            .collect();
        let mut hasher = std::hash::DefaultHasher::new();
        format!("{history:?}").hash(&mut hasher);
        Some(Situation { theirs, shown, own, calls, seed: hasher.finish(), judged: Mutex::default(), kind })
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
        let partners = match &self.kind {
            Kind::Compete { .. } => self.deal_partners(hand.cards, &mut rng),
            Kind::Respond { .. } => Vec::new(),
        };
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
        let mut cards: Vec<Card> = (Cards::ALL - held).into_iter().collect();
        let mut partners = Vec::with_capacity(DEALT);
        deal(&mut cards, &[partner, right, left], DEALT * ATTEMPTS, rng, |hands| {
            partners.push(hands[0].values());
            partners.len() < DEALT
        });
        if partners.len() == DEALT {
            return partners;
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
        if let Kind::Respond { bidder } = &self.kind {
            return bidder.reading(self.theirs).band.iter().map(|&(hcp, _, chance)| chance * f64::from(hcp)).sum();
        }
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
        let judged = self.judged(hand);
        match &self.kind {
            Kind::Compete { .. } => self.weigh_over(hand, self.stops_their_suits(hand.cards), &judged.partners, without),
            Kind::Respond { bidder } => self.weigh_raises(hand, &bidder.reading(self.theirs)),
        }
    }

    /// [`Situation::weigh_without`] against the opponents, for a hand of
    /// values `mine` that stops their suits if `stops`, with `partners`: all
    /// that the weighing needs of the hand.
    fn weigh_over(&self, mine: &HandValuation, stops: bool, partners: &[HandValuation], without: Option<Part>) -> Vec<Weighed> {
        let share = 1.0 / partners.len() as f64;
        let theirs = self.theirs;
        let doubling = self.opponents_have_shown_strength();
        let mut pass = Weighed { call: Bid::Pass, contract: theirs, chance: 0.0, score: 0.0, count: 0.0 };
        let mut bids: Vec<Weighed> = self
            .calls
            .iter()
            .filter(|&&call| match call {
                Bid::Suit(_, suit) => mine.length[suit] >= self.shortest(suit),
                Bid::NT(_) => stops,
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
            let passed = passed_outcomes(theirs, &at_least(false, trump(theirs), their_count));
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
                let ours = competing_outcomes(w.call, doubling, chances);
                let gain: f64 = ours.iter().flat_map(|&(p, ours)| passed.iter().map(move |&(q, theirs)| p * q * f64::from(imps(ours - theirs)))).sum();
                w.chance += share * made(&ours, w.call);
                w.score += share * gain;
                w.count += share * *count;
            }
        }
        std::iter::once(pass).chain(bids).collect()
    }

    /// [`Situation::weigh`] in response to partner's judged bid, the
    /// contract that passing leaves, as `reading` reads it: for each own
    /// part of the bidder's in its band, our side's tricks in its strain are
    /// spread as the pair count, both hands' own parts, gives them, and each
    /// raise is scored against passing on the same tricks.
    fn weigh_raises(&self, mine: &HandValuation, reading: &Reading) -> Vec<Weighed> {
        let standing = self.theirs;
        let strain = trump(standing);
        let mut pass = Weighed { call: Bid::Pass, contract: standing, chance: 0.0, score: 0.0, count: 0.0 };
        let mut bids: Vec<Weighed> = self
            .calls
            .iter()
            .filter(|&&call| call != Bid::Pass && trump(call) == strain)
            .map(|&call| Weighed { call, contract: call, chance: 0.0, score: 0.0, count: 0.0 })
            .collect();
        let most = if strain.is_some() { 11 } else { 9 };
        let own = whole_count(mine, &HandValuation::MIN, strain, true);
        let fit = strain.map(|suit| usize::from(mine.length[suit]) + reading.length);
        for &(_, theirs, share) in &reading.band {
            let count = own + theirs;
            let at_least: Vec<f64> = (6..=most + 1)
                .map(|tricks| match tricks {
                    t if t < 7 => 1.0,
                    t if t > most => 0.0,
                    t => pair_chance(Play::Real, fit, t, count).unwrap_or(0.0),
                })
                .collect();
            let passed = outcomes(standing, true, &at_least);
            pass.chance += share * made(&passed, standing);
            pass.count += share * count;
            for w in &mut bids {
                let raised = outcomes(w.call, true, &at_least);
                let gain: f64 = raised.iter().zip(&passed).map(|(&(p, raised), &(_, passed))| p * f64::from(imps(raised - passed))).sum();
                w.chance += share * made(&raised, w.call);
                w.score += share * gain;
                w.count += share * count;
            }
        }
        std::iter::once(pass).chain(bids).collect()
    }

    /// Partner's bid that the seat responds to, if it does.
    pub(crate) fn responding_to(&self) -> Option<Bid> {
        matches!(self.kind, Kind::Respond { .. }).then_some(self.theirs)
    }

    /// When the seat responds to partner's judged bid, what partner assumed
    /// of the seat's part of the count in the bid's strain, and what `hand`
    /// has ([`pair::partner_points`](super::points_formula::pair::partner_points)).
    pub(crate) fn assumed(&self, hand: &HandValuation) -> Option<(f64, f64)> {
        let Kind::Respond { bidder } = &self.kind else { return None };
        let strain = trump(self.theirs);
        Some((bidder.reading(self.theirs).assumed, whole_count(&HandValuation::MIN, hand, strain, true)))
    }

    /// Partner's hands as anybody can deal them, knowing only what the
    /// calls have shown, dealt once for the auction: [`DEALT`] deals of all
    /// four hands, each fitting what its calls have shown.  If none fits,
    /// partner's hands fit partner's calls alone, or if that cannot be done,
    /// are random.
    fn public(&self) -> &[HandValuation] {
        let Kind::Compete { public, .. } = &self.kind else { unreachable!("only a bid against the opponents is read") };
        public.get_or_init(|| {
            let [left, partner, right] = &self.shown;
            self.deal_values(&[partner, right, left, &self.own], &mut self.rng(Bid::Pass))
        })
    }

    /// The first hand's values of [`DEALT`] deals from the whole pack that
    /// fit `bounds`, or if none do, that fit the first bounds alone, or if
    /// none do, at random.
    fn deal_values(&self, bounds: &[&(HandValuation, HandValuation); 4], rng: &mut impl Rng) -> Vec<HandValuation> {
        let mut cards: Vec<Card> = Cards::ALL.into_iter().collect();
        let any = (HandValuation::MIN, HandValuation::MAX);
        let mut values = Vec::with_capacity(DEALT);
        for bounds in [*bounds, [bounds[0], &any, &any, &any], [&any; 4]] {
            if values.is_empty() {
                deal(&mut cards, &bounds, DEALT * ATTEMPTS, rng, |hands| {
                    values.push(hands[0].values());
                    values.len() < DEALT
                });
            }
        }
        values
    }

    /// How `call`, a bid of the judgement's against the opponents, reads,
    /// worked out once: the bidder's hands are dealt [`DEALT`] times from
    /// the whole pack with the other three, all fitting what the calls have
    /// shown and the bidder's what `call` shows by its length, and a typical
    /// hand of them, the nearest whole number to each of their mean lengths
    /// and points, is given each number of high-card points that the
    /// bidder's calls allow and any of the hands dealt has, and weighed
    /// against the public partner's hands ([`Situation::public`]).  The band
    /// is those with which the judgement makes `call`, each as likely as
    /// the hands dealt with that many points; if there are none, every one.
    /// So it reads a bid by one number, the bidder's strength, as partner,
    /// who cannot see the bidder's cards, can work it out.
    pub(crate) fn reading(&self, call: Bid) -> Arc<Reading> {
        let Kind::Compete { readings, .. } = &self.kind else { unreachable!("only a bid against the opponents is read") };
        if let Some((_, reading)) = readings.lock().unwrap().iter().find(|(c, _)| *c == call) {
            return reading.clone();
        }
        let [left, partner, right] = &self.shown;
        let bidders = self.deal_values(&[&self.bidder_bounds(call), partner, right, left], &mut self.rng(call));
        let strain = trump(call);
        let mut typical = HandValuation::MIN;
        let mean = |f: &dyn Fn(&HandValuation) -> u8| (bidders.iter().map(|b| f64::from(f(b))).sum::<f64>() / bidders.len() as f64).round() as u8;
        for suit in Suit::ALL {
            typical.length[suit] = mean(&|b| b.length[suit]);
            typical.hcp_in_suit[suit] = mean(&|b| b.hcp_in_suit[suit]);
            typical.unprotected_in_suit[suit] = mean(&|b| b.unprotected_in_suit[suit]);
        }
        let public = self.public();
        // Each number of points: the typical hand's own part with it, how
        // many hands dealt have it, and whether the judgement makes `call`.
        let mut points: Vec<(u8, f64, f64, bool)> = (self.own.0.hcp..=self.own.1.hcp.min(37))
            .filter_map(|hcp| {
                let dealt = bidders.iter().filter(|b| b.hcp == hcp).count();
                (dealt > 0).then(|| {
                    let mine = HandValuation { hcp, ..typical };
                    let makes = best_of(&self.weigh_over(&mine, strain.is_none(), public, None)) == call;
                    (hcp, whole_count(&mine, &HandValuation::MIN, strain, true), dealt as f64, makes)
                })
            })
            .collect();
        let made = points.iter().any(|p| p.3);
        if made {
            points.retain(|p| p.3);
        }
        let total: f64 = points.iter().map(|p| p.2).sum();
        let band = points.into_iter().map(|(hcp, own, dealt, _)| (hcp, own, dealt / total)).collect();
        let assumed = public.iter().map(|p| whole_count(&HandValuation::MIN, p, strain, true)).sum::<f64>() / public.len() as f64;
        let length = strain.map_or(0, |suit| usize::from(typical.length[suit]));
        let reading = Arc::new(Reading { band, length, made, assumed });
        readings.lock().unwrap().push((call, reading.clone()));
        reading
    }

    /// A generator of random numbers seeded by the auction and `call`.
    fn rng(&self, call: Bid) -> rand::rngs::StdRng {
        let mut hasher = std::hash::DefaultHasher::new();
        (self.seed, format!("{call:?}")).hash(&mut hasher);
        rand::rngs::StdRng::seed_from_u64(hasher.finish())
    }

    /// What the bidder's own calls have shown, with what `call` shows by its
    /// length.
    fn bidder_bounds(&self, call: Bid) -> (HandValuation, HandValuation) {
        (self.own.0.max(self.length_bounds(call).0), self.own.1)
    }

    /// The fewest and the most high-card points of the band that `call`, a
    /// bid against the opponents, reads as, if it shows any.
    fn band(&self, call: Bid) -> Option<(u8, u8)> {
        if call == Bid::Pass || !matches!(self.kind, Kind::Compete { .. }) {
            return None;
        }
        let reading = self.reading(call);
        let (first, last) = (reading.band.first()?, reading.band.last()?);
        reading.made.then_some((first.0, last.0))
    }

    /// The call of the most expected IMPs of those `weighed` for a hand of
    /// `hcp` high-card points whose band holds them: a bid means its band,
    /// so the judgement makes it only with a hand that the band describes.
    fn choose(&self, weighed: &[Weighed], hcp: u8) -> Bid {
        let mut weighed: Vec<&Weighed> = weighed.iter().collect();
        weighed.sort_by(|a, b| b.score.total_cmp(&a.score));
        weighed.into_iter().map(|w| w.call).find(|&call| self.band(call).is_none_or(|(least, most)| (least..=most).contains(&hcp))).unwrap_or(Bid::Pass)
    }

    /// The call that the judgement makes with `hand`.
    pub(crate) fn best(&self, hand: &Hand) -> Bid {
        *self.judged(hand).best.get_or_init(|| self.choose(&self.weigh(hand), hand.hcp))
    }

    /// The parts of the count that made the judgement's `chosen` call with
    /// `hand`: those without which it would make another call, with that
    /// call.
    pub(crate) fn deciding(&self, hand: &Hand, chosen: Bid) -> Vec<(Part, Bid)> {
        if matches!(self.kind, Kind::Respond { .. }) {
            return Vec::new();
        }
        Part::ALL
            .into_iter()
            .filter_map(|part| {
                let instead = self.choose(&self.weigh_without(hand, Some(part)), hand.hcp);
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

    /// Whether either opponent's calls have shown any strength: a least
    /// number of points of any count.  Only then does the judgement expect
    /// them to double a game of ours that fails.
    fn opponents_have_shown_strength(&self) -> bool {
        [&self.shown[0], &self.shown[2]].iter().any(|(min, _)| min.hcp > 0 || min.lhcp > 0 || min.shcp > 0)
    }

    /// The fewest cards with which the judgement bids `suit`: six, or enough
    /// for eight with partner's fewest.
    fn shortest(&self, suit: Suit) -> u8 {
        6u8.min(8u8.saturating_sub(self.shown[1].0.length[suit]))
    }

    /// What a call of `call` shows, as bounds: a bid against the opponents
    /// shows its length ([`Situation::length_bounds`]) and the fewest to the
    /// most high-card points of the band that it reads as
    /// ([`Situation::reading`]), which the judgement keeps to
    /// ([`Situation::choose`]); a pass and a response show nothing.
    pub(crate) fn bounds(&self, call: Bid) -> (HandValuation, HandValuation) {
        let (mut min, mut max) = self.length_bounds(call);
        if let Some((least, most)) = self.band(call) {
            (min.hcp, max.hcp) = (least, most);
        }
        (min, max)
    }

    /// What `call` shows by its length: a bid against the opponents in a
    /// suit, six cards or enough for eight with partner's fewest.
    fn length_bounds(&self, call: Bid) -> (HandValuation, HandValuation) {
        let mut min = HandValuation::MIN;
        if let (Kind::Compete { .. }, Bid::Suit(_, suit)) = (&self.kind, call) {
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

/// Whether `hand` fits `bounds`: its lengths, and its values unless the
/// bounds say nothing.
fn fits(hand: Cards, (min, max): &(HandValuation, HandValuation)) -> bool {
    let lengths = Suit::ALL.into_iter().all(|suit| (min.length[suit]..=max.length[suit]).contains(&(hand.in_suit(suit).len() as u8)));
    lengths && ((*min, *max) == (HandValuation::MIN, HandValuation::MAX) || {
        let values = hand.values();
        !min.exceeds(values) && !values.exceeds(*max)
    })
}

/// Deals `cards` at random to as many hands of 13 as there are `bounds`, up
/// to `tries` times, and hands each deal in which every hand fits its
/// bounds to `keep`, which says whether it wants more.  Each hand is drawn
/// only once those before it fit, and the last takes the cards left, which
/// keeps the same deals as dealing all at once, but faster.
fn deal(cards: &mut [Card], bounds: &[&(HandValuation, HandValuation)], tries: usize, rng: &mut impl Rng, mut keep: impl FnMut(&[Cards]) -> bool) {
    let last = bounds.len() - 1;
    debug_assert_eq!(cards.len(), 13 * bounds.len());
    let mut hands = vec![Cards::EMPTY; bounds.len()];
    'deal: for _ in 0..tries {
        for (k, bounds) in bounds.iter().enumerate() {
            hands[k] = if k == last { cards[13 * k..].iter().fold(Cards::EMPTY, |hand, &card| hand.insert(card)) } else { draw(cards, 13 * k, rng) };
            if !fits(hands[k], bounds) {
                continue 'deal;
            }
        }
        if !keep(&hands) {
            return;
        }
    }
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

/// Our side's scores of the opponents' `contract`, which passing leaves,
/// with their chances, from the chances that they take at least each number
/// of tricks from six: its overtricks do not count, since the opponents
/// would show the strength that takes them by bidding on, and the judgement
/// weighs again when they do.
fn passed_outcomes(contract: Bid, at_least: &[f64]) -> Vec<(f64, i32)> {
    let (level, strain) = (contract.level().unwrap(), trump(contract));
    (0..at_least.len() - 1).map(|i| (at_least[i] - at_least[i + 1], -score(level, strain, false, (i + 6).min(level + 6)))).collect()
}

/// Our side's scores of our `contract`, with their chances, from the
/// chances that we take at least each number of tricks from six: doubled
/// when it fails, if it is a game and `doubling`, since opponents who have
/// shown strength double a game that they expect to beat, and a contract
/// below game is doubled for takeout.
fn competing_outcomes(contract: Bid, doubling: bool, at_least: &[f64]) -> Vec<(f64, i32)> {
    let (level, strain) = (contract.level().unwrap(), trump(contract));
    let doubled = doubling && level + 6 >= game_tricks(strain);
    (0..at_least.len() - 1).map(|i| (at_least[i] - at_least[i + 1], score(level, strain, doubled && i + 6 < level + 6, i + 6))).collect()
}

/// The chance that `contract` makes, of `outcomes`.
fn made(outcomes: &[(f64, i32)], contract: Bid) -> f64 {
    let need = contract.level().unwrap() + 6;
    outcomes[need - 6..].iter().map(|(p, _)| p).sum()
}

#[cfg(test)]
mod tests;
