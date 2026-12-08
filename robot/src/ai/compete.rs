//! Competitive judgement: in an auction where the opponents have bid last,
//! a table's `Judged` entry weighs passing against each natural bid in a
//! suit or notrump up to game, by the chances of the points formula
//! ([`super::points_formula`]), and fits the hand with which its call is the
//! best ([`Situation`]).
//!
//! The judgement deals the auction once, as anybody can, knowing none of
//! the seat's cards ([`Situation::public`]): [`SEATS`] deals of all four
//! hands, each fitting what the calls have shown of each.  Each contract's
//! tricks are spread as the chances of the points sheet give them for the
//! seat's hand and each of partner's in the first [`DEALT`] of those deals,
//! and a call's score is the IMPs it is expected to gain over passing,
//! averaged over partner's hands, each contract as if it were the last.  The opponents' contract
//! counts without its overtricks, since strength that takes them would be
//! shown by bidding on, and the judgement weighs again when it is.  A game
//! of ours that fails is scored doubled once the opponents have shown any
//! strength, and nothing else is doubled.  Partner's further calls, the
//! opponents' and slams are left out.
//!
//! The seat's own hands in the same deals say what each bid means
//! ([`Situation::reading`]): the hands with which the judgement makes it.
//! A bid shows its length and the fewest to the most high-card points of
//! those hands, and the judgement makes it only with a hand whose points are
//! among theirs ([`Situation::choose`]).  After our judged bid and a pass,
//! partner weighs passing against raising it up to game: for each of those
//! hands, partner's own part of the count and the bidder's make the pair
//! count of [`super::points_formula::pair`], and the two hands' lengths the
//! fit.  The deals, and so what a bid means, depend on the auction alone,
//! so the robot, partner and the advice all see the same.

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
use std::sync::{Arc, Mutex, OnceLock};

/// How many of partner's hands the judgement weighs against: those of the
/// first deals of the auction.
pub(crate) const DEALT: usize = 200;

/// How many deals of the auction the judgement makes, each giving one of
/// the seat's own hands, by which its bids are read: more than partner's
/// hands, since a bid that only a few hands make is read from those few.
const SEATS: usize = 1000;

/// How many shuffles the judgement tries at most, each in every order of
/// its hands and suits that the calls tell apart ([`deal`]), of which the
/// deals that fit what the calls have shown are kept, which finds a handful
/// even when only one deal in a million fits.
const SHUFFLES: usize = 20_000;

/// How many hands a situation remembers its call for before it forgets
/// them all.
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
/// up to game that no other entry describes.  It deals the auction from a
/// seed of the auction alone, so that partner, replaying the auction, and
/// the advice see what the robot does.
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
    /// A seed of the auction, for dealing it.
    seed: u64,
    /// The call that the judgement makes with each hand asked about so far.
    best: Mutex<HashMap<Cards, Bid>>,
    kind: Kind,
}

/// Which judgement a situation weighs.
#[derive(Debug)]
enum Kind {
    /// The opponents bid last: passing, and so leaving their contract,
    /// against our bids; with the auction's deals and what each of our bids
    /// tells partner, once they are worked out.
    Compete { public: OnceLock<Public>, readings: OnceLock<Vec<(Bid, Arc<Reading>)>> },
    /// Partner's judged bid, made in `bidder`, stands: passing against
    /// raising it.
    Respond { bidder: Arc<Situation> },
}

/// The deals of an auction as anybody can make them ([`Situation::public`]):
/// the values of partner's hand and of the seat's in each.
#[derive(Debug)]
struct Public {
    partners: Vec<HandValuation>,
    seats: Vec<HandValuation>,
    /// The fraction of the deals tried that fit what the calls have shown:
    /// how likely the auction's bounds are, of all deals.  Of the bounds
    /// that the deals fit: when none fit them all, the looser ones that
    /// were dealt instead.
    #[expect(dead_code, reason = "nothing reads it yet")]
    fraction: f64,
}

/// One of the seat's hands in the auction's deals, as partner reads it from
/// a judged bid: its high-card points, its own part of the count in the
/// bid's strain ([`pair::own_points`](super::points_formula::pair::own_points))
/// and its length in the bid's suit (0 at notrump).
#[derive(Clone, Copy, Debug)]
pub(crate) struct Sample {
    pub(crate) hcp: u8,
    pub(crate) own: f64,
    pub(crate) length: u8,
}

/// How a judged bid reads to partner ([`Situation::reading`]).
#[derive(Debug)]
pub(crate) struct Reading {
    /// The seat's hands in the auction's deals with which the judgement
    /// makes the bid; or if it makes it with none of them, all those with
    /// the bid's length, which show nothing more.
    pub(crate) samples: Vec<Sample>,
    /// Whether the judgement makes the bid with any of the hands.
    made: bool,
    /// What the bidder assumed of partner's part of the count in the bid's
    /// strain ([`pair::partner_points`](super::points_formula::pair::partner_points)):
    /// the mean over partner's hands in the deals.
    pub(crate) assumed: f64,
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
            (*history.iter().rev().find(|b| b.is_contract())?, Kind::Compete { public: OnceLock::new(), readings: OnceLock::new() })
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
        Some(Situation { theirs, shown, own, calls, seed: hasher.finish(), best: Mutex::default(), kind })
    }

    /// Partner's hands in the auction's deals ([`Situation::public`]), which
    /// the judgement weighs against; none for a response, which weighs
    /// against the bidder's hands.
    fn partners(&self) -> &[HandValuation] {
        match &self.kind {
            Kind::Compete { .. } => &self.public().partners,
            Kind::Respond { .. } => &[],
        }
    }

    /// Partner's likely high-card points: the mean of partner's hands in the
    /// auction's deals, or in response, of the bidder's hands with which it
    /// makes its bid.
    pub(crate) fn partner_hcp(&self) -> f64 {
        if let Kind::Respond { bidder } = &self.kind {
            let samples = &bidder.reading(self.theirs).samples;
            return samples.iter().map(|s| f64::from(s.hcp)).sum::<f64>() / samples.len().max(1) as f64;
        }
        let partners = self.partners();
        partners.iter().map(|p| f64::from(p.hcp)).sum::<f64>() / partners.len() as f64
    }

    /// Each call that the judgement weighs for `hand`, passing first: our
    /// bids are in suits where the hand has six cards, or where it and
    /// partner's fewest shown make eight, and in notrump.  Its score is the
    /// IMPs it is expected to gain over passing: for each of partner's hands
    /// in the auction's deals, each
    /// contract's tricks are spread as the chances of the points sheet give
    /// them, from none to eleven or more (nine at notrump), ours and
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
        let partners = self.partners();
        partners.iter().map(|p| whole_parts(hand, p, strain, ours).1[part as usize]).sum::<f64>() / partners.len() as f64
    }

    /// [`Situation::weigh`] with the count's `without` part left out, to tell
    /// whether it made the choice.
    pub(crate) fn weigh_without(&self, hand: &Hand, without: Option<Part>) -> Vec<Weighed> {
        match &self.kind {
            Kind::Compete { .. } => self.weigh_over(hand, self.partners(), without, &mut Worked::default()),
            Kind::Respond { bidder } => self.weigh_raises(hand, &bidder.reading(self.theirs)),
        }
    }

    /// [`Situation::weigh_without`] against the opponents, for a hand of
    /// values `mine`, with `partners`: all that the weighing needs of the
    /// hand.  What a pair of hands gives depends only on the counts and fits
    /// of their contract and ours, which come round again and again, so it
    /// is worked out once for each and kept in `worked`.
    fn weigh_over(&self, mine: &HandValuation, partners: &[HandValuation], without: Option<Part>, worked: &mut Worked) -> Vec<Weighed> {
        let share = 1.0 / partners.len() as f64;
        let theirs = self.theirs;
        let doubling = self.opponents_have_shown_strength();
        let mut pass = Weighed { call: Bid::Pass, contract: theirs, chance: 0.0, score: 0.0, count: 0.0 };
        // Each bid weighed, with its place among the calls, which `worked`
        // knows it by.
        let mut bids: Vec<(u64, Weighed)> = (0..)
            .zip(&self.calls)
            .filter(|&(_, &call)| match call {
                Bid::Suit(_, suit) => mine.length[suit] >= self.shortest(suit),
                Bid::NT(_) => true,
                _ => false,
            })
            .map(|(k, &call)| (k, Weighed { call, contract: call, chance: 0.0, score: 0.0, count: 0.0 }))
            .collect();
        let Worked { passed: passed_worked, gains } = worked;
        for partner in partners.iter() {
            // The declaring side's count of a contract in `strain`, and its
            // trumps.
            let count = |ours: bool, strain: Option<Suit>| {
                let (points, parts) = whole_parts(mine, partner, strain, ours);
                let left_out = without.map_or(0.0, |part| parts[part as usize]);
                points + parts.iter().sum::<f64>() - left_out
            };
            let fit = |ours: bool, strain: Option<Suit>| {
                strain.map(|suit| {
                    let our = usize::from(mine.length[suit]) + usize::from(partner.length[suit]);
                    if ours { our } else { 13usize.saturating_sub(our) }
                })
            };
            let their_count = count(false, trump(theirs));
            let their_fit = fit(false, trump(theirs));
            let their = key(their_fit, their_count);
            let (their_made, passed) = passed_worked.entry(their).or_insert_with(|| {
                let passed = passed_outcomes(theirs, &at_least(false, their_fit, their_count));
                // Most outcomes of a contract have no chance at all, as the
                // sheet's chances stop at 1% and 99%, so only the others are
                // scored against each other.
                (made(&passed, theirs), passed.into_iter().filter(|&(q, _)| q > 0.0).collect())
            });
            pass.chance += share * *their_made;
            pass.count += share * their_count;
            // Each strain's count, once for all its levels, the suits by
            // their number and notrump after them.
            let mut by_strain: [Option<f64>; 5] = Default::default();
            for (k, w) in &mut bids {
                let strain = trump(w.call);
                let count = *by_strain[strain.map_or(4, |suit| suit as usize)].get_or_insert_with(|| count(true, strain));
                let our_fit = fit(true, strain);
                let &mut (chance, gain) = gains.entry(*k << 32 | key(our_fit, count) << 16 | their).or_insert_with(|| {
                    let ours = competing_outcomes(w.call, doubling, &at_least(true, our_fit, count));
                    let gain = ours.iter().filter(|&&(p, _)| p > 0.0).flat_map(|&(p, ours)| passed.iter().map(move |&(q, theirs)| p * q * f64::from(imps(ours - theirs)))).sum();
                    (made(&ours, w.call), gain)
                });
                w.chance += share * chance;
                w.score += share * gain;
                w.count += share * count;
            }
        }
        std::iter::once(pass).chain(bids.into_iter().map(|(_, w)| w)).collect()
    }

    /// [`Situation::weigh`] in response to partner's judged bid, the
    /// contract that passing leaves, as `reading` reads it: for each of the
    /// bidder's hands with which the judgement makes the bid, our side's
    /// tricks in its strain are spread as the pair count, both hands' own
    /// parts, and the fit give them, and each raise is scored against
    /// passing on the same tricks.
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
        let share = 1.0 / reading.samples.len() as f64;
        for sample in &reading.samples {
            let count = own + sample.own;
            let fit = strain.map(|suit| usize::from(mine.length[suit]) + usize::from(sample.length));
            let at_least: Vec<f64> = (LEAST..=most + 1)
                .map(|tricks| match tricks {
                    t if t == LEAST => 1.0,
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

    /// The auction as anybody can deal it, knowing only what the calls have
    /// shown, dealt once from a seed of the auction: [`SEATS`] deals of all
    /// four hands or a few more, each fitting what its calls have shown
    /// ([`deal`]), of which it keeps the seat's hand, and partner's in the
    /// first [`DEALT`].  If none fits, the hands fit partner's calls alone,
    /// or if that cannot be done, are random.
    fn public(&self) -> &Public {
        let Kind::Compete { public, .. } = &self.kind else { unreachable!("only a bid against the opponents deals the auction") };
        public.get_or_init(|| {
            let [left, partner, right] = &self.shown;
            let any = (HandValuation::MIN, HandValuation::MAX);
            let mut cards: Vec<Card> = Cards::ALL.into_iter().collect();
            let mut hasher = std::hash::DefaultHasher::new();
            self.seed.hash(&mut hasher);
            let mut rng = rand::rngs::StdRng::seed_from_u64(hasher.finish());
            let (mut partners, mut seats, mut tried) = (Vec::with_capacity(DEALT), Vec::with_capacity(SEATS), 0);
            for bounds in [[partner, right, left, &self.own], [partner, &any, &any, &any], [&any; 4]] {
                if partners.is_empty() {
                    tried = deal(&mut cards, &bounds, SHUFFLES, &mut rng, |hands| {
                        if partners.len() < DEALT {
                            partners.push(hands[0]);
                        }
                        seats.push(hands[3]);
                        seats.len() < SEATS
                    });
                }
            }
            let fraction = seats.len() as f64 / tried as f64;
            Public { partners, seats, fraction }
        })
    }

    /// How `call`, a bid of the judgement's against the opponents, reads:
    /// the seat's hands in the auction's deals ([`Situation::public`]) with
    /// which the judgement, weighing against partner's hands in the same
    /// deals, makes it.  Every bid's reading is worked out at once, the first
    /// time one is asked for.
    pub(crate) fn reading(&self, call: Bid) -> Arc<Reading> {
        self.read(call).expect("a judged bid is one of the calls weighed")
    }

    /// [`Situation::reading`], if `call` is one of the bids weighed.
    fn read(&self, call: Bid) -> Option<Arc<Reading>> {
        let Kind::Compete { readings, .. } = &self.kind else { return None };
        let readings = readings.get_or_init(|| {
            let public = self.public();
            let mut worked = Worked::default();
            let made: Vec<Bid> = public.seats.iter().map(|seat| best_of(&self.weigh_over(seat, &public.partners, None, &mut worked))).collect();
            self.calls
                .iter()
                .filter(|&&call| call != Bid::Pass)
                .map(|&call| {
                    let strain = trump(call);
                    let sample = |seat: &HandValuation| Sample {
                        hcp: seat.hcp,
                        own: whole_count(seat, &HandValuation::MIN, strain, true),
                        length: strain.map_or(0, |suit| seat.length[suit]),
                    };
                    let mut samples: Vec<Sample> = public.seats.iter().zip(&made).filter(|&(_, &m)| m == call).map(|(seat, _)| sample(seat)).collect();
                    let made = !samples.is_empty();
                    if !made {
                        let (least, _) = self.length_bounds(call);
                        samples = public.seats.iter().filter(|seat| !least.exceeds(**seat)).map(sample).collect();
                    }
                    let assumed = public.partners.iter().map(|p| whole_count(&HandValuation::MIN, p, strain, true)).sum::<f64>() / public.partners.len() as f64;
                    (call, Arc::new(Reading { samples, made, assumed }))
                })
                .collect()
        });
        readings.iter().find(|(c, _)| *c == call).map(|(_, reading)| reading.clone())
    }

    /// The fewest and the most high-card points of the hands with which the
    /// judgement makes `call`, a bid against the opponents, in the auction's
    /// deals, if it is one of the bids weighed and there are any.
    fn band(&self, call: Bid) -> Option<(u8, u8)> {
        let reading = self.read(call)?;
        let hcp = reading.samples.iter().map(|s| s.hcp);
        reading.made.then(|| (hcp.clone().min().unwrap(), hcp.max().unwrap()))
    }

    /// The call of the most expected IMPs of those `weighed` for a hand of
    /// `hcp` high-card points that are among those of the hands with which
    /// it makes the bid in the auction's deals ([`Situation::band`]): a bid
    /// means those hands, so the judgement makes it only with a hand that
    /// they describe.
    fn choose(&self, weighed: &[Weighed], hcp: u8) -> Bid {
        let mut weighed: Vec<&Weighed> = weighed.iter().collect();
        weighed.sort_by(|a, b| b.score.total_cmp(&a.score));
        weighed.into_iter().map(|w| w.call).find(|&call| self.band(call).is_none_or(|(least, most)| (least..=most).contains(&hcp))).unwrap_or(Bid::Pass)
    }

    /// The call that the judgement makes with `hand`.
    pub(crate) fn best(&self, hand: &Hand) -> Bid {
        if let Some(&best) = self.best.lock().unwrap().get(&hand.cards) {
            return best;
        }
        let best = self.choose(&self.weigh(hand), hand.hcp);
        let mut remembered = self.best.lock().unwrap();
        if remembered.len() >= REMEMBERED {
            remembered.clear();
        }
        remembered.insert(hand.cards, best);
        best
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
    /// most high-card points of the hands with which the judgement makes it
    /// in the auction's deals ([`Situation::band`]), which it keeps to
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

/// The counts of `values` that stay the same whichever suit is which.
fn whole_counts(values: &HandValuation) -> [u8; 6] {
    [values.hcp, values.lhcp, values.shcp, values.nltc2, values.aces, values.kings]
}

/// The counts of `values` in `suit`, which go with its cards to whichever
/// suit they are moved to.
fn suit_counts(values: &HandValuation, suit: Suit) -> [u8; 4] {
    [values.length[suit], values.hcp_in_suit[suit], values.hcp_outside_suit[suit], values.unprotected_in_suit[suit]]
}

/// Whether each of `counts` lies between those of `min` and `max`.
fn between<const N: usize>(counts: [u8; N], min: [u8; N], max: [u8; N]) -> bool {
    (0..N).all(|k| min[k] <= counts[k] && counts[k] <= max[k])
}

/// How the hand of `values` can fit `bounds` with its suits in any order:
/// for each of its suits, a bit for each suit of the bounds, by the suits'
/// order, that its cards there would fit in; no bits at all if its counts
/// that stay the same whichever suit is which do not fit.  The hand fits
/// with its suits moved by `to` ([`moved`]) when each suit's bit for where
/// it goes is set.
fn fitting(values: &HandValuation, (min, max): &(HandValuation, HandValuation)) -> [u8; 4] {
    if !between(whole_counts(values), whole_counts(min), whole_counts(max)) {
        return [0; 4];
    }
    Suit::ALL.map(|from| {
        let counts = suit_counts(values, from);
        Suit::ALL.into_iter().enumerate().filter(|&(_, to)| between(counts, suit_counts(min, to), suit_counts(max, to))).fold(0, |bits, (k, _)| bits | (1 << k))
    })
}

/// `values` with the cards of each suit moved to the suit that `to` gives
/// it, by the suits' order.
fn moved(values: &HandValuation, to: &[usize; 4]) -> HandValuation {
    let mut moved = *values;
    for (from, &to) in Suit::ALL.into_iter().zip(to) {
        let to = Suit::ALL[to];
        moved.length[to] = values.length[from];
        moved.hcp_in_suit[to] = values.hcp_in_suit[from];
        moved.hcp_outside_suit[to] = values.hcp_outside_suit[from];
        moved.unprotected_in_suit[to] = values.unprotected_in_suit[from];
    }
    moved
}

/// The orders of four things, each giving where each thing goes, but only
/// one of those that differ by swapping places that are `alike`: the one
/// that keeps the things that go to them in order.
fn orders(alike: impl Fn(usize, usize) -> bool) -> Vec<[usize; 4]> {
    let mut orders = Vec::new();
    for n in 0..24 {
        let (mut left, mut order) = (vec![0, 1, 2, 3], [0; 4]);
        let mut rest = n;
        for (k, place) in order.iter_mut().enumerate() {
            *place = left.remove(rest % (4 - k));
            rest /= 4 - k;
        }
        if (0..4).all(|i| (i + 1..4).all(|j| !alike(order[i], order[j]) || order[i] < order[j])) {
            orders.push(order);
        }
    }
    orders
}

/// Deals the pack at random, up to `tries` times, to four hands, and hands
/// each deal in which every hand fits its `bounds` to `keep`, which says
/// whether it wants more.  Each deal is tried in every order of its hands
/// and of its suits, which are deals just as likely, so that one shuffle
/// finds as many deals that fit as it can; but of the orders that differ
/// only by swapping hands, or suits, whose bounds are alike, which cannot
/// change whether a deal fits, only one.  Each hand is valued once, and how
/// it could fit each seat in any order of its suits worked out once
/// ([`fitting`]); the seats that fewest hands could fit are looked at first,
/// so that a shuffle, or an order of its suits, that leaves the hardest seat
/// with no hand is dropped at once.  `keep` is asked whether it wants more
/// once all the orders of a deal have been tried.  Returns how many deals
/// it tried, each order of each shuffle one, those dropped included.
fn deal(cards: &mut [Card], bounds: &[&(HandValuation, HandValuation); 4], tries: usize, rng: &mut impl Rng, mut keep: impl FnMut(&[HandValuation; 4]) -> bool) -> usize {
    debug_assert_eq!(cards.len(), 52);
    let suit_alike = |a: usize, b: usize| {
        let (a, b) = (Suit::ALL[a], Suit::ALL[b]);
        bounds.iter().all(|(min, max)| [min, max].iter().all(|v| suit_counts(v, a) == suit_counts(v, b)))
    };
    let (suit_orders, hand_orders) = (orders(suit_alike), orders(|a, b| bounds[a] == bounds[b]));
    let mut tried = 0;
    for _ in 0..tries {
        tried += suit_orders.len() * hand_orders.len();
        let hands = [draw(cards, 0, rng), draw(cards, 13, rng), draw(cards, 26, rng), cards[39..].iter().fold(Cards::EMPTY, |hand, &card| hand.insert(card))];
        let values = hands.map(|hand| hand.values());
        let fitting: [[[u8; 4]; 4]; 4] = values.map(|v| bounds.map(|b| fitting(&v, b)));
        // How many hands could fit each seat, in some order of their suits.
        let could = |seat: usize| (0..4).filter(|&hand| fitting[hand][seat].iter().all(|&bits| bits != 0)).count();
        let mut seats = [0, 1, 2, 3];
        seats.sort_by_key(|&seat| could(seat));
        if could(seats[0]) == 0 {
            continue;
        }
        let mut wants = true;
        'orders: for to in &suit_orders {
            let mut fit = [[false; 4]; 4];
            for &seat in &seats {
                for hand in 0..4 {
                    fit[hand][seat] = (0..4).all(|from| fitting[hand][seat][from] & (1 << to[from]) != 0);
                }
                if !(0..4).any(|hand| fit[hand][seat]) {
                    continue 'orders;
                }
            }
            for seat_of in &hand_orders {
                if (0..4).all(|hand| fit[hand][seat_of[hand]]) {
                    let mut seated = [HandValuation::MIN; 4];
                    for hand in 0..4 {
                        seated[seat_of[hand]] = moved(&values[hand], to);
                    }
                    wants = keep(&seated) && wants;
                }
            }
        }
        if !wants {
            break;
        }
    }
    tried
}

/// The 13 cards from `from` in `cards`, drawn at random from those at `from`
/// and after by the steps of a Fisher-Yates shuffle, which draw at random
/// whatever order the cards are in, so that `cards` need not be put back.
fn draw(cards: &mut [Card], from: usize, rng: &mut impl Rng) -> Cards {
    (from..from + 13).fold(Cards::EMPTY, |hand, k| {
        // Drawn as a u32, which is drawn alike on every platform, as a usize
        // is not, so that the browser's robot deals as the server does.
        cards.swap(k, rng.gen_range(k as u32..cards.len() as u32) as usize);
        hand.insert(cards[k])
    })
}

/// A contract's fit, none at notrump, and its count, which is in eighths of
/// a point (by [`WEIGHTS`](super::points_formula::WEIGHTS)), as one number
/// of 16 bits for [`Worked`].
fn key(fit: Option<usize>, count: f64) -> u64 {
    let eighths = 8.0 * count;
    debug_assert_eq!(eighths, eighths.round(), "a count of {count} is not in eighths of a point");
    let eighths = (eighths.round() as i64 + 1024) as u64;
    debug_assert!(eighths < 1 << 12);
    (fit.map_or(15, |fit| fit as u64) << 12) | eighths
}

/// What [`Situation::weigh_over`] has worked out from counts and fits, by
/// their [`key`]s.
#[derive(Default)]
struct Worked {
    /// The chance that their contract makes, and its outcomes that have a
    /// chance, by its key.
    passed: HashMap<u64, (f64, Outcomes), Mixed>,
    /// The chance that each of our calls makes and the IMPs it is expected
    /// to gain over passing, by the call's place among the calls, its key
    /// and that of their contract.
    gains: HashMap<u64, (f64, f64), Mixed>,
}

/// The outcomes of a contract, each with its chance: our side's score.
type Outcomes = Vec<(f64, i32)>;

/// Hashes a key of [`Worked`], a number, by mixing its bits with a
/// multiplication or two, since the standard hash took most of the time.
type Mixed = std::hash::BuildHasherDefault<Mixer>;

/// The [`Hasher`] of [`Mixed`].
#[derive(Default)]
struct Mixer(u64);

impl Hasher for Mixer {
    fn finish(&self) -> u64 {
        self.0
    }
    fn write(&mut self, _: &[u8]) {
        unreachable!("only numbers are hashed")
    }
    fn write_u64(&mut self, n: u64) {
        // The finisher of SplitMix64, which spreads every bit over all.
        let n = (n ^ (n >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        let n = (n ^ (n >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        self.0 = n ^ (n >> 31);
    }
}

/// The chances that the declaring side, ours if `ours`, with `fit` trumps
/// (none at notrump), takes at least none to the most tricks and one more,
/// for a count: 1 for none, and 0 above the most.
fn at_least(ours: bool, fit: Option<usize>, count: f64) -> Vec<f64> {
    let most = if fit.is_some() { 11 } else { 9 };
    (LEAST..=most + 1)
        .map(|tricks| match tricks {
            t if t == LEAST => 1.0,
            t if t > most => 0.0,
            t => chance_at(Counting::Whole, Play::Real, ours, fit, t, count).unwrap_or(0.0),
        })
        .collect()
}

/// The fewest tricks that the outcomes of a contract tell apart: none.
const LEAST: usize = 0;

/// Our side's scores of `contract`, declared by our side if `ours`, with
/// their chances, from the chances of taking at least each number of tricks
/// from [`LEAST`].
fn outcomes(contract: Bid, ours: bool, at_least: &[f64]) -> Vec<(f64, i32)> {
    let (level, strain) = (contract.level().unwrap(), trump(contract));
    (0..at_least.len() - 1)
        .map(|i| {
            let points = score(level, strain, false, i + LEAST);
            (at_least[i] - at_least[i + 1], if ours { points } else { -points })
        })
        .collect()
}

/// Our side's scores of the opponents' `contract`, which passing leaves,
/// with their chances, from the chances that they take at least each number
/// of tricks from [`LEAST`]: its overtricks do not count, since the opponents
/// would show the strength that takes them by bidding on, and the judgement
/// weighs again when they do.
fn passed_outcomes(contract: Bid, at_least: &[f64]) -> Vec<(f64, i32)> {
    let (level, strain) = (contract.level().unwrap(), trump(contract));
    (0..at_least.len() - 1).map(|i| (at_least[i] - at_least[i + 1], -score(level, strain, false, (i + LEAST).min(level + 6)))).collect()
}

/// Our side's scores of our `contract`, with their chances, from the
/// chances that we take at least each number of tricks from [`LEAST`]: doubled
/// when it fails, if it is a game and `doubling`, since opponents who have
/// shown strength double a game that they expect to beat, and a contract
/// below game is doubled for takeout.
fn competing_outcomes(contract: Bid, doubling: bool, at_least: &[f64]) -> Vec<(f64, i32)> {
    let (level, strain) = (contract.level().unwrap(), trump(contract));
    let doubled = doubling && level + 6 >= game_tricks(strain);
    (0..at_least.len() - 1).map(|i| (at_least[i] - at_least[i + 1], score(level, strain, doubled && i + LEAST < level + 6, i + LEAST))).collect()
}

/// The chance that `contract` makes, of `outcomes`.
fn made(outcomes: &[(f64, i32)], contract: Bid) -> f64 {
    let need = contract.level().unwrap() + 6;
    outcomes[need - LEAST..].iter().map(|(p, _)| p).sum()
}

#[cfg(test)]
mod tests;
