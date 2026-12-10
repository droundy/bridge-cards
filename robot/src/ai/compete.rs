//! Judgement: in an auction where the last contract stands, whether the
//! opponents bid it or partner did and the opponent on the right has passed,
//! a table's `Judged` entry weighs passing, which leaves that contract,
//! against each natural bid in a suit or notrump up to game that nothing
//! else in the table describes, by the chances of the points formula
//! ([`super::points_formula`]), and fits the hand with which its call is the
//! best ([`Situation`]).  When partner's last bid forces, it does not pass:
//! it weighs only games, and when it would rather pass, it leaves the call
//! to the rest of the table, but when nothing there fits, it makes the best
//! of its bids ([`Situation::forced_bid`]).
//!
//! For the hand that the seat holds, the judgement deals partner's hand
//! [`DEALT`] times from the cards that the seat does not hold, each fitting
//! what the calls have shown of the three hands that it cannot see
//! ([`Situation::partners`]).  Each contract's tricks are spread as the
//! chances of the points sheet give them for the seat's hand and each of
//! partner's, and a call's score is the IMPs it is expected to gain over passing,
//! averaged over partner's hands, each contract as if it were the last.  The
//! opponents' contract counts without its overtricks, since strength that
//! takes them would be shown by bidding on, and the judgement weighs again
//! when it is.  Partner's contract counts with them, and when a bid is in
//! its strain, the two contracts take the same tricks.  A game
//! of ours that fails is scored doubled once the opponents have shown any
//! strength, and nothing else is doubled.  Partner's further calls, the
//! opponents' and slams are left out.
//!
//! What each bid means is read from the auction dealt once, as anybody can,
//! knowing none of the seat's cards ([`Situation::public`]): [`SEATS`] deals
//! of all four hands, each fitting what the calls have shown of each.  The
//! seat's hands in those deals, each weighed against partner's hands in the
//! first [`DEALT`] of them, say what each bid means
//! ([`Situation::samples`]): the hands with which the judgement makes it.
//! A bid shows its length and the fewest to the most high-card points of
//! those hands, and the judgement makes it only with a hand whose points are
//! among theirs ([`Situation::choose`]).  After our judged bid and a pass,
//! partner weighs passing against raising it up to game: for each of those
//! hands, partner's own part of the count and the bidder's make the pair
//! count of [`super::points_formula::pair`], and the two hands' lengths the
//! fit.  Those deals, and so what a bid means, depend on the auction alone,
//! so the robot, partner and the advice all read a bid the same way.

pub(crate) use super::points_formula::Part;
use invites::{Invites, Responses};
use super::dealing::{deal, deal_three};
use super::knowledge::{imps, score};
use super::points_formula::pair::{own_part, pair_chance, partner_part};
use super::points_formula::{chance_at, game_tricks, whole_parts, Counting, Play};
use super::rules::trump;
use super::{Convention, Forcing, Hand};
use crate::{bid_follows, Bid};
use bridge_deck::{Card, Cards, HandValuation, Suit};
use rand::SeedableRng;
use std::collections::HashMap;
use std::hash::{Hash, Hasher};
use std::sync::{Arc, Mutex, OnceLock};

/// How many of partner's hands the judgement weighs against: those dealt
/// from the cards that the seat does not hold, or in reading a bid, those of
/// the first deals of the auction.
const DEALT: usize = 200;

/// How many deals of the auction the judgement makes, each giving one of
/// the seat's own hands, by which its bids are read: more than partner's
/// hands, since a bid that only a few hands make is read from those few.
const SEATS: usize = 1000;

/// How many shuffles the judgement tries at most, each in every order of
/// its hands and suits that the calls tell apart ([`deal`]), of which the
/// deals that fit what the calls have shown are kept, which finds a handful
/// even when only one deal in a million fits.
const SHUFFLES: usize = 20_000;

/// How many deals the judgement tries for each of partner's hands that it
/// wants for a hand that the seat holds, at most, of which those that fit
/// what the calls have shown are kept: 20,000 in all, a few milliseconds,
/// which finds a handful even when only one deal in a few thousand fits.
const ATTEMPTS: usize = 100;

/// How many hands a situation remembers its call, and partner's hands, for
/// before it forgets them all.
const REMEMBERED: usize = 1000;

/// How many times the judgement reads its bids again and lets partner
/// answer them by that reading at most, when partner answers by the
/// judgement ([`Invites::Fixed`]).
const ROUNDS: usize = 6;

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

impl Weighed {
    /// `call`, leaving `contract`, with nothing yet counted.
    fn new(call: Bid, contract: Bid) -> Weighed {
        Weighed { call, contract, chance: 0.0, score: 0.0, count: 0.0 }
    }

    /// Counts `share` of one hand's `chance`, `score` and `count` into the
    /// means.
    fn add(&mut self, share: f64, chance: f64, score: f64, count: f64) {
        self.chance += share * chance;
        self.score += share * score;
        self.count += share * count;
    }
}

/// What the judgement, as a table's entry makes it ([`Convention::Judging`]),
/// knows of the auction, worked out once for it: the contract that passing
/// leaves, what the calls have shown of the four hands, and the calls that
/// it weighs, passing and each legal bid up to game that no other entry
/// describes: in a suit or notrump, or in response to partner's judged bid,
/// its raises.  It deals from a seed of the auction
/// (and for the seat's own hand, of the hand too), so that partner,
/// replaying the auction, and the advice see what the robot does.
#[derive(Debug)]
pub struct Situation {
    /// The contract that passing leaves: the opponents', or partner's.
    standing: Bid,
    /// Whether `standing` is partner's.
    ours: bool,
    /// Whether the judgement may pass: not when partner's bid forces, nor
    /// when the pass would end the auction ([`weighs`]).
    passable: bool,
    /// Whether partner's bid forces the seat to bid ([`forced`]), so that
    /// the judgement chooses only whether to bid a game, and makes the best
    /// of its bids as the table's last resort.
    forced: bool,
    /// How the judgement expects partner to answer a bid below game.
    invites: Invites,
    /// The least and the most that the calls have shown of the hands on the
    /// left, partner's, on the right and the seat's own.
    shown: [(HandValuation, HandValuation); 4],
    calls: Vec<Bid>,
    /// EXPERIMENT: the suits that our side has bid.
    bid_by_us: [bool; 4],
    /// A seed of the auction, for dealing it.
    seed: u64,
    /// The call that the judgement makes with each hand asked about so far.
    best: Mutex<HashMap<Cards, Bid>>,
    /// Partner's hands dealt from the cards that each hand asked about so
    /// far does not hold ([`Situation::partners`]).
    dealt: Mutex<HashMap<Cards, Arc<Vec<HandValuation>>>>,
    kind: Kind,
}

/// Which judgement a situation weighs.
#[derive(Debug)]
enum Kind {
    /// Passing, and so leaving the last contract, the opponents' or
    /// partner's, against our bids, for partner's hands dealt to fit the
    /// auction; with the auction's deals and the call that the
    /// judgement makes with each of the seat's hands in them, once they are
    /// worked out.
    Compete { public: OnceLock<Public>, settled: OnceLock<Settled> },
    /// Partner's judged bid, made in `bidder`, stands: passing against
    /// raising it, for the hands with which partner made it.
    Respond { bidder: Arc<Situation> },
}

/// What the judgement has settled for an auction, worked out once from its
/// deals: how partner answers each of our bids below game
/// ([`invites`]), and the call that the judgement makes with each of the
/// seat's hands in the deals, which is what the bids show.
#[derive(Debug)]
struct Settled {
    responses: Responses,
    chosen: Vec<Bid>,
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
/// a judged bid ([`Situation::samples`]): its high-card points, its own part
/// of the count in the bid's strain
/// ([`pair::own_points`](super::points_formula::pair::own_points)) and its
/// length in the bid's suit (0 at notrump).
#[derive(Clone, Copy, Debug)]
struct Sample {
    hcp: u8,
    own: f64,
    length: u8,
}

/// Whether the judgement weighs the calls after `history`, and if so,
/// whether the contract that passing leaves is ours: the last contract is no
/// higher than game, nobody has doubled it, and our side has not redoubled,
/// after which the table's doubles for penalty, which the judgement does not
/// know, are what to weigh.  The contract is the opponents', or partner's
/// with the opponent on the right passing.
fn judges(history: &[Bid]) -> Option<bool> {
    let n = history.len();
    if history.iter().enumerate().any(|(i, &b)| b == Bid::Redouble && (n - i).is_multiple_of(2)) {
        return None;
    }
    let last = history.iter().rposition(|b| b.is_contract())?;
    (history[last + 1..].iter().all(|&b| b == Bid::Pass) && up_to_game(history[last])).then_some((n - last).is_multiple_of(2))
}

/// Whether the judgement judges the last of `bids`: a bid in a suit or in
/// notrump up to game, after an auction that it weighs ([`judges`]).  No
/// natural entry describes such a bid, as the judgement's `Judged` entry is
/// its default or, where that leaves the bid out, nothing is.
pub(crate) fn judges_call(bids: &[Bid]) -> bool {
    bids.split_last().is_some_and(|(&call, history)| up_to_game(call) && judges(history).is_some())
}

/// Whether partner's contract, which stands after `history`, forces the seat
/// to bid: partner's last bid forces, or our side has forced to game and
/// the contract is below it.
fn forced(table: &Convention, history: &[Bid]) -> bool {
    table.check_forcing(&history[..history.len() - 1]) >= Forcing::Forcing || table.game_forced_after(history)
}

/// Whether `bid` is a game: 3NT, four of a major or five of a minor.
fn is_game(bid: Bid) -> bool {
    bid.level().is_some_and(|level| level + 6 == game_tricks(trump(bid)))
}

/// Whether `bid` is a bid in a suit or notrump up to game.
fn up_to_game(bid: Bid) -> bool {
    bid.level().is_some_and(|level| level + 6 <= game_tricks(trump(bid)))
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
    if !up_to_game(call) || is_game(call) {
        return None;
    }
    match table.refine(&history[..n - 1])? {
        Convention::Judging { situation, .. } if matches!(situation.kind, Kind::Compete { .. }) => Some((call, situation)),
        _ => None,
    }
}

/// Whether the judgement weighs the last of `bids`: a legal call after an
/// auction that it weighs ([`judges`]), except the pass that would end the
/// auction and a pass of partner's bid when it forces ([`forced`]); and in
/// response to partner's judged bid, only passing and raising it in its
/// strain.  It still weighs its bids against passing where it may not pass,
/// and when it would rather pass, it bids only a game that makes more often
/// than not, and otherwise leaves the call to the table's other entries
/// ([`Situation::decide`]); but over partner's forcing bid, when none of
/// those fits, it makes the best of its bids ([`Situation::forced_bid`]).
pub(crate) fn weighs(table: &Convention, bids: &[Bid]) -> bool {
    let Some((&call, history)) = bids.split_last() else { return false };
    if !bid_follows(history, call) {
        return false;
    }
    match judges(history) {
        None => false,
        Some(false) => !(call == Bid::Pass && passes_out(history)),
        Some(true) if call == Bid::Pass => !forced(table, history),
        Some(true) if responding(table, history).is_some() => call.same_suit(history[history.len() - 2]),
        Some(true) => true,
    }
}

/// Whether a pass after `history` would end the auction.  The judgement
/// does not take that pass for its own: it knows no doubles, and the table's
/// last resort there may be one.
fn passes_out(history: &[Bid]) -> bool {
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
        let ours = judges(history)?;
        let forced = ours && forced(table, history);
        let passable = if ours { !forced } else { !passes_out(history) };
        let (standing, kind) = match if ours { responding(table, history) } else { None } {
            Some((bid, bidder)) => (bid, Kind::Respond { bidder }),
            None => (*history.iter().rev().find(|b| b.is_contract())?, Kind::Compete { public: OnceLock::new(), settled: OnceLock::new() }),
        };
        // The hands on the left, partner's, on the right and the seat's own
        // called 3, 2, 1 and 4 calls before the seat.
        let shown = [3, 2, 1, 0].map(|back| table.shown_bounds(history, back));
        let calls = std::iter::once(Bid::Pass)
            .chain(calls.into_iter().filter(|&b| up_to_game(b)))
            .collect();
        let mut hasher = std::hash::DefaultHasher::new();
        format!("{history:?}").hash(&mut hasher);
        let mut bid_by_us = [false; 4];
        for call in history.iter().rev().skip(1).step_by(2) {
            if let Bid::Suit(_, suit) = call {
                bid_by_us[*suit as usize] = true;
            }
        }
        Some(Situation { bid_by_us, standing, ours, passable, forced, invites: Invites::current(), shown, calls, seed: hasher.finish(), best: Mutex::default(), dealt: Mutex::default(), kind })
    }

    /// Partner's likely high-card points when the seat holds `hand`: the
    /// mean of partner's hands dealt from the cards it does not hold
    /// ([`Situation::partners`]), or in response, of the bidder's hands with
    /// which it makes its bid.
    pub(crate) fn partner_hcp(&self, hand: &Hand) -> f64 {
        let hcp: Vec<u8> = match &self.kind {
            Kind::Compete { .. } => self.partners(hand.cards).iter().map(|p| p.hcp).collect(),
            Kind::Respond { bidder } => bidder.samples(self.standing).iter().map(|s| s.hcp).collect(),
        };
        hcp.iter().map(|&h| f64::from(h)).sum::<f64>() / hcp.len().max(1) as f64
    }

    /// Each call that the judgement weighs for `hand`, passing first, with
    /// the IMPs it is expected to gain over passing.  Against the opponents
    /// ([`Situation::weigh_over`]), our bids are those it may make by their
    /// length ([`Situation::length_bounds`]): in notrump, and in suits where
    /// the hand has six cards, or where it and partner's fewest shown make
    /// eight; for each of partner's hands dealt from the cards that the hand
    /// does not hold ([`Situation::partners`]), each
    /// contract's tricks are spread as the chances of the points sheet give
    /// them, from none to eleven or more (nine at notrump), ours and theirs
    /// apart, and the chances, scores and counts are the means over
    /// partner's hands.  In response to partner's judged bid, it weighs
    /// raising it ([`Situation::weigh_raises`]).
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
        let partners = self.partners(hand.cards);
        partners.iter().map(|p| whole_parts(hand, p, strain, ours).1[part as usize]).sum::<f64>() / partners.len() as f64
    }

    /// [`Situation::weigh`] with the count's `without` part left out, to tell
    /// whether it made the choice.
    pub(crate) fn weigh_without(&self, hand: &Hand, without: Option<Part>) -> Vec<Weighed> {
        match &self.kind {
            Kind::Compete { .. } => self.weigh_over(hand, &self.partners(hand.cards), without, &mut Worked::default(), self.responses_in_use()),
            Kind::Respond { bidder } => match bidder.median_answer(self.standing) {
                Some((strain, threshold, game)) => self.weigh_median(hand, strain, threshold, game),
                None => self.weigh_raises(hand, &bidder.samples(self.standing)),
            },
        }
    }

    /// [`Situation::weigh_without`] where the seat competes, for a hand of
    /// values `mine`, all that the weighing needs of the hand, against
    /// `partners`.  What a pair of hands gives
    /// depends only on the counts and fits of the standing contract and ours, which
    /// come round again and again, so it is worked out once for each and
    /// kept in `worked`.
    fn weigh_over(&self, mine: &HandValuation, partners: &[HandValuation], without: Option<Part>, worked: &mut Worked, responses: Option<&Responses>) -> Vec<Weighed> {
        let share = 1.0 / partners.len() as f64;
        let (standing, ours) = (self.standing, self.ours);
        let doubling = self.opponents_have_shown_strength();
        let mut pass = Weighed::new(Bid::Pass, standing);
        let mut bids: Vec<Weighed> = self
            .calls
            .iter()
            .filter(|&&call| call != Bid::Pass && {
                let (min, max) = self.length_bounds(call);
                mine.within(min, max)
            })
            .map(|&call| Weighed::new(call, call))
            .collect();
        let Worked { passed: passed_worked, gains } = worked;
        for partner in partners.iter() {
            // The declaring side's count of a contract in `strain`.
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
            let standing_count = count(ours, trump(standing));
            let standing_fit = fit(ours, trump(standing));
            let standing_key = key(standing_fit, standing_count);
            let (standing_made, passed) = passed_worked.entry(standing_key).or_insert_with(|| {
                let chances = at_least(standing_fit, |t| chance_at(Counting::Whole, Play::Real, ours, standing_fit, t, standing_count));
                let passed = if ours { competing_outcomes(standing, doubling, &chances) } else { passed_outcomes(standing, &chances) };
                // Most outcomes of a contract have no chance at all, as the
                // sheet's chances reach 0% and 100% eight points either side
                // of a threshold, so only the others are scored against each
                // other.
                (made(&passed, standing), passed.into_iter().filter(|&(q, _)| q > 0.0).collect())
            });
            pass.add(share, *standing_made, if ours { -charge(standing, *standing_made) } else { 0.0 }, standing_count);
            // Each strain's count, once for all its levels, the suits by
            // their number and notrump after them.
            let mut by_strain: [Option<f64>; 5] = Default::default();
            for w in &mut bids {
                let strain = trump(w.call);
                let count = *by_strain[strain.map_or(4, |suit| suit as usize)].get_or_insert_with(|| count(true, strain));
                let our_fit = fit(true, strain);
                let mut evaluate = |call: Bid| {
                    let &mut (chance, gain) = gains.entry(call_key(call) << 32 | key(our_fit, count) << 16 | standing_key).or_insert_with(|| {
                        let chances = at_least(our_fit, |t| chance_at(Counting::Whole, Play::Real, true, our_fit, t, count));
                        let bid = competing_outcomes(call, doubling, &chances);
                        let gain = if ours && trump(call) == trump(standing) {
                            // In the strain of partner's contract, the two
                            // contracts take the same tricks.
                            let passed = competing_outcomes(standing, doubling, &chances);
                            bid.iter().zip(&passed).map(|(&(p, bid), &(_, passed))| p * f64::from(imps(bid - passed))).sum()
                        } else {
                            bid.iter().filter(|&&(p, _)| p > 0.0).flat_map(|&(p, bid)| passed.iter().map(move |&(q, passed)| p * q * f64::from(imps(bid - passed)))).sum()
                        };
                        (made(&bid, call), gain)
                    });
                    (chance, gain)
                };
                // A bid below game is what partner makes of it: the game
                // or another raise of it, or the bid itself.
                let end = responses.and_then(|r| r.get(w.call)).map_or(w.call, |raise| raise.contract(w.call, partner));
                let (chance, gain) = evaluate(end);
                w.add(share, chance, gain - charge(end, chance), count);
            }
        }
        std::iter::once(pass).chain(bids).collect()
    }

    /// [`Situation::weigh`] in response to partner's judged bid, the
    /// contract that passing leaves, as partner's `samples` read it
    /// ([`Situation::samples`]): for each of the
    /// bidder's hands with which the judgement makes the bid, our side's
    /// tricks in its strain are spread as the pair count, both hands' own
    /// parts, and the fit give them, and each raise is scored against
    /// passing on the same tricks, with a game that fails doubled once the
    /// opponents have shown strength, as against them.
    fn weigh_raises(&self, mine: &HandValuation, samples: &[Sample]) -> Vec<Weighed> {
        let strain = trump(self.standing);
        let raises: Vec<Bid> = self.calls.iter().copied().filter(|&call| call != Bid::Pass && trump(call) == strain).collect();
        let share = 1.0 / samples.len() as f64;
        let samples: Vec<(Sample, f64)> = samples.iter().map(|&sample| (sample, share)).collect();
        let length = strain.map_or(0, |suit| mine.length[suit]);
        weigh_response(self.standing, &raises, self.opponents_have_shown_strength(), own_part(mine, strain), length, &samples)
    }

    /// Partner's bid that the seat responds to, if it does.
    #[cfg(test)]
    pub(crate) fn responding_to(&self) -> Option<Bid> {
        matches!(self.kind, Kind::Respond { .. }).then_some(self.standing)
    }

    /// Whether partner's bid forces the seat to bid.
    #[cfg(any(test, feature = "benchmarks"))]
    pub(crate) fn is_forced(&self) -> bool {
        self.forced
    }

    /// Whether the contract that passing leaves is partner's.
    pub(crate) fn standing_is_ours(&self) -> bool {
        self.ours
    }

    /// When the seat responds to partner's judged bid, what partner assumed
    /// of the seat's part of the count in the bid's strain, and what `hand`
    /// has ([`pair::partner_points`](super::points_formula::pair::partner_points)).
    pub(crate) fn assumed(&self, hand: &HandValuation) -> Option<(f64, f64)> {
        let Kind::Respond { bidder } = &self.kind else { return None };
        let strain = trump(self.standing);
        let partners = &bidder.public().partners;
        let assumed = partners.iter().map(|p| partner_part(p, strain)).sum::<f64>() / partners.len() as f64;
        Some((assumed, partner_part(hand, strain)))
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
            let [left, partner, right, own] = &self.shown;
            let any = (HandValuation::MIN, HandValuation::MAX);
            let mut cards: Vec<Card> = Cards::ALL.into_iter().collect();
            let mut hasher = std::hash::DefaultHasher::new();
            self.seed.hash(&mut hasher);
            let mut rng = rand::rngs::StdRng::seed_from_u64(hasher.finish());
            let (mut partners, mut seats, mut tried) = (Vec::with_capacity(DEALT), Vec::with_capacity(SEATS), 0);
            for bounds in [[partner, right, left, own], [partner, &any, &any, &any], [&any; 4]] {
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

    /// The values of [`DEALT`] of partner's hands when the seat holds
    /// `held`, remembered: the cards that it does not hold are dealt to the
    /// other three hands at random, from a seed of the auction and the hand,
    /// and the deal is kept if each fits what its calls have shown
    /// ([`deal_three`]), so that partner's hands never hold the seat's cards.
    /// After [`DEALT`] × [`ATTEMPTS`] tries it keeps however many fit; if none
    /// do, the calls are as good as impossible with the seat's hand, and
    /// partner's hands are dealt to fit partner's calls alone, or if that
    /// cannot be done either, at random.
    fn partners(&self, held: Cards) -> Arc<Vec<HandValuation>> {
        if let Some(partners) = self.dealt.lock().unwrap().get(&held) {
            return partners.clone();
        }
        let [left, partner, right, _] = &self.shown;
        let any = (HandValuation::MIN, HandValuation::MAX);
        let mut hasher = std::hash::DefaultHasher::new();
        (self.seed, held).hash(&mut hasher);
        let mut rng = rand::rngs::StdRng::seed_from_u64(hasher.finish());
        let mut cards: Vec<Card> = (Cards::ALL - held).into_iter().collect();
        let mut partners = Vec::new();
        for bounds in [[partner, right, left], [partner, &any, &any], [&any; 3]] {
            if partners.is_empty() {
                partners = deal_three(&mut cards, bounds, DEALT, DEALT * ATTEMPTS, &mut rng);
            }
        }
        let partners = Arc::new(partners);
        let mut remembered = self.dealt.lock().unwrap();
        if remembered.len() >= REMEMBERED {
            remembered.clear();
        }
        remembered.insert(held, partners.clone());
        partners
    }

    /// What the judgement has settled for the auction ([`Settled`]), worked
    /// out the first time it is asked for.  Its choices are the call that
    /// the judgement, weighing against partner's hands in the auction's
    /// deals, makes with each of the seat's hands in them
    /// ([`Situation::public`]).
    fn settled(&self) -> &Settled {
        let Kind::Compete { settled, .. } = &self.kind else { unreachable!("only a bid against the opponents is read by the hands that make it") };
        settled.get_or_init(|| {
            let mut worked = Worked::default();
            let public = self.public();
            let mut choose = |responses: Option<&Responses>| -> Vec<Bid> {
                public
                    .seats
                    .iter()
                    .map(|seat| {
                        let weighed = self.weigh_over(seat, &public.partners, None, &mut worked, responses);
                        // Over partner's forcing bid, a hand with which the
                        // judgement would pass may make its last resort,
                        // which the bid then shows too.
                        match self.decide(&weighed, |_| true) {
                            Bid::Pass if self.forced => self.last_resort(&weighed, |_| true).unwrap_or(Bid::Pass),
                            call => call,
                        }
                    })
                    .collect()
            };
            let trace = std::env::var_os("JUDGED_TRACE").is_some();
            match self.invites {
                Invites::Off => Settled { responses: Responses::default(), chosen: choose(None) },
                Invites::Median(quantile) => {
                    let responses = self.median_responses(quantile);
                    let chosen = choose(Some(&responses));
                    Settled { responses, chosen }
                }
                Invites::Fixed => {
                    // Partner answers a bid by the hands that make it, and
                    // so which hands make it moves, until it settles.
                    let mut chosen = choose(None);
                    let mut responses = Responses::default();
                    for round in 1..=ROUNDS {
                        let next = self.partner_responses(&chosen);
                        let after = choose(Some(&next));
                        let changed = chosen.iter().zip(&after).filter(|(a, b)| a != b).count();
                        if trace {
                            eprintln!("round {round}: {changed} of {} hands change their call", after.len());
                        }
                        (responses, chosen) = (next, after);
                        if changed * 100 <= chosen.len() {
                            break;
                        }
                    }
                    Settled { responses, chosen }
                }
            }
        })
    }

    /// The responses to use in weighing a call: none where invitations are
    /// off.
    fn responses_in_use(&self) -> Option<&Responses> {
        (self.invites != Invites::Off).then(|| &self.settled().responses)
    }

    /// The call that the judgement makes with each of the seat's hands in
    /// the auction's deals.
    fn chosen(&self) -> &[Bid] {
        &self.settled().chosen
    }

    /// The seat's hands in the auction's deals with which the judgement
    /// makes `call` ([`Situation::chosen`]).
    fn making(&self, call: Bid) -> impl Iterator<Item = &HandValuation> {
        self.public().seats.iter().zip(self.chosen()).filter(move |&(_, &c)| c == call).map(|(seat, _)| seat)
    }

    /// How `call`, a bid of the judgement's against the opponents, reads to
    /// partner: the seat's hands in the auction's deals with which the
    /// judgement makes it; or if it makes it with none of them, all those
    /// with the bid's length, which show nothing more.
    fn samples(&self, call: Bid) -> Vec<Sample> {
        self.samples_from(self.chosen(), call)
    }

    /// [`Situation::samples`] when the hands make the calls in `chosen`.
    fn samples_from(&self, chosen: &[Bid], call: Bid) -> Vec<Sample> {
        let strain = trump(call);
        let sample = |seat: &HandValuation| Sample { hcp: seat.hcp, own: own_part(seat, strain), length: strain.map_or(0, |suit| seat.length[suit]) };
        let samples: Vec<Sample> = self.public().seats.iter().zip(chosen).filter(|&(_, &c)| c == call).map(|(seat, _)| sample(seat)).collect();
        if !samples.is_empty() {
            return samples;
        }
        let (least, _) = self.length_bounds(call);
        self.public().seats.iter().filter(|seat| !least.exceeds(**seat)).map(sample).collect()
    }

    /// The fewest and the most high-card points of the hands with which the
    /// judgement makes `call`, a bid against the opponents, in the auction's
    /// deals, if it is one of the bids weighed and there are any.  Where the
    /// judgement may not pass, a game has no most; and over partner's
    /// forcing bid, of the bids below game, the last resort, that of the
    /// weakest hands in the deals has no least, and that of the strongest no
    /// most.  A pass
    /// shows nothing, so it is answered without working out the deals.
    fn band(&self, call: Bid) -> Option<(u8, u8)> {
        if call == Bid::Pass || !matches!(self.kind, Kind::Compete { .. }) || !self.calls.contains(&call) {
            return None;
        }
        let hcp: Vec<u8> = self.making(call).map(|seat| seat.hcp).collect();
        let (mut least, mut most) = (*hcp.iter().min()?, *hcp.iter().max()?);
        if self.forced && !is_game(call) {
            // Every hand that comes to the last resort makes one of them, so
            // a hand weaker or stronger than any in the deals makes the bid
            // of the weakest or the strongest of them.
            let seats = &self.public().seats;
            if seats.iter().all(|seat| seat.hcp >= least) {
                least = HandValuation::MIN.hcp;
            }
            if seats.iter().all(|seat| seat.hcp <= most) {
                most = HandValuation::MAX.hcp;
            }
        } else if !self.passable && is_game(call) {
            // A game that it bids with some hands it bids with any stronger
            // one too.
            most = HandValuation::MAX.hcp;
        }
        Some((least, most))
    }

    /// The call of the most expected IMPs of those `weighed` for a hand of
    /// `hcp` high-card points that are among those of the hands with which
    /// it makes the bid in the auction's deals ([`Situation::band`]): a bid
    /// means those hands, so the judgement makes it only with a hand that
    /// they describe.
    fn choose(&self, weighed: &[Weighed], hcp: u8) -> Bid {
        self.decide(weighed, |call| self.band(call).is_none_or(|(least, most)| (least..=most).contains(&hcp)))
    }

    /// The call of the most expected IMPs of those `weighed` that are
    /// `allowed`; but when that is a pass that the judgement may not make,
    /// the game of the most that makes more often than not, if there is
    /// one, and otherwise a pass, which leaves the call to the table.  Over
    /// partner's forcing bid, it chooses only whether to bid a game: its
    /// other bids are the table's last resort ([`Situation::forced_bid`]).
    fn decide(&self, weighed: &[Weighed], allowed: impl Fn(Bid) -> bool) -> Bid {
        let mut weighed: Vec<&Weighed> = weighed.iter().filter(|w| !self.forced || w.call == Bid::Pass || is_game(w.call)).collect();
        weighed.sort_by(|a, b| b.score.total_cmp(&a.score));
        // Whether a call is allowed is asked only as far as needed, as
        // [`Situation::band`] works out the auction's deals.
        match weighed.iter().find(|w| allowed(w.call)) {
            Some(w) if w.call != Bid::Pass || self.passable => w.call,
            _ => weighed.iter().find(|w| is_game(w.call) && w.chance > 0.5 && allowed(w.call)).map_or(Bid::Pass, |w| w.call),
        }
    }

    /// The bid of the most expected IMPs of those `weighed` below game, or
    /// if it weighs none, of the games, which it has already chosen not to
    /// bid ([`Situation::decide`]); of the `allowed` ones if any is, or
    /// `None` if it weighs no bid.
    fn last_resort(&self, weighed: &[Weighed], allowed: impl Fn(Bid) -> bool) -> Option<Bid> {
        let bids = || weighed.iter().filter(|w| w.call != Bid::Pass);
        let mut bids: Vec<&Weighed> = if bids().any(|w| !is_game(w.call)) { bids().filter(|w| !is_game(w.call)).collect() } else { bids().collect() };
        bids.sort_by(|a, b| b.score.total_cmp(&a.score));
        bids.iter().find(|w| allowed(w.call)).or(bids.first()).map(|w| w.call)
    }

    /// Over partner's forcing bid, the bid that the judgement makes with
    /// `hand` when nothing in the table fits, so as not to pass: the best of
    /// all the bids that it weighs, keeping to what they show
    /// ([`Situation::band`]) if any does.  `None` where partner's bid does
    /// not force, or the judgement weighs no bid.
    pub(crate) fn forced_bid(&self, hand: &Hand) -> Option<Bid> {
        if !self.forced {
            return None;
        }
        self.last_resort(&self.weigh(hand), |call| self.band(call).is_none_or(|(least, most)| (least..=most).contains(&hand.hcp)))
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
        let (partners, mut worked) = (self.partners(hand.cards), Worked::default());
        Part::ALL
            .into_iter()
            .filter_map(|part| {
                let instead = self.choose(&self.weigh_over(hand, &partners, Some(part), &mut worked, self.responses_in_use()), hand.hcp);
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

/// Passing `standing`, partner's bid in a strain, against each of `raises` of
/// it, for a hand with `own` as its part of the count and `length` trumps
/// (0 at notrump), against the `samples` of the hands with which partner
/// bid it, each with its share: the means, over them, of the chance that
/// each makes and the IMPs it gains over passing on the same tricks.
fn weigh_response(standing: Bid, raises: &[Bid], doubling: bool, own: f64, length: u8, samples: &[(Sample, f64)]) -> Vec<Weighed> {
    let strain = trump(standing);
    let mut pass = Weighed::new(Bid::Pass, standing);
    let mut bids: Vec<Weighed> = raises.iter().map(|&call| Weighed::new(call, call)).collect();
    for &(sample, share) in samples {
        let count = own + sample.own;
        let fit = strain.map(|_| usize::from(length) + usize::from(sample.length));
        let chances = at_least(fit, |t| pair_chance(Play::Real, fit, t, count));
        let passed = competing_outcomes(standing, doubling, &chances);
        let stands = made(&passed, standing);
        pass.add(share, stands, -charge(standing, stands), count);
        for w in &mut bids {
            let raised = competing_outcomes(w.call, doubling, &chances);
            let gain: f64 = raised.iter().zip(&passed).map(|(&(p, raised), &(_, passed))| p * f64::from(imps(raised - passed))).sum();
            let chance = made(&raised, w.call);
            w.add(share, chance, gain - charge(w.call, chance), count);
        }
    }
    std::iter::once(pass).chain(bids).collect()
}

/// EXPERIMENT: what a call that leaves our `contract`, which makes with
/// `chance`, is charged for the chance that it goes down: `JUDGED_KAPPA`
/// IMPs a failure, only of games where `JUDGED_KAPPA_ON` is `games`.
fn charge(contract: Bid, chance: f64) -> f64 {
    static KAPPA: OnceLock<(f64, bool)> = OnceLock::new();
    let &(kappa, games_only) = KAPPA.get_or_init(|| {
        let kappa = std::env::var("JUDGED_KAPPA").map_or(0.0, |k| k.parse().expect("kappa"));
        (kappa, std::env::var("JUDGED_KAPPA_ON").as_deref() == Ok("games"))
    });
    if games_only && !is_game(contract) {
        0.0
    } else {
        kappa * (1.0 - chance)
    }
}

/// A call's place among all, as a number, for [`Worked`].
fn call_key(call: Bid) -> u64 {
    let level = call.level().unwrap() as u64;
    level * 8 + trump(call).map_or(4, |suit| suit as u64)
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

/// The chances that the declaring side, with `fit` trumps (none at
/// notrump), takes at least none to the most tricks and one more: 1 for none,
/// 0 above the most, and `chance` of each number between.
fn at_least(fit: Option<usize>, chance: impl Fn(usize) -> Option<f64>) -> Vec<f64> {
    let most = if fit.is_some() { 11 } else { 9 };
    (0..=most + 1)
        .map(|tricks| match tricks {
            0 => 1.0,
            t if t > most => 0.0,
            t => chance(t).unwrap_or(0.0),
        })
        .collect()
}

/// The outcomes of a contract, each with its chance: our side's score.
type Outcomes = Vec<(f64, i32)>;

/// The outcomes of a contract, from the chances that the declaring side
/// takes at least each number of tricks from none, with our side's `score`
/// of each number of tricks.
fn outcomes(at_least: &[f64], score: impl Fn(usize) -> i32) -> Outcomes {
    at_least.windows(2).zip(0..).map(|(chances, tricks)| (chances[0] - chances[1], score(tricks))).collect()
}

/// Our side's scores of the opponents' `contract`, which passing leaves,
/// with their chances, from the chances that they take at least each number
/// of tricks from none: its overtricks do not count, since the opponents
/// would show the strength that takes them by bidding on, and the judgement
/// weighs again when they do.
fn passed_outcomes(contract: Bid, at_least: &[f64]) -> Outcomes {
    let (level, strain) = (contract.level().unwrap(), trump(contract));
    outcomes(at_least, |tricks| -score(level, strain, false, tricks.min(level + 6)))
}

/// Our side's scores of our `contract`, with their chances, from the
/// chances that we take at least each number of tricks from none: doubled
/// when it fails, if it is a game and `doubling`, since opponents who have
/// shown strength double a game that they expect to beat, and a contract
/// below game is doubled for takeout.
fn competing_outcomes(contract: Bid, doubling: bool, at_least: &[f64]) -> Outcomes {
    let (level, strain) = (contract.level().unwrap(), trump(contract));
    let doubled = doubling && level + 6 >= game_tricks(strain);
    outcomes(at_least, |tricks| score(level, strain, doubled && tricks < level + 6, tricks))
}

/// The chance that `contract` makes, of `outcomes`.
fn made(outcomes: &[(f64, i32)], contract: Bid) -> f64 {
    let need = contract.level().unwrap() + 6;
    outcomes[need..].iter().map(|(p, _)| p).sum()
}

mod invites;

#[cfg(test)]
mod tests;
