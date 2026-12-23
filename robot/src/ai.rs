use crate::{bid_follows, Action, Bid, GameState};
use bridge_deck::{Card, Cards, HandValuation, Suit};
use serde::{Deserialize, Serialize};
use std::sync::{Arc, OnceLock};
use wasm_bindgen::prelude::*;

/// The bidding system a table plays.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub enum BiddingSystem {
    /// The house conventions, [`Convention::sheets`].
    Sheets,
    /// Standard American Yellow Card, [`Convention::sayc`].  The system a
    /// table plays until its players change it.
    #[default]
    Sayc,
    /// Two-over-one game force, [`Convention::two_over_one`].
    TwoOverOne,
}

impl BiddingSystem {
    /// Every system, in the order they are offered to players.
    pub const ALL: [BiddingSystem; 3] = [
        BiddingSystem::Sheets,
        BiddingSystem::Sayc,
        BiddingSystem::TwoOverOne,
    ];
    /// The name shown to players.
    pub fn name(self) -> &'static str {
        match self {
            BiddingSystem::Sheets => "Sheets",
            BiddingSystem::Sayc => "SAYC",
            BiddingSystem::TwoOverOne => "2/1",
        }
    }
    /// The system's name as a word that can be part of a path.
    pub fn slug(self) -> &'static str {
        match self {
            BiddingSystem::Sheets => "sheets",
            BiddingSystem::Sayc => "sayc",
            BiddingSystem::TwoOverOne => "two-over-one",
        }
    }
    /// The conventions this system bids by, shared.
    pub fn convention(self) -> Arc<Convention> {
        self.table().clone()
    }
    /// The conventions this system bids by.  A table takes a while to build
    /// and remembers the meanings it has found, so each system's is built
    /// once and shared by every game and robot.
    pub(crate) fn table(self) -> &'static Arc<Convention> {
        static TABLES: [OnceLock<Arc<Convention>>; BiddingSystem::ALL.len()] =
            [const { OnceLock::new() }; BiddingSystem::ALL.len()];
        let index = BiddingSystem::ALL.iter().position(|&s| s == self).unwrap();
        TABLES[index].get_or_init(|| {
            Arc::new(match self {
                BiddingSystem::Sheets => Convention::sheets(),
                BiddingSystem::Sayc => Convention::sayc(),
                BiddingSystem::TwoOverOne => Convention::two_over_one(),
            })
        })
    }
}

/// The robot: it bids by its convention, and plays the cards by the play
/// model that self-play learned ([`fitted_play::ModelPlay`]), which chooses
/// without searching.  The personas ([`crate::Persona`]) are robots that bid
/// and play a little otherwise.
#[derive(Debug)]
pub struct BridgeAi {
    bidder: ConventionalBid,
    /// At temperature 0 the play model's own player.
    player: fitted_play::LoosePlay,
}

impl Default for BridgeAi {
    fn default() -> Self {
        Self::new()
    }
}

impl BridgeAi {
    pub fn new() -> Self {
        Self::with_system(BiddingSystem::default())
    }
    /// A robot that bids according to `system`.
    pub fn with_system(system: BiddingSystem) -> Self {
        Self::loose(system.convention(), 0.0, 0)
    }
    /// A robot that bids by `convention` and plays the cards at
    /// `temperature`, by the luck of `seed`: the same seed plays the same way.
    pub(crate) fn loose(convention: Arc<Convention>, temperature: f64, seed: u64) -> Self {
        let rng = rand::SeedableRng::seed_from_u64(seed);
        BridgeAi { bidder: ConventionalBid(convention), player: fitted_play::LoosePlay { temperature, rng } }
    }
    /// Decide which play to make.
    pub fn play<C>(&mut self, game: &GameState<C>) -> Action {
        if let Some(seat) = game.bidder() {
            Action::Bid(seat, self.bidder.bid(&game.bids, game.hands[seat]))
        } else {
            Action::Play(game.hand_playing().unwrap(), self.player.play(game))
        }
    }
}

#[wasm_bindgen]
pub fn choose_play(serialized_game: &str) -> Option<String> {
    crate::utils::set_panic_hook();
    let game = serde_json::from_str::<GameState<()>>(serialized_game).ok()?;
    let mut ai = BridgeAi::with_system(game.system);
    serde_json::to_string(&ai.play(&game)).ok()
}

pub trait BidAI: std::fmt::Debug {
    fn bid(&mut self, history: &[Bid], hand: Cards) -> Bid;
}
pub trait PlayAI: std::fmt::Debug {
    fn play<C>(&mut self, game: &GameState<C>) -> Card;
}

/// The bids that may follow `history`, lowest priority first: Pass, then
/// Double, then contract bids from lowest to highest.
pub fn legal_bids(history: &[Bid]) -> Vec<Bid> {
    let mut candidates = all_bids();
    candidates.retain(|&b| bid_follows(history, b));
    candidates
}

/// The calls that the judgement may make, as the auctions that end in them:
/// a pass, the bids in a suit and some in notrump, if `doubles`, a penalty
/// double, and if `asks`, the ask for aces or key cards with 4NT.
fn judged_auctions(doubles: bool, asks: bool) -> Auctions {
    let calls: Vec<String> = std::iter::once("P$".to_string())
        .chain((1..=7).flat_map(|level| ["C", "D", "H", "S"].map(|suit| format!("{level}{suit}$"))))
        .chain([1, 2, 3, 6, 7].map(|level| format!("{level}N$")))
        .chain(doubles.then(|| "X$".to_string()))
        .chain(asks.then(|| "4N$".to_string()))
        .collect();
    Auctions::new(calls.iter().map(String::as_str)).unwrap()
}

/// Every bid, in order, which is the order of `legal_bids`.
fn all_bids() -> Vec<Bid> {
    (0..Bid::CALLS).map(Bid::from_index).collect()
}

/// A hand as a table's entries weigh it: its cards, and their values, which
/// it stands for wherever the values are what is asked.  Most entries read
/// only the values; the competitive judgement deals partner's hands from the
/// cards that the hand does not hold.
#[derive(Clone, Copy, Debug)]
pub struct Hand {
    pub cards: Cards,
    values: HandValuation,
    /// Whether the competitive judgement weighs the hand, which it does but
    /// in a replay of an auction ([`Hand::replayed`]).
    judged: bool,
    /// The aggression that the hand is counted by, if not the bidder's own
    /// ([`Convention::other_counts`]).
    counted_by: Option<Aggression>,
}

impl From<Cards> for Hand {
    fn from(cards: Cards) -> Hand {
        Hand { cards, values: cards.values(), judged: true, counted_by: None }
    }
}

impl Hand {
    /// `cards` as a replay of an auction tries them, to see whether they
    /// would have made its calls: the competitive judgement leaves them
    /// alone, as it would deal partner's hands for every deal tried, so that
    /// its calls are checked only by what they show (see `ensemble::Replay`)
    /// and its entries do not stand in the way of other calls.
    #[cfg(any(test, feature = "benchmarks"))]
    pub fn replayed(cards: Cards) -> Hand {
        Hand { judged: false, ..Hand::from(cards) }
    }
}

impl std::ops::Deref for Hand {
    type Target = HandValuation;
    fn deref(&self) -> &HandValuation {
        &self.values
    }
}

/// Bids by a table of conventions: the first entry in the table that
/// describes a legal bid and fits the hand is the one used, and when that
/// entry describes several legal bids the highest is chosen.  With no such
/// entry it passes.
#[derive(Clone, Debug)]
pub struct ConventionalBid(pub Arc<Convention>);
impl ConventionalBid {
    /// The bid that this table makes with `hand` after `history`, and what it
    /// means, or `None` to pass.
    #[cfg(any(test, feature = "benchmarks"))]
    fn choose(&self, history: &[Bid], hand: Cards) -> Option<(Bid, Convention)> {
        self.0.choose(history, &hand.into())
    }
}

impl BidAI for ConventionalBid {
    fn bid(&mut self, history: &[Bid], hand: Cards) -> Bid {
        self.0.bid_for(history, &hand.into())
    }
}

impl Convention {
    /// The bid that the robot makes by this table with `hand` after
    /// `history`, as [`ConventionalBid`] says.
    pub(crate) fn bid_for(&self, history: &[Bid], hand: &Hand) -> Bid {
        self.choose(history, hand).map_or(Bid::Pass, |(b, _)| b)
    }

    /// The bid that this table makes with `hand` after `history`, and what it
    /// means, or `None` to pass.
    fn choose(&self, history: &[Bid], hand: &Hand) -> Option<(Bid, Convention)> {
        let chosen = self.choose_as_counted(history, hand);
        if chosen.as_ref().is_some_and(|&(bid, _)| bid != Bid::Pass) {
            return chosen;
        }
        self.other_counts(history, hand)
            .iter()
            .filter_map(|hand| self.choose_as_counted(history, hand))
            .find(|&(bid, _)| bid != Bid::Pass)
            .or(chosen)
    }

    /// The bid that this table makes with `hand` after `history`, counting
    /// it as `hand` says.
    fn choose_as_counted(&self, history: &[Bid], hand: &Hand) -> Option<(Bid, Convention)> {
        // With nothing else, it bids the contract that the rules know, and
        // the judgement gives way to it: where the rules apply, they know
        // better.  So the judgement, which deals hands, is asked only when
        // they know nothing.  Over partner's forcing bid, with nothing in the
        // table that fits, the judgement makes the best of its bids rather
        // than pass.
        let judged = self.entries().iter().position(Convention::gives_way);
        self.first_fit_before(history, hand, judged.unwrap_or(usize::MAX))
            .or_else(|| self.contract_known(history, hand))
            .or_else(|| judged.and_then(|_| self.first_fit_before(history, hand, usize::MAX)))
            .or_else(|| self.forced_judgement(history, hand))
    }

    /// Over partner's forcing bid, the judgement's last resort, so as not to
    /// pass ([`compete::Situation::forced_bid`]), and what it means.
    fn forced_judgement(&self, history: &[Bid], hand: &Hand) -> Option<(Bid, Convention)> {
        let bid = self.situation(history)?.forced_bid(hand)?;
        let mut bids = history.to_vec();
        bids.push(bid);
        Some((bid, self.refine(&bids)?))
    }

    /// The fitting bid after `history` whose entry comes first, and before
    /// the entry `before`, and the highest of those when one entry describes
    /// several.
    fn first_fit_before(&self, history: &[Bid], hand: &Hand, before: usize) -> Option<(Bid, Convention)> {
        let mut bids = history.to_vec();
        bids.push(Bid::Pass);
        let mut best: Option<(usize, Bid, Convention)> = None;
        for b in legal_bids(history).into_iter().rev() {
            *bids.last_mut().unwrap() = b;
            let before = best.as_ref().map_or(before, |&(j, _, _)| j);
            if let Some((i, c)) = self.first_fit(&bids, hand, before) {
                best = Some((i, b, c));
            }
        }
        best.map(|(_, b, c)| (b, c))
    }

    /// Forget the meanings found so far, so that a benchmark finds them again.
    #[cfg(feature = "benchmarks")]
    fn forget_meanings(&self) {
        if let Convention::Ordered { meanings, .. } = self {
            meanings.forget();
        }
    }

    #[cfg(any(test, feature = "benchmarks"))]
    /// What this table makes of the bids that may follow `history`, worked out
    /// once so that it can be tried on many hands: [`CallMatcher::bid_for`]
    /// says what [`Convention::bid_for`] does, for the cost of comparing the
    /// hand with some bounds, where `bid_for` matches every entry of the
    /// table against the auction of every legal bid.  It counts a hand for
    /// what it is worth, so it is not for a bidder with an aggression.
    pub(crate) fn matcher(&self, history: &[Bid]) -> CallMatcher {
        debug_assert!(self.system().is_none(), "a matcher counts every hand for what it is worth");
        let mut bids = history.to_vec();
        bids.push(Bid::Pass);
        let mut entries: Vec<(usize, Bid, Convention)> = Vec::new();
        let mut known: Vec<(Bid, Convention)> = Vec::new();
        // Highest bid first, so that of entries with the same index the
        // stable sort below keeps the highest, as `bid_for` does.
        for b in legal_bids(history).into_iter().rev() {
            *bids.last_mut().unwrap() = b;
            let auction = bids_string(&bids);
            let default = self.default_for(&auction, &bids);
            let mut found: Vec<(usize, Convention)> = Vec::new();
            for i in self.candidates(&bids, &auction) {
                if !self.entries()[i].matches(&bids) {
                    continue;
                }
                if let Some(c) = self.resolve(i, &bids, default) {
                    found.push((i, c));
                }
            }
            // What the contract rules make of the bid is what `refine` finds
            // when one entry describes it, which is worked out here, and not
            // asked of `refine`, so that the meanings that it remembers (and
            // forgets all of at 1000) are left to what the play asks for.
            if let [(_, c @ Convention::Contracted { .. })] = found.as_slice() {
                known.push((b, c.clone()));
            }
            entries.extend(found.into_iter().map(|(i, c)| (i, b, c)));
        }
        entries.sort_by_key(|&(i, _, _)| i);
        let cue = cue::starting_fit(self, history)
            .filter(|_| entries.iter().any(|(_, _, meaning)| meaning.is_cue()))
            .map(|trumps| (trumps, self.situation(history)));
        CallMatcher {
            entries: entries.into_iter().map(|(_, b, c)| (b, c)).collect(),
            known,
            cue,
        }
    }

    /// When no entry fits `hand` after `history`, the contract the rules know
    /// for it, though they would rather have explored: the highest bid of
    /// the rules that fits it, if any.  A game with no fit, in a suit the hand
    /// has not shown (see `rules::comes_last`), is bid only if no other
    /// contract fits.
    pub(crate) fn contract_known(
        &self,
        history: &[Bid],
        hand: &Hand,
    ) -> Option<(Bid, Convention)> {
        let mut bids = history.to_vec();
        bids.push(Bid::Pass);
        let fitting = legal_bids(history).into_iter().rev().filter_map(|b| {
            *bids.last_mut().unwrap() = b;
            self.refine(&bids)
                .filter(|c| c.fits_when_nothing_explores(&self.counting(hand, b)))
                .map(|c| (b, c))
        });
        let mut last = None;
        for (b, c) in fitting {
            match &c {
                Convention::Contracted { choice, .. } if comes_last(choice, hand) => {
                    last = last.or(Some((b, c)));
                }
                _ => return Some((b, c)),
            }
        }
        last
    }
    /// The first entry of this table before the one at `before` that
    /// describes the last of `bids` and fits `hand`, with its index and what it
    /// says about that bid.  The robot bids the legal bid whose entry comes
    /// first.
    pub(crate) fn first_fit(
        &self,
        bids: &[Bid],
        hand: &Hand,
        before: usize,
    ) -> Option<(usize, Convention)> {
        let auction = bids_string(bids);
        let default = self.default_for(&auction, bids);
        let hand = &bids.last().map_or(*hand, |&bid| self.counting(hand, bid));
        for i in self.candidates(bids, &auction) {
            if before <= i {
                break;
            }
            if !self.entries()[i].matches(bids) {
                continue;
            }
            if let Some(c) = self.resolve(i, bids, default) {
                if c.fits(hand)
                    && (!c.is_cue()
                        || cue::starting_fit(self, &bids[..bids.len() - 1]).is_none_or(|trumps| {
                            self.situation(&bids[..bids.len() - 1])
                                .is_some_and(|s| s.worth_cueing(hand, trumps))
                        }))
                {
                    return Some((i, c));
                }
            }
        }
        None
    }
}

#[cfg(any(test, feature = "benchmarks"))]
/// What a table makes of the calls that may follow one auction, from
/// [`Convention::matcher`]: the entries that describe a legal bid, in the
/// order of the table, which is the order that the robot prefers them in.
/// What it takes of a hand is only the comparison of the hand with the bounds
/// of each entry, so it costs microseconds where finding the entries costs a
/// millisecond.
#[derive(Debug)]
pub(crate) struct CallMatcher {
    /// The bids that the entries describe, in the order of the table, with
    /// what the entry says of the bid.  Of entries with one index, the
    /// highest bid is first.
    entries: Vec<(Bid, Convention)>,
    /// What the contract rules make of each legal bid, highest bid first.
    known: Vec<(Bid, Convention)>,
    /// After a natural raise, cue bidding needs game and a plausible slam.
    cue: Option<(Suit, Option<Arc<compete::Situation>>)>,
}

#[cfg(any(test, feature = "benchmarks"))]
impl CallMatcher {
    /// The bid that the robot makes with `hand` after the auction that this
    /// is for, which is what [`Convention::bid_for`] says.  A replay asks
    /// only [`CallMatcher::makes`], which is quicker.
    #[cfg(test)]
    pub(crate) fn bid_for(&self, hand: &Hand) -> Bid {
        self.bid_unless(hand, |_| false).unwrap_or(Bid::Pass)
    }

    /// Whether the robot makes `call` with `hand` after the auction that
    /// this is for, which is whether [`CallMatcher::bid_for`] says `call`,
    /// but asking the entries only until that is known: once past the last
    /// entry of `call`, unless the robot could still come to it when no entry
    /// fits (a pass, or a contract that the rules know), the answer is no
    /// whatever comes after, so that the competitive judgement's entries,
    /// which deal hands, are asked only when they come first.
    pub(crate) fn makes(&self, hand: &Hand, call: Bid) -> bool {
        let last = self.entries.iter().rposition(|(b, _)| *b == call);
        let known = call == Bid::Pass
            || self.known.iter().any(|(b, _)| *b == call)
            || self.forced().is_some_and(|_| self.entries.iter().any(|(b, c)| *b == call && matches!(c, Convention::Judging { .. })));
        self.bid_unless(hand, |i| !known && last.is_none_or(|last| i > last)).is_some_and(|b| b == call)
    }

    /// The bid that the robot makes with `hand`, as [`Convention::choose`]
    /// finds it: the bid of the first entry that fits, but on reaching the
    /// judgement's, which come last, the contract that the rules know, if
    /// they know one, and with nothing that fits, that, or over partner's
    /// forcing bid the judgement's last resort, or a pass.  Or `None`
    /// if `stop` says to stop at the entry of that index before it is asked.
    fn bid_unless(&self, hand: &Hand, stop: impl Fn(usize) -> bool) -> Option<Bid> {
        let mut known = None;
        for (i, (b, c)) in self.entries.iter().enumerate() {
            if stop(i) {
                return None;
            }
            if matches!(c, Convention::Judging { call, situation, .. }
                if *call != compete::asking::ASK && situation.cue_signoff().is_none())
            {
                if let Some(k) = *known.get_or_insert_with(|| self.known_for(hand)) {
                    return Some(k);
                }
            }
            if c.fits(hand)
                && (!c.is_cue()
                    || self.cue.as_ref().is_none_or(|(trumps, situation)| {
                        situation.as_ref().is_some_and(|s| s.worth_cueing(hand, *trumps))
                    }))
            {
                return Some(*b);
            }
        }
        let known = known.unwrap_or_else(|| self.known_for(hand));
        Some(known.or_else(|| self.forced()?.forced_bid(hand)).unwrap_or(Bid::Pass))
    }

    /// The judgement's situation, if partner's bid forces the seat and the
    /// judgement weighs a call after it.
    fn forced(&self) -> Option<&compete::Situation> {
        self.entries.iter().find_map(|(_, c)| match c {
            Convention::Judging { situation, .. } if situation.is_forced() => Some(&**situation),
            _ => None,
        })
    }

    /// The bid of the contract rules when no entry but the judgement's fits
    /// `hand`, if they know one.
    fn known_for(&self, hand: &Hand) -> Option<Bid> {
        // The contract the rules know for the hand, though
        // they would rather have explored: the highest bid that fits it,
        // unless that is a game with no fit in a suit that the hand has not
        // shown, which is bid only if no other contract fits.
        let mut last = None;
        for (b, c) in &self.known {
            if !c.fits_when_nothing_explores(hand) {
                continue;
            }
            match c {
                Convention::Contracted { choice, .. } if comes_last(choice, hand) => {
                    last = last.or(Some(*b));
                }
                _ => return Some(*b),
            }
        }
        last
    }
}

fn opening_lead(trump: Option<Suit>, hand: Cards) -> Card {
    // Heuristic for opening lead!
    if let Some(trump) = trump {
        let mut suits_to_consider = [Cards::EMPTY; 3];
        let mut goodness = [1000usize; 3];
        for (i, suit) in Suit::ALL
            .iter()
            .cloned()
            .filter(|&s| s != trump)
            .enumerate()
        {
            let cards = hand.in_suit(suit);
            suits_to_consider[i] = cards;
            if cards.is_empty() {
                // We can't lead a suit we don't have.
                goodness[i] = 0;
                continue;
            }

            if cards.len() == 1 {
                goodness[i] += 100;
            }
            let have_ace = cards.aces().non_empty();
            let have_king = cards.kings().non_empty();
            let have_queen = cards.queens().non_empty();
            let have_jack = cards.jacks().non_empty();
            let have_ten = cards.tens().non_empty();
            if have_ace && have_king {
                goodness[i] += 6;
            }
            if have_queen && have_king {
                goodness[i] += 4;
            }
            if have_queen && have_jack {
                goodness[i] += 3;
            }
            if have_ten && have_jack {
                goodness[i] += 2;
            }
            goodness[i] += 2 * cards.len();
            goodness[i] += cards.high_card_points();
            if have_ace && !have_king && cards.len() > 1 {
                goodness[i] -= 100;
            }
            if have_king && !have_ace && !have_queen && cards.len() > 1 {
                goodness[i] -= 7;
            }
        }
        let best_goodness = goodness.iter().cloned().max().unwrap();
        for i in (0..3).rev() {
            if goodness[i] == best_goodness && suits_to_consider[i].non_empty() {
                let mut cards = suits_to_consider[i];
                let have_ace = cards.aces().non_empty();
                let have_king = cards.kings().non_empty();
                let have_queen = cards.queens().non_empty();
                let have_jack = cards.jacks().non_empty();
                let have_ten = cards.tens().non_empty();
                if have_ace && have_king {
                    return cards.kings().next().unwrap();
                } else if ((have_king || have_jack) && have_queen) || (cards.len() == 2) {
                    return cards.next_back().unwrap();
                } else if have_jack && have_ten {
                    return cards.jacks().next().unwrap();
                }
                // The normal advice is not to do something random, but
                return cards.clone().pick(1).unwrap().next().unwrap();
            }
        }
    } else {
        // NT: 4th down from longest and strongest suit
        let suits: Vec<Cards> = Suit::ALL
            .iter()
            .cloned()
            .map(|suit| hand.in_suit(suit))
            .collect();
        let lengths: Vec<usize> = suits
            .iter()
            .cloned()
            .map(|cards| cards.len() * 8 + cards.high_card_points())
            .collect();
        let max_length = lengths.iter().cloned().max().unwrap();
        for i in 0..4 {
            if lengths[i] == max_length {
                for (n, c) in suits[i].rev().enumerate() {
                    if n == 3 {
                        return c;
                    }
                }
            }
        }
    }
    hand.clone().pick(1).unwrap().next().unwrap()
}

#[test]
fn test_opening_lead() {
    use std::str::FromStr;
    assert_eq!(
        Card::C3,
        opening_lead(
            None,
            Cards::from_str("C: AKQ32 D: 234 H: 234 S: 23").unwrap()
        )
    );
    assert_eq!(
        Card::CK,
        opening_lead(
            Some(Suit::Hearts),
            Cards::from_str("C: AKQ32 D: 234 H: 234 S: 23").unwrap()
        )
    );
}

#[test]
fn opening_lead_with_a_void() {
    use std::str::FromStr;
    // Leading away from an ace is penalized, so the club void used to look
    // like the best suit to lead.
    let hand = Cards::from_str("S: 65432 H: A43 D: A5432").unwrap();
    let lead = opening_lead(Some(Suit::Spades), hand);
    assert!(hand.contains(lead));
    assert_eq!(Suit::Diamonds, lead.suit());

    // With nothing outside trumps, we have to lead a trump.
    let lead = opening_lead(Some(Suit::Spades), Cards::SPADES);
    assert!(Cards::SPADES.contains(lead));
}

#[derive(Debug)]
pub struct RandomPlay;
impl PlayAI for RandomPlay {
    fn play<C>(&mut self, game: &GameState<C>) -> Card {
        let starting = game.starting().expect("playing at the wrong time");
        let nt_or_trump = game.trump();
        let tricks_left = game.tricks_left();
        if game.played.len().is_multiple_of(4) && starting.hands[0].len() == 13 {
            opening_lead(nt_or_trump, starting.hands[0])
        } else if tricks_left < 14 && game.could_be_played().clone().len() > 1 {
            let cards_played = game.current_trick();
            let starting = game.starting().unwrap();
            starting.check();
            let mut solver = if tricks_left < 5 {
                bridge_solver::Naive::statistical(nt_or_trump, 16)
            } else if tricks_left < 6 {
                bridge_solver::Naive::statistical(nt_or_trump, 4)
            } else if tricks_left < 7 {
                bridge_solver::Naive::statistical(nt_or_trump, 2)
            } else if tricks_left < 8 {
                bridge_solver::Naive::statistical(nt_or_trump, 1)
                // bridge_solver::Naive::high_low(nt_or_trump)
            } else {
                // bridge_solver::Naive::statistical(nt_or_trump, 1)
                bridge_solver::Naive::oneround(nt_or_trump)
            };
            solver.score_after(starting, cards_played).1
        } else {
            // The follwoing should just unwrap, since there should always be a card to pick
            game.could_be_played()
                .pick(1)
                .unwrap()
                .next()
                .unwrap_or(Card::S2)
        }
    }
}

use display_as::{format_as, with_template, DisplayAs, FormattedString, HTML, UTF8};
mod advice;
mod aggression;
pub use aggression::Aggression;
mod auction;
mod compete;
mod cue;
mod dealing;
#[cfg(feature = "benchmarks")]
mod benches;
mod booklet;
#[cfg(any(test, feature = "benchmarks"))]
pub(crate) mod ensemble;
pub(crate) mod opening_lead;
mod fitting;
pub(crate) mod fitted_play;

/// Whether this build has the play model that [`choose_play`] plays by, or
/// plays as [`RandomPlay`] does (see `fetch-play-model.sh`).
pub fn has_play_model() -> bool {
    fitted_play::model().is_some()
}
#[cfg(test)]
mod locations;
#[cfg(any(test, feature = "benchmarks"))]
pub use ensemble::EnsemblePlay;
#[cfg(any(test, feature = "benchmarks"))]
mod playout;
#[cfg(any(test, feature = "benchmarks"))]
pub use playout::PlayoutPlay;
#[cfg(test)]
mod daily_columns;
pub mod datagen;
pub(crate) mod rules;
pub mod knowledge;
pub mod points_formula;
mod sayc;
use auction::{Auctions, Pattern};
pub use booklet::Booklet;
use rules::{
    asking_fits, comes_last, contracted_fits, explored_fits, Asking, Choice, Exploration, Reason,
};

/// How a system plays the strong artificial 2C opening, for
/// `Convention::add_strong_two_clubs`.
#[derive(Clone, Copy, Debug)]
struct StrongTwo {
    /// The points that 2C shows.
    base: u8,
    /// Whether this adds opener's 2NT rebid, or the system gives its own.
    two_notrump_rebid: bool,
    /// Whether a double of 2C makes 2D the natural positive response,
    /// instead of 3D, and a pass the waiting one, as the SAYC booklet has it.
    natural_after_double: bool,
}

#[expect(
    clippy::enum_variant_names,
    reason = "the names say how forcing a bid is, which renaming them would obscure"
)]
#[derive(Clone, Copy, Debug, PartialEq, Eq, Ord, PartialOrd)]
pub enum Forcing {
    Forced,
    Passable,
    Forcing,
    GameForcing,
}

#[with_template("" if *self == Forcing::Forcing { "<br/><strong>Forcing</strong>" } else if *self == Forcing::GameForcing { "<br/><strong>Game forcing</strong>" } )]
impl DisplayAs<HTML> for Forcing {}

/// A rule about the shape of a hand that bounds on each suit cannot say.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ShapeRule {
    /// The first suit is at least as long as the second.
    AtLeastAsLong(Suit, Suit),
    /// The first suit is longer than the second.
    Longer(Suit, Suit),
    /// No singleton or void, at most one doubleton and no six card suit, so
    /// 4-3-3-3, 4-4-3-2 or 5-3-3-2.
    Balanced,
}

impl ShapeRule {
    fn holds(self, hand: &HandValuation) -> bool {
        let length = hand.length;
        match self {
            ShapeRule::AtLeastAsLong(a, b) => length[a] >= length[b],
            ShapeRule::Longer(a, b) => length[a] > length[b],
            ShapeRule::Balanced => {
                length.iter().all(|&l| (2..=5).contains(&l))
                    && length.iter().filter(|&&l| l == 2).count() <= 1
            }
        }
    }
    fn describe(self) -> FormattedString<HTML> {
        match self {
            ShapeRule::AtLeastAsLong(a, b) => format_as!(HTML, a "≥" b),
            ShapeRule::Longer(a, b) => format_as!(HTML, a ">" b),
            ShapeRule::Balanced => format_as!(HTML, "Balanced"),
        }
    }
}

/// What separates the ways a bid can be described.
/// The name of the entry for the competitive judgement.  It is how the robot
/// chooses, not a convention that a player knows by name, so the advice and
/// the hover text leave the name out.
const JUDGEMENT: &str = "Judgement";

const OR: &str = "<br/><em>or</em><br/>";

/// One way that a hand can fit a bid: bounds on its values, and rules about
/// its shape that the bounds cannot say.
#[derive(Clone, Debug)]
pub struct Fit {
    min: HandValuation,
    max: HandValuation,
    shape: Vec<ShapeRule>,
    /// Is this a limit bid, whose most points are the fewest with which the
    /// system makes a stronger bid instead?  See `Convention::limit`.
    limit: bool,
    /// Does this ask rather than tell?  See `Fit::asks`.
    asks: bool,
}

impl Fit {
    /// A hand within `min` and `max`.
    pub fn new(min: HandValuation, max: HandValuation) -> Self {
        Fit {
            min,
            max,
            shape: Vec::new(),
            limit: false,
            asks: false,
        }
    }
    /// A hand that also follows `rule`.
    pub fn with(mut self, rule: ShapeRule) -> Self {
        self.shape.push(rule);
        self
    }
    /// A limit bid, whose most points are derived from the rest of the
    /// system rather than written down.
    pub fn limit(mut self) -> Self {
        self.limit = true;
        self
    }
    /// An asking bid, such as Stayman: the robot makes it with a hand like
    /// this, but partner learns nothing from it, since it is a question and
    /// other hands could ask it too.
    pub fn asks(mut self) -> Self {
        self.asks = true;
        self
    }
    /// The bounds that partner learns from a hand fitting this way.
    fn shown(&self) -> (HandValuation, HandValuation) {
        if self.asks {
            (HandValuation::MIN, HandValuation::MAX)
        } else {
            (self.min, self.max)
        }
    }
    fn holds(&self, hand: &HandValuation) -> bool {
        hand.within(self.min, self.max) && self.shape.iter().all(|r| r.holds(hand))
    }
    fn describe(&self) -> FormattedString<HTML> {
        let mut shape = String::new();
        for rule in self.shape.iter() {
            shape.push_str(&rule.describe().into_string());
            shape.push_str("<br/>");
        }
        format_as!(HTML,
            point_ranges(&self.min, &self.max) ""
            ValueRange::new(self.min.aces, self.max.aces, HandValuation::MAX.aces, "aces") ""
            ValueRange::new(self.min.kings, self.max.kings, HandValuation::MAX.kings, "kings") ""
            suit_ranges(&self.min, &self.max) ""
            FormattedString::<HTML>::from_formatted(shape)
        )
    }
}

/// The meaning of bids, as a table of entries that each describe auctions, as
/// the `Auctions` that they are written as.  The table is an `Ordered` list, and its order
/// is the robot's order of preference: `ConventionalBid` bids the first entry
/// that matches a legal bid and fits the hand.  Every entry that matches a
/// bid describes it, so a later entry for the same bid is a fallback, and
/// what a bid tells partner is everything its entries allow.  `Forced`, `Contract` and `Judged` entries are
/// defaults, for bids that no other entry describes, and only the first of
/// them to match a bid applies.
///
/// What this cannot yet say: that a bid denies the entries before it,
/// except where the contract rules derive a limit bid's maximum.
#[derive(Clone, Debug)]
pub enum Convention {
    Simple {
        auctions: Auctions,
        the_description: FormattedString<HTML>,
        the_name: &'static str,
        max: HandValuation,
        min: HandValuation,
        forcing: Forcing,
    },
    /// Like `Simple`, but the hand may fit in any of several ways.
    Rule {
        auctions: Auctions,
        the_description: FormattedString<HTML>,
        the_name: &'static str,
        fits: Vec<Fit>,
        forcing: Forcing,
    },
    /// A bid that partner forced and nothing else describes, which shows
    /// nothing.  It is a default, and only after a bid that forced.
    Forced {
        the_name: &'static str,
        auctions: Auctions,
    },
    /// A natural bid of a contract in an auction where the opponents have
    /// only passed or doubled, which means whatever the contract rules make
    /// it mean (see `rules`).  Like `Forced`, it is a default, and only when the
    /// rules give the bid a meaning.
    Contract {
        the_name: &'static str,
        auctions: Auctions,
    },
    /// A pass, or a natural bid in a suit or notrump up to game or of a slam,
    /// once somebody has bid (and after partner's judged bid, only a pass or
    /// a raise of it), which means
    /// whatever the judgement makes it mean (see `compete`).  Like `Forced`,
    /// it is a default, and only where the judgement weighs the calls
    /// ([`compete::weighs`]).
    Judged {
        the_name: &'static str,
        auctions: Auctions,
        /// How many IMPs the judgement counts against a contract of ours
        /// that goes down ([`compete::CAUTION`]).
        caution: f64,
        /// Whether the judgement counts partner as the calls have told it,
        /// by the count for people (`points_formula::people`), rather than
        /// over partner's hands dealt to fit the calls.
        told: bool,
        /// How partner answers the judgement's ask for aces or key cards
        /// before a slam, if it asks (`compete::asking`).
        ask: Option<compete::asking::Scheme>,
    },
    /// What the competitive judgement makes of a call: the hands with which
    /// it makes that call in the `situation` of the auction.
    Judging {
        the_name: &'static str,
        call: Bid,
        situation: Arc<compete::Situation>,
        /// Whether a call that no hand in the auction's deals makes is read
        /// from deals made again for it (`compete::Situation::making_hands`),
        /// which is slow; the advice reads the calls that the robot would
        /// not make from the auction's deals alone.
        deal_again: bool,
    },
    /// What the contract rules make of a bid: the hands that make it, and
    /// why.  Placing a contract opposite a limit bid shows nothing, so then
    /// its bounds say only when the robot bids it.
    Contracted {
        the_name: &'static str,
        min: HandValuation,
        max: HandValuation,
        reason: Reason,
        /// What the rules weigh to choose the bid for a hand.
        choice: Choice,
    },
    /// What the contract rules make of a bid that explores in a game force:
    /// the cheapest natural bid that is true of the hand.
    Explored {
        the_name: &'static str,
        min: HandValuation,
        max: HandValuation,
        exploration: Exploration,
    },
    /// An ask for aces or kings before a slam, which shows nothing (see
    /// `rules::slam`).
    SlamAsk {
        the_name: &'static str,
        asking: Asking,
    },
    Ordered {
        conventions: Vec<Convention>,
        the_name: &'static str,
        /// The indices of the entries that can describe each bid, keyed by
        /// the bid as `bids_string` writes it, or by `*` for entries that
        /// can describe any bid.
        by_bid: std::collections::HashMap<String, Vec<usize>>,
        /// What auctions have been found to mean, since the contract rules
        /// ask about partner's calls again and again.
        meanings: Meanings,
        /// What the table says about how it bids: see `Convention::explain`.
        explanations: Vec<Explanation>,
        /// How the bidder counts its hand, if not for what it is worth, and
        /// the system's own table: see `Convention::with_aggression`.
        counting: Option<(Aggression, Arc<Convention>)>,
    },
    /// Several entries that describe the same bid, of which the bidder may
    /// have used any.
    Either(Vec<Convention>),
}

/// Something a table says in words about how it bids, which its entries
/// cannot say of one bid at a time, such as the rules that natural bids go
/// by.  The booklet prints it.
#[derive(Clone, Debug)]
pub struct Explanation {
    /// What it is about, as a heading.
    pub title: &'static str,
    pub paragraphs: Vec<wording::Text>,
}

impl Explanation {
    /// An explanation that says each of `paragraphs` under `title`.
    pub fn new(
        title: &'static str,
        paragraphs: impl IntoIterator<Item = impl Into<wording::Text>>,
    ) -> Self {
        Explanation {
            title,
            paragraphs: paragraphs.into_iter().map(Into::into).collect(),
        }
    }
}

fn bids_string(bids: &[Bid]) -> String {
    let mut s = String::with_capacity(3 * bids.len());
    use std::fmt::Write;
    for b in bids.iter() {
        match b {
            Bid::Double => s.push_str("X "),
            Bid::Redouble => s.push_str("XX "),
            Bid::Pass => s.push_str("P "),
            Bid::Suit(n, suit) => {
                write!(&mut s, "{}{} ", n, suit.latin()).unwrap();
            }
            Bid::NT(n) => {
                write!(&mut s, "{}N ", n).unwrap();
            }
        }
    }
    s.pop();
    s
}

/// The auction as it stood at each earlier bid by the same player (`skip` =
/// 4) or by their partner (`skip` = 2), most recent first.  Each prefix ends
/// with that earlier bid.
fn earlier_auctions(actual_bids: &[Bid], skip: usize) -> impl Iterator<Item = &[Bid]> {
    (skip..actual_bids.len())
        .step_by(4)
        .map(move |i| &actual_bids[..actual_bids.len() - i])
}

struct ValueRange {
    min: u8,
    max: u8,
    theoretical_max: u8,
    name: String,
}

#[with_template("[%" "%]" "value_range.html")]
impl DisplayAs<HTML> for ValueRange {}

impl ValueRange {
    fn new(min: u8, max: u8, theoretical_max: u8, name: &str) -> Self {
        ValueRange {
            max,
            min,
            theoretical_max,
            name: name.to_string(),
        }
    }
}

/// The ranges of the points of the whole hand: high card points, suit high
/// card points in the longest suit and long high card points.
fn point_ranges(min: &HandValuation, max: &HandValuation) -> FormattedString<HTML> {
    let max_of_all = HandValuation::MAX;
    format_as!(HTML,
        ValueRange::new(min.hcp, max.hcp, max_of_all.hcp, "hcp") ""
        ValueRange::new(min.shcp2 / 2, max.shcp2 / 2, max_of_all.shcp2 / 2, "shcp in the longest suit") ""
        ValueRange::new(min.lhcp, max.lhcp, max_of_all.lhcp, "lhcp")
    )
}

/// The length, suit high card points, hcp in suit, hcp outside suit, control and key
/// card ranges for every suit.
fn suit_ranges(min: &HandValuation, max: &HandValuation) -> FormattedString<HTML> {
    // The counts of a suit, in the order that they are written.
    let counts = |v: &HandValuation, s: Suit| {
        [
            v.length[s],
            v.shcp_in[s],
            v.hcp_in_suit[s],
            v.hcp_outside_suit[s],
            v.first_round_control[s],
            v.second_round_control[s],
            v.ace_in_suit[s],
            v.king_in_suit[s],
            v.queen_in_suit[s],
            v.keycards[s],
        ]
    };
    // The most of each, and what its name says before and after the suit.
    const NAMES: [(u8, &str, &str); 10] = [
        (13, "", ""),
        (40, "shcp in ", ""),
        (10, "hcp in ", ""),
        (30, "hcp outside", ""),
        (1, "first-round control of ", ""),
        (1, "second-round control of ", ""),
        (1, "ace of ", ""),
        (1, "king of ", ""),
        (1, "queen of ", ""),
        (5, "key cards with ", " as trumps"),
    ];
    let mut ranges = Vec::new();
    for suit in Suit::ALL {
        for ((min, max), (most, before, after)) in counts(min, suit).into_iter().zip(counts(max, suit)).zip(NAMES) {
            // A range that says nothing is not written, so its name is not made.
            if min > 0 || max < most {
                ranges.push(ValueRange::new(min, max, most, &format_as!(HTML, before "" suit "" after).into_string()));
            }
        }
    }
    format_as!(HTML, for range in ranges.iter() { range })
}

/// What the auctions a table has been asked about mean, remembered.  A copy
/// of a table starts with none remembered.  It forgets them all once it holds
/// [`Meanings::MOST`], since a table that lives long, such as the one a robot
/// tab or self-play bids every deal with, would otherwise remember every
/// auction it has seen.
pub struct Meanings {
    found: std::sync::Mutex<std::collections::HashMap<String, Option<Convention>>>,
    /// The situations that the competitive judgement weighs, by the auction
    /// before the call, as `bids_string` writes it.
    situations: std::sync::Mutex<std::collections::HashMap<String, Option<Arc<compete::Situation>>>>,
    /// Which table's meanings these are, and since when: it changes whenever
    /// the meanings are forgotten, so that a thread's [`ShownMemo`] never
    /// outlives what it was worked out from.
    id: std::sync::atomic::AtomicU64,
}

impl Default for Meanings {
    fn default() -> Self {
        Meanings {
            found: Default::default(),
            situations: Default::default(),
            id: std::sync::atomic::AtomicU64::new(Meanings::fresh_id()),
        }
    }
}

/// What a thread last worked out about who has shown what in one auction:
/// the bounds that the bids of each player show, by how many seats before the
/// next bidder they sat.  Once the auction is over, the play asks again and
/// again, from every position of every playout, and finding the bounds takes a
/// lookup of each earlier bid, so the last answers are kept here, where no
/// thread waits for another.
struct ShownMemo {
    /// The [`Meanings::id`] they were found with.
    table: u64,
    bids: Vec<Bid>,
    bounds: [Option<(HandValuation, HandValuation)>; 4],
}

thread_local! {
    static SHOWN_MEMO: std::cell::RefCell<ShownMemo> = const {
        std::cell::RefCell::new(ShownMemo { table: 0, bids: Vec::new(), bounds: [None; 4] })
    };
}

impl Meanings {
    /// The most auctions remembered at once.
    const MOST: usize = 1000;
    /// An id that no other table has or has had.  It is never 0, which a
    /// thread's memo starts with.
    fn fresh_id() -> u64 {
        static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);
        NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
    }
    /// The bounds that the bids `offset` seats before the next bidder in
    /// `bids` show, from `find` when this thread has not just been asked.
    fn shown_bounds(
        &self,
        bids: &[Bid],
        offset: usize,
        find: impl FnOnce() -> (HandValuation, HandValuation),
    ) -> (HandValuation, HandValuation) {
        let id = self.id.load(std::sync::atomic::Ordering::Relaxed);
        let remembered = SHOWN_MEMO.with(|memo| {
            let memo = memo.borrow();
            if memo.table == id && memo.bids == bids {
                memo.bounds[offset % 4]
            } else {
                None
            }
        });
        if let Some(bounds) = remembered {
            return bounds;
        }
        // Not holding the memo, since finding the bounds asks about meanings.
        let bounds = find();
        SHOWN_MEMO.with(|memo| {
            let mut memo = memo.borrow_mut();
            if memo.table != id || memo.bids != bids {
                memo.table = id;
                memo.bids.clear();
                memo.bids.extend_from_slice(bids);
                memo.bounds = [None; 4];
            }
            memo.bounds[offset % 4] = Some(bounds);
        });
        bounds
    }
    /// What `bids` mean, from `find` the first time.
    fn get(&self, bids: &[Bid], find: impl FnOnce() -> Option<Convention>) -> Option<Convention> {
        let key = bids_string(bids);
        if let Some(meaning) = self.found.lock().unwrap().get(&key) {
            return meaning.clone();
        }
        // Not holding the lock, since finding a meaning asks about others.
        let meaning = find();
        let mut remembered = self.found.lock().unwrap();
        if remembered.len() >= Self::MOST {
            remembered.clear();
        }
        remembered.insert(key, meaning.clone());
        meaning
    }
    /// The situation after `history`, from `find` the first time.
    fn situation(&self, history: &[Bid], find: impl FnOnce() -> Option<Arc<compete::Situation>>) -> Option<Arc<compete::Situation>> {
        let key = bids_string(history);
        if let Some(situation) = self.situations.lock().unwrap().get(&key) {
            return situation.clone();
        }
        // Not holding the lock, since finding a situation asks about meanings.
        let situation = find();
        let mut remembered = self.situations.lock().unwrap();
        if remembered.len() >= Self::MOST {
            remembered.clear();
        }
        remembered.insert(key, situation.clone());
        situation
    }
    fn clear(&mut self) {
        self.found.get_mut().unwrap().clear();
        self.situations.get_mut().unwrap().clear();
        *self.id.get_mut() = Meanings::fresh_id();
    }
    /// How many auctions are remembered.
    #[cfg(test)]
    fn len(&self) -> usize {
        self.found.lock().unwrap().len()
    }
    /// Forget what has been found, so that a benchmark can find it again.
    #[cfg(feature = "benchmarks")]
    fn forget(&self) {
        self.found.lock().unwrap().clear();
        self.situations.lock().unwrap().clear();
        self.id
            .store(Meanings::fresh_id(), std::sync::atomic::Ordering::Relaxed);
    }
}

impl Clone for Meanings {
    fn clone(&self) -> Self {
        Meanings::default()
    }
}

impl std::fmt::Debug for Meanings {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        f.write_str("Meanings")
    }
}

/// The smallest bounds that hold all of `bounds`.
fn hull(
    bounds: impl Iterator<Item = (HandValuation, HandValuation)>,
) -> (HandValuation, HandValuation) {
    bounds.fold(
        (HandValuation::MAX, HandValuation::MIN),
        |(lo, hi), (min, max)| (lo.min(min), hi.max(max)),
    )
}

impl Convention {
    /// The entries of a table, or this convention alone.
    fn entries(&self) -> &[Convention] {
        match self {
            Convention::Ordered { conventions, .. } => conventions,
            _ => std::slice::from_ref(self),
        }
    }
    /// Do this entry's auctions include `bids`?
    fn matches(&self, bids: &[Bid]) -> bool {
        match self.auctions() {
            Some(auctions) => auctions.matches(bids),
            None => self.applies(bids),
        }
    }
    /// The bounds that every way of fitting this bid lies within, which are
    /// what partner learns from it.
    fn bounds(&self) -> (HandValuation, HandValuation) {
        match self {
            Convention::Simple { min, max, .. } => (*min, *max),
            Convention::Forced { .. } => (HandValuation::MIN, HandValuation::MAX),
            Convention::Rule { fits, .. } => hull(fits.iter().map(Fit::shown)),
            Convention::Either(options) => hull(options.iter().map(|c| c.bounds())),
            Convention::Contracted { reason, .. } if reason.shows_nothing() => {
                (HandValuation::MIN, HandValuation::MAX)
            }
            Convention::Contracted { min, max, .. } | Convention::Explored { min, max, .. } => {
                (*min, *max)
            }
            Convention::SlamAsk { asking, .. } => (asking.min, HandValuation::MAX),
            Convention::Judging { call, situation, deal_again, .. } => situation.bounds(*call, *deal_again),
            Convention::Ordered { .. } | Convention::Contract { .. } | Convention::Judged { .. } => {
                (HandValuation::MIN, HandValuation::MAX)
            }
        }
    }
    /// What this bid probably shows: its [`Convention::bounds`], but for a
    /// bid of the judgement's the probable range of the hands with which it
    /// is made rather than all of them (`compete::Situation::probable`).
    /// The told judgement counts partner by it, and people are told it.
    fn probable(&self) -> (HandValuation, HandValuation) {
        match self {
            Convention::Judging { call, situation, deal_again, .. } => situation.probable_bounds(*call, *deal_again),
            Convention::Either(options) => hull(options.iter().map(|c| c.probable())),
            _ => self.bounds(),
        }
    }
    /// Does `hand` fit this bid?
    fn fits(&self, hand: &Hand) -> bool {
        match self {
            Convention::Rule { fits, .. } => fits.iter().any(|f| f.holds(hand)),
            Convention::Either(options) => options.iter().any(|c| c.fits(hand)),
            Convention::Contracted {
                min,
                max,
                reason,
                choice,
                ..
            } => contracted_fits(min, max, reason, choice, hand, true),
            Convention::Explored {
                min,
                max,
                exploration,
                ..
            } => explored_fits(min, max, exploration, hand),
            Convention::SlamAsk { asking, .. } => asking_fits(asking, hand),
            Convention::Judging { call, situation, .. } => hand.judged && situation.best(hand) == *call,
            _ => {
                let (min, max) = self.bounds();
                hand.within(min, max)
            }
        }
    }
    /// Does this describe a hand, as far as partner can tell?  It does if the
    /// hand fits it, or, for what the contract rules make of a bid, if the
    /// hand lies within its bounds, whatever led the robot to choose it.
    #[cfg(test)]
    fn describes(&self, hand: &Hand) -> bool {
        match self {
            Convention::Contracted { min, max, .. } | Convention::Explored { min, max, .. } => {
                hand.within(*min, *max)
            }
            Convention::Judging { .. } => {
                let (min, max) = self.bounds();
                hand.within(min, max)
            }
            Convention::SlamAsk { .. } => true,
            Convention::Either(options) => options.iter().any(|c| c.describes(hand)),
            c => c.fits(hand),
        }
    }
    /// Does a hand fit what the contract rules make of a bid, when nothing
    /// else fits, so that it bids the contract it knows rather than explore?
    fn fits_when_nothing_explores(&self, hand: &HandValuation) -> bool {
        match self {
            Convention::Contracted {
                min,
                max,
                reason,
                choice,
                ..
            } => contracted_fits(min, max, reason, choice, hand, false),
            _ => false,
        }
    }
    /// The bounds on the hand that made the last of `actual_bids`.
    fn valuation(&self, actual_bids: &[Bid]) -> (HandValuation, HandValuation) {
        self.refine(actual_bids)
            .map_or((HandValuation::MIN, HandValuation::MAX), |c| c.bounds())
    }
    fn check_forcing(&self, actual_bids: &[Bid]) -> Forcing {
        self.refine(actual_bids)
            .map_or(Forcing::Passable, |c| c.is_forcing())
    }
    /// What the last of `actual_bids` means: the entry that describes it, or
    /// `Either` of them when several do.
    ///
    /// A bidder with an aggression reads every bid as the system has it.
    pub fn refine(&self, actual_bids: &[Bid]) -> Option<Convention> {
        if let Some(system) = self.system() {
            return system.refine(actual_bids);
        }
        if let Convention::Ordered { meanings, .. } = self {
            return meanings.get(actual_bids, || self.refine_afresh(actual_bids));
        }
        self.refine_afresh(actual_bids)
    }
    fn refine_afresh(&self, actual_bids: &[Bid]) -> Option<Convention> {
        let auction = bids_string(actual_bids);
        let default = self.default_for(&auction, actual_bids);
        let mut found: Vec<Convention> = self
            .candidates(actual_bids, &auction)
            .into_iter()
            .filter(|&i| self.entries()[i].matches(actual_bids))
            .filter_map(|i| self.resolve(i, actual_bids, default))
            .collect();
        match found.len() {
            0 => None,
            1 => found.pop(),
            _ => Some(Convention::Either(found)),
        }
    }
    /// The index of the default for the last bid of `auction`, whose bids are
    /// `bids`: the first `Forced`, `Contract` or `Judged` entry of this table
    /// to match it, when no `Simple` or `Rule` entry does.  A `Contract` entry
    /// matches only when the contract rules give the bid a meaning.
    fn default_for(&self, auction: &str, bids: &[Bid]) -> Option<usize> {
        let mut default = None;
        for i in self.candidates(bids, auction) {
            match &self.entries()[i] {
                Convention::Simple { auctions, .. } | Convention::Rule { auctions, .. }
                    if auctions.matches(bids) =>
                {
                    return None;
                }
                Convention::Forced { auctions, .. } if default.is_none() && auctions.matches(bids) => {
                    default = Some(i);
                }
                Convention::Contract { auctions, .. }
                    if default.is_none() && auctions.matches(bids) && self.rules_decide(bids) =>
                {
                    default = Some(i);
                }
                Convention::Judged { auctions, .. }
                    if default.is_none() && auctions.matches(bids) && compete::weighs(self, bids) =>
                {
                    default = Some(i);
                }
                _ => (),
            }
        }
        default
    }
    /// The caution of this table's judgement ([`compete::CAUTION`]) and
    /// whether it counts partner as the calls have told it
    /// (`Convention::Judged`'s `told`).
    fn judgement(&self) -> (f64, bool) {
        self.entries()
            .iter()
            .find_map(|e| match e {
                Convention::Judged { caution, told, .. } => Some((*caution, *told)),
                _ => None,
            })
            .unwrap_or((0.0, false))
    }

    /// This table with its judgement counting partner as the calls have
    /// told it, if `told`, or over partner's hands dealt to fit them.
    #[cfg(test)]
    pub(crate) fn judging_as_told(&self, told: bool) -> Convention {
        let mut table = Convention::new("judging as told");
        for entry in self.entries() {
            table.add(match entry {
                Convention::Judged { the_name, auctions, caution, ask, .. } => Convention::Judged { the_name, auctions: auctions.clone(), caution: *caution, told, ask: *ask },
                other => other.clone(),
            });
        }
        table
    }

    /// This table with its judgement making no penalty doubles.
    #[cfg(test)]
    pub(crate) fn without_penalty_doubles(&self) -> Convention {
        let mut table = Convention::new("without penalty doubles");
        for entry in self.entries() {
            table.add(match entry {
                Convention::Judged { the_name, caution, told, ask, .. } if entry.gives_way() => Convention::Judged { the_name, auctions: judged_auctions(false, ask.is_some()), caution: *caution, told: *told, ask: *ask },
                other => other.clone(),
            });
        }
        table
    }

    /// How partner answers the judgement's ask for aces or key cards before
    /// a slam (`Convention::Judged`'s `ask`), if it asks.
    pub(crate) fn slam_ask(&self) -> Option<compete::asking::Scheme> {
        self.entries().iter().find_map(|e| match e {
            Convention::Judged { ask, .. } => *ask,
            _ => None,
        })
    }

    /// Whether this table has a `Judged` entry, for the calls that it weighs.
    fn judges(&self) -> bool {
        self.entries().iter().any(|e| matches!(e, Convention::Judged { .. }))
    }
    /// Whether the last of `bids` is a call of the competitive judgement,
    /// which a replay of the auction checks only by what it shows: replaying
    /// the judgement would deal partner's hands for each deal it tries.
    #[cfg(any(test, feature = "benchmarks"))]
    pub(crate) fn judged(&self, bids: &[Bid]) -> bool {
        matches!(self.refine(bids), Some(Convention::Judging { .. }))
    }
    /// The situation that the competitive judgement weighs after `history`,
    /// if it weighs it, remembered with the table's meanings.  It weighs only
    /// the calls that it may make, those for which a `Judged` entry is the
    /// default, so that when the call it likes best means something else, it
    /// makes the best of those it may.
    fn situation(&self, history: &[Bid]) -> Option<Arc<compete::Situation>> {
        let Convention::Ordered { meanings, .. } = self else { return None };
        meanings.situation(history, || {
            let mut bids = history.to_vec();
            bids.push(Bid::Pass);
            let calls = legal_bids(history)
                .into_iter()
                .filter(|&call| {
                    *bids.last_mut().unwrap() = call;
                    self.default_for(&bids_string(&bids), &bids).is_some_and(|i| matches!(self.entries()[i], Convention::Judged { .. }))
                })
                .collect();
            compete::Situation::new(self, history, calls).map(Arc::new)
        })
    }
    /// What the entry at `index` of this table says about the last of
    /// `bids`, whose `bids_string` is `auction`, if it describes it.
    /// `Forced`, `Contract` and `Judged` entries are defaults: only `default`, from
    /// `default_for`, describes a bid, and a `Forced` one only if partner
    /// forced.
    fn resolve(&self, index: usize, bids: &[Bid], default: Option<usize>) -> Option<Convention> {
        let in_table = matches!(self, Convention::Ordered { .. });
        let is_default = default == Some(index);
        let entry = &self.entries()[index];
        match entry {
            Convention::Simple { auctions, .. } => auctions.matches(bids).then(|| entry.clone()),
            Convention::Rule {
                auctions,
                the_description,
                the_name,
                fits,
                forcing,
            } if auctions.matches(bids) => Some(Convention::Rule {
                auctions: auctions.clone(),
                the_description: the_description.clone(),
                the_name,
                fits: fits
                    .iter()
                    .map(|f| {
                        if f.limit {
                            self.limit(bids, f)
                        } else {
                            f.clone()
                        }
                    })
                    .collect(),
                forcing: *forcing,
            }),
            Convention::Judged { the_name, auctions, .. } if auctions.matches(bids) => {
                if !in_table {
                    return Some(entry.clone());
                }
                if !is_default {
                    return None;
                }
                let (&call, history) = bids.split_last().unwrap();
                if let Some((scheme, trumps)) = compete::answering(self, history) {
                    let step = compete::asking::answers().iter().position(|&a| a == call)?;
                    return Some(Convention::Rule {
                        auctions: Auctions::empty(),
                        the_description: format_as!(HTML, scheme.describe(step, trumps)),
                        the_name: scheme.name(),
                        fits: scheme.fits(step, trumps),
                        forcing: Forcing::Passable,
                    });
                }
                let situation = self.situation(history)?;
                // A double that nothing else describes is for penalty where
                // the judgement weighs one.
                let the_name = if call == Bid::Double && situation.weighs_a_double() { "Penalty double" } else { the_name };
                Some(Convention::Judging { the_name, call, situation, deal_again: true })
            }
            Convention::Forced { auctions, .. } if auctions.matches(bids) => {
                if in_table && (!is_default || self.partner_forcing(bids) == Forcing::Passable) {
                    return None;
                }
                Some(entry.clone())
            }
            Convention::Contract { the_name, auctions } if auctions.matches(bids) => {
                if !in_table || !is_default {
                    return None;
                }
                self.contract_meaning(bids, the_name)
            }
            Convention::Ordered { .. } => entry.refine(bids),
            _ => None,
        }
    }
    /// How forcing partner's earlier bids were. A game force sticks once
    /// seen; otherwise the result is the forcing level of partner's first
    /// bid.  Passes before that, in third or fourth seat, do not count.
    fn partner_forcing(&self, actual_bids: &[Bid]) -> Forcing {
        // Partner's calls, most recent first.
        let calls: Vec<&[Bid]> = earlier_auctions(actual_bids, 2).collect();
        let first_passes = calls
            .iter()
            .rev()
            .take_while(|bids| bids.last() == Some(&Bid::Pass))
            .count();
        let mut forcing = Forcing::Passable;
        for bids in &calls[..calls.len() - first_passes] {
            if forcing != Forcing::GameForcing {
                forcing = self.check_forcing(bids);
            }
        }
        forcing
    }
    pub fn refine2(&self, bid: Bid, otherbids: &[Bid]) -> Option<Convention> {
        let mut bids = otherbids.to_vec();
        bids.push(bid);
        self.refine(&bids)
    }
    /// Does this convention apply to the last bid in this sequence?
    pub fn applies(&self, actual_bids: &[Bid]) -> bool {
        self.refine(actual_bids).is_some()
    }
    /// A short description of the meaning of this bid.
    pub fn description(&self) -> FormattedString<HTML> {
        match self {
            Convention::Simple {
                the_name,
                the_description,
                max,
                min,
                forcing,
                ..
            } => {
                format_as!(HTML,
                    "<strong>" the_name "</strong><br/>"
                point_ranges(min, max) ""
                suit_ranges(min, max)
                ""
                the_description
                ""
                forcing
                )
            }
            Convention::Rule {
                the_name,
                the_description,
                fits,
                forcing,
                ..
            } => {
                let fits = fits
                    .iter()
                    .map(|f| {
                        let fit = f.describe().into_string();
                        fit.trim_end_matches("<br/>").to_string()
                    })
                    .collect::<Vec<_>>()
                    .join(OR);
                format_as!(HTML,
                    "<strong>" the_name "</strong><br/>"
                    FormattedString::<HTML>::from_formatted(fits) "<br/>"
                    the_description ""
                    forcing
                )
            }
            Convention::Forced { the_name, .. } => {
                format_as!(HTML, "<strong><i>" the_name "</i></strong>")
            }
            Convention::Contract { the_name, .. } | Convention::Judged { the_name, .. } => {
                format_as!(HTML, "<strong>" the_name "</strong>")
            }
            Convention::Judging { the_name, call, situation, .. } => {
                // The judgement is how the robot chooses, not a convention a
                // player knows by name, so only an invitation and a penalty
                // double have a heading.
                let (min, max) = self.probable();
                if let Some(invitation) = situation.invitation_by(*call) {
                    return format_as!(HTML,
                        "<strong>Invites " invitation.game "</strong><br/>"
                        suit_ranges(&min, &max) ""
                        invitation.asks()
                    );
                }
                let what = if *call == Bid::Pass {
                    "Passing scores best: defending their contract, by the chances of the points sheet."
                } else {
                    "It scores best of the bids that nothing else describes and passing, by the chances of the points sheet."
                };
                // The probable range is what the bid is read as; the robot
                // makes it with the whole band.
                let (least, most) = self.bounds();
                let band = if (least.hcp, most.hcp) == (min.hcp, max.hcp) || most.hcp == HandValuation::MAX.hcp {
                    String::new()
                } else {
                    format!(" About two hands in three that make it hold those points; the robot makes it with {}–{} hcp.", least.hcp, most.hcp)
                };
                if *the_name == JUDGEMENT {
                    format_as!(HTML, suit_ranges(&min, &max) "" what "" band)
                } else {
                    format_as!(HTML,
                        "<strong>" the_name "</strong><br/>"
                        suit_ranges(&min, &max) ""
                        what "" band
                    )
                }
            }
            Convention::Contracted {
                the_name, reason, ..
            } => {
                let (min, max) = self.bounds();
                format_as!(HTML,
                    "<strong>" the_name "</strong><br/>"
                    point_ranges(&min, &max) ""
                    suit_ranges(&min, &max) ""
                    reason.text()
                )
            }
            Convention::Explored {
                the_name,
                min,
                max,
                exploration,
            } => {
                format_as!(HTML,
                    "<strong>" the_name "</strong><br/>"
                    suit_ranges(min, max) ""
                    exploration.text()
                )
            }
            Convention::SlamAsk { the_name, asking } => {
                format_as!(HTML, "<strong>" the_name "</strong><br/>" asking.text())
            }
            Convention::Ordered { the_name, .. } => {
                FormattedString::from_formatted(the_name.to_string())
            }
            Convention::Either(options) => FormattedString::from_formatted(
                options
                    .iter()
                    .map(|c| c.description().into_string())
                    .collect::<Vec<_>>()
                    .join(OR),
            ),
        }
    }
    /// Name of the convention, as plain text.
    pub(crate) fn the_name(&self) -> &'static str {
        match self {
            Convention::Simple { the_name, .. }
            | Convention::Rule { the_name, .. }
            | Convention::Forced { the_name, .. }
            | Convention::Contract { the_name, .. }
            | Convention::Contracted { the_name, .. }
            | Convention::Explored { the_name, .. }
            | Convention::SlamAsk { the_name, .. }
            | Convention::Judged { the_name, .. }
            | Convention::Judging { the_name, .. }
            | Convention::Ordered { the_name, .. } => the_name,
            Convention::Either(options) => options[0].the_name(),
        }
    }
    /// Name of the convention
    pub fn name(&self) -> FormattedString<HTML> {
        match self {
            Convention::Simple { the_name, .. } => format_as!(HTML, the_name),
            Convention::Rule { the_name, .. } => format_as!(HTML, the_name),
            Convention::Forced { the_name, .. } => format_as!(HTML, the_name),
            Convention::Contract { the_name, .. }
            | Convention::Contracted { the_name, .. }
            | Convention::Explored { the_name, .. }
            | Convention::SlamAsk { the_name, .. }
            | Convention::Judged { the_name, .. }
            | Convention::Judging { the_name, .. } => format_as!(HTML, the_name),
            Convention::Ordered { the_name, .. } => format_as!(HTML, the_name),
            Convention::Either(options) => options[0].name(),
        }
    }
    /// How forcing is this bid?  When several entries describe it, the most
    /// forcing of them.
    fn is_forcing(&self) -> Forcing {
        match self {
            Convention::Simple { forcing, .. } | Convention::Rule { forcing, .. } => *forcing,
            Convention::Contract { .. }
            | Convention::Contracted { .. }
            | Convention::Judged { .. } => Forcing::Passable,
            // The judgement's ask: partner answers it.
            Convention::Judging { call, situation, .. } if *call == compete::asking::ASK && situation.asking().is_some() => Forcing::Forcing,
            Convention::Judging { .. } => Forcing::Passable,
            Convention::Forced { .. } => Forcing::Forced,
            Convention::Explored { .. } => Forcing::GameForcing,
            Convention::SlamAsk { .. } => Forcing::Forcing,
            Convention::Ordered { .. } => Forcing::Passable,
            Convention::Either(options) => options.iter().map(|c| c.is_forcing()).max().unwrap(),
        }
    }

    /// A new convention
    fn new(name: &'static str) -> Self {
        Convention::Ordered {
            the_name: name,
            conventions: Vec::new(),
            by_bid: Default::default(),
            meanings: Meanings::default(),
            explanations: Vec::new(),
            counting: None,
        }
    }
    /// Have this table say `explanation` of how it bids, after what it
    /// already says.
    fn explain(&mut self, explanation: Explanation) {
        match self {
            Convention::Ordered { explanations, .. } => explanations.push(explanation),
            _ => panic!("only a table explains how it bids"),
        }
    }
    /// What this table says about how it bids, in the order it was told.
    pub fn explanations(&self) -> &[Explanation] {
        match self {
            Convention::Ordered { explanations, .. } => explanations,
            _ => &[],
        }
    }
    /// Add another possibility to the OrderedConvention
    fn add(&mut self, convention: Convention) {
        match self {
            Convention::Ordered {
                conventions,
                by_bid,
                meanings,
                ..
            } => {
                meanings.clear();
                for key in convention.bids_described() {
                    by_bid.entry(key).or_default().push(conventions.len());
                }
                conventions.push(convention);
            }
            _ => {
                let s = self.clone();
                *self = Convention::new("");
                self.add(s);
                self.add(convention);
            }
        }
    }
    /// The bids this entry can describe, as `bids_string` writes them, or
    /// `*` if it could be any.
    fn bids_described(&self) -> Vec<String> {
        let auctions = match self.auctions() {
            Some(auctions) => auctions,
            None => return vec!["*".to_string()],
        };
        let mut bids = Vec::new();
        for pattern in auctions.patterns() {
            match pattern.last_bid() {
                Some(bid) => bids.push(bids_string(&[bid]).trim().to_string()),
                None => return vec!["*".to_string()],
            }
        }
        bids.sort();
        bids.dedup();
        bids
    }
    /// The indices of the entries that might describe the last bid of
    /// `auction`, in order.
    /// The entries that may describe the last of `bids`, whose
    /// `bids_string` is `auction`, in table order.  In the judgement's ask
    /// for aces or key cards ([`compete::in_ask`]), only its own entries.
    fn candidates(&self, bids: &[Bid], auction: &str) -> Vec<usize> {
        match self {
            Convention::Ordered { by_bid, .. } => {
                let last = auction.rsplit(' ').next().unwrap_or("");
                let mut found: Vec<usize> = [last, "*"]
                    .iter()
                    .filter_map(|key| by_bid.get(*key))
                    .flatten()
                    .cloned()
                    .collect();
                found.sort_unstable();
                if bids.split_last().is_some_and(|(_, history)| compete::in_ask(self, history)) {
                    found.retain(|&i| matches!(self.entries()[i], Convention::Judged { .. }));
                }
                found
            }
            _ => vec![0],
        }
    }
    /// Add the entries of `table` after those already here, and likewise
    /// what it says about how it bids.
    fn append(&mut self, table: Convention) {
        for entry in table.entries().iter().cloned() {
            self.add(entry);
        }
        for explanation in table.explanations().iter().cloned() {
            self.explain(explanation);
        }
    }
    /// The auctions that an entry describes.
    fn auctions(&self) -> Option<&Auctions> {
        match self {
            Convention::Simple { auctions, .. }
            | Convention::Rule { auctions, .. }
            | Convention::Forced { auctions, .. }
            | Convention::Contract { auctions, .. }
            | Convention::Judged { auctions, .. } => Some(auctions),
            _ => None,
        }
    }
    /// This entry, matching only `pattern`.
    fn with_pattern(&self, pattern: &Pattern) -> Convention {
        let mut entry = self.clone();
        match &mut entry {
            Convention::Simple { auctions, .. }
            | Convention::Rule { auctions, .. }
            | Convention::Forced { auctions, .. }
            | Convention::Contract { auctions, .. }
            | Convention::Judged { auctions, .. } => *auctions = Auctions::of(pattern.clone()),
            _ => unreachable!(),
        }
        entry
    }
    /// This table, sorted most forcing first and, among equally forcing
    /// entries, highest bid first, so that the robot bids the most forcing
    /// bid that fits and, among those, the highest.  Sheets is written that
    /// way.  An entry whose auctions are several patterns becomes an entry for
    /// each, so that each has one place in the order.
    ///
    /// Panics if an entry's patterns do not each end in one bid.
    fn most_forcing_then_highest(self) -> Convention {
        let mut keyed = Vec::new();
        for entry in self.entries() {
            let auctions = entry.auctions().expect("only entries can be sorted");
            for pattern in auctions.patterns() {
                let bid = pattern
                    .last_bid()
                    .unwrap_or_else(|| panic!("no final bid in {}", pattern.source()));
                let key = (entry.is_forcing(), bid);
                keyed.push((key, entry.with_pattern(pattern)));
            }
        }
        keyed.sort_by_key(|&(key, _)| std::cmp::Reverse(key));
        let mut sorted = Convention::new(match &self {
            Convention::Ordered { the_name, .. } => the_name,
            _ => "",
        });
        for (_, entry) in keyed {
            sorted.add(entry);
        }
        for explanation in self.explanations().iter().cloned() {
            sorted.explain(explanation);
        }
        sorted
    }
}

impl Convention {
    /// Notrump openings with Stayman, Jacoby transfers and invitations.  The
    /// maximum `(hcp, shcp, lhcp)` for a 2NT opening is `two_nt_max`, and
    /// Stayman takes at least `stayman_hcp` points.
    fn add_notrump(&mut self, two_nt_max: (u8, u8, u8), stayman_hcp: u8) {
        let sheets = self;
        use bridge_deck::Suit::*;
        let max = HandValuation::MAX;
        let min = HandValuation::MIN;
        let mut min_nt = min;
        min_nt.length = [2, 2, 2, 2].into();
        let mut max_nt = max;
        max_nt.length = [5, 5, 5, 5].into();
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*1N$"]).unwrap(),
            max: max_nt.with_hcp(17).with_shcp(18).with_lhcp(18),
            min: min_nt.with_hcp(15).with_shcp(15).with_lhcp(15),
            the_description: format_as!(HTML, ""),
            the_name: "Opening 1NT",
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*2N$"]).unwrap(),
            max: max_nt
                .with_hcp(two_nt_max.0)
                .with_shcp(two_nt_max.1)
                .with_lhcp(two_nt_max.2),
            min: min_nt.with_hcp(20).with_shcp(20).with_lhcp(20),
            the_description: format_as!(HTML, ""),
            the_name: "Opening 2NT",
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            // Where the next opponent passes, the judgement invites.
            auctions: Auctions::new([r"^(P )*1N X 2N$"]).unwrap(),
            max: max.with_hcp(10),
            min: min.with_hcp(8),
            the_description: format_as!(HTML, ""),
            the_name: "Game invite",
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*1N [PX] 4N$"]).unwrap(),
            max: max.with_hcp(17),
            min: min.with_hcp(16),
            the_description: format_as!(HTML, ""),
            the_name: "Slam invite",
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*2N [PX] 3N$"]).unwrap(),
            max: max.with_hcp(10),
            min: min.with_hcp(5),
            the_description: format_as!(HTML, ""),
            the_name: "Game after 2N opening",
            forcing: Forcing::Passable,
        });
        // Stayman needs a four card major, so that a hand without one bids
        // notrump.
        let with_four = |major: Suit| {
            let mut min = min.with_hcp(stayman_hcp);
            min.length[major] = 4;
            Fit::new(min, max)
        };
        sheets.add(Convention::Rule {
            auctions: Auctions::new([r"^(P )*(1N [PX] 2|2N [PX] 3)C$"]).unwrap(),
            fits: vec![with_four(Hearts), with_four(Spades)],
            the_description: format_as!(HTML, "4-card major?"),
            the_name: "Stayman",
            forcing: Forcing::Forcing,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*(1N [PX] 2C [PX] 2|2N [PX] 3C [PX] 3)D$"]).unwrap(),
            max: HandValuation {
                length: [13, 13, 3, 3].into(),
                ..max
            },
            min,
            the_description: format_as!(HTML, ""),
            the_name: "Stayman response",
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*(1N [PX] 2C [PX] 2|2N [PX] 3C [PX] 3)H$"]).unwrap(),
            max,
            min: HandValuation {
                length: [0, 0, 4, 0].into(),
                ..min
            },
            the_description: format_as!(HTML, ""),
            the_name: "Stayman response",
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*(1N [PX] 2C [PX] 2|2N [PX] 3C [PX] 3)S$"]).unwrap(),
            max: HandValuation {
                length: [13, 13, 3, 13].into(),
                ..max
            },
            min: HandValuation {
                length: [0, 0, 0, 4].into(),
                ..min
            },
            the_description: format_as!(HTML, "4+ spades, at most 3 hearts"),
            the_name: "Stayman response",
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*(1N [PX] 2|2N [PX] 3)D$"]).unwrap(),
            max,
            min: HandValuation {
                length: [0, 0, 5, 0].into(),
                ..min
            },
            the_description: format_as!(HTML, ""),
            the_name: "Jacoby transfer",
            forcing: Forcing::Forcing,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*(1N [PX] 2|2N [PX] 3)H$"]).unwrap(),
            max,
            min: HandValuation {
                length: [0, 0, 0, 5].into(),
                ..min
            },
            the_description: format_as!(HTML, ""),
            the_name: "Jacoby transfer",
            forcing: Forcing::Forcing,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([
                r"^(P )*1N [PX] 2D [PX] 2H$",
                r"^(P )*1N [PX] 2H [PX] 2S$",
                r"^(P )*2N [PX] 3D [PX] 3H$",
                r"^(P )*2N [PX] 3H [PX] 3S$",
            ])
            .unwrap(),
            max,
            min,
            the_description: format_as!(HTML, ""),
            the_name: "Jacoby transfer response",
            forcing: Forcing::Passable,
        });
    }

    /// The strong artificial 2C opening and its responses, as `strong` sets
    /// them out.
    fn add_strong_two_clubs(&mut self, strong: StrongTwo) {
        let StrongTwo {
            base,
            two_notrump_rebid,
            natural_after_double,
        } = strong;
        let sheets = self;
        // The waiting response, 2D.  With `natural_after_double`, as the
        // SAYC booklet has it, a double cancels it: 2D is then natural and
        // positive, and a pass waits.
        let waiting = if natural_after_double {
            "2C (P 2D|X P)"
        } else {
            "2C [PX] 2D"
        };
        // Where 3D is the positive response in diamonds.
        let diamonds = if natural_after_double { "P" } else { "[PX]" };
        use bridge_deck::Suit::*;
        let max = HandValuation::MAX;
        let min = HandValuation::MIN;
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*2C$"]).unwrap(),
            max,
            min: min.with_lhcp(base),
            the_description: format_as!(HTML, base "+ points"),
            the_name: "Strong two",
            forcing: Forcing::GameForcing,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([format!(r"^(P )*{waiting}$")]).unwrap(),
            max: max.with_lhcp(7),
            min,
            the_description: format_as!(HTML, ""),
            the_name: "Weak response",
            forcing: Forcing::Passable,
        });
        {
            let (lo, hi) = (
                HandValuation {
                    length: [0, 0, 0, 5].into(),
                    ..min
                },
                max,
            );
            sheets.add(Convention::Rule {
                auctions: Auctions::new([format!(r"^(P )*{waiting} [PX] 2S$")]).unwrap(),
                the_description: format_as!(HTML, "5+ spades, at least as long as hearts"),
                the_name: "Strong two rebid",
                fits: vec![Fit::new(lo, hi).with(ShapeRule::AtLeastAsLong(Spades, Hearts))],
                forcing: Forcing::Passable,
            });
        }
        {
            let (lo, hi) = (
                HandValuation {
                    length: [0, 0, 5, 0].into(),
                    ..min
                },
                max,
            );
            sheets.add(Convention::Rule {
                auctions: Auctions::new([format!(r"^(P )*{waiting} [PX] 2H$")]).unwrap(),
                the_description: format_as!(HTML, "5+ hearts, longer than spades"),
                the_name: "Strong two rebid",
                fits: vec![Fit::new(lo, hi).with(ShapeRule::Longer(Hearts, Spades))],
                forcing: Forcing::Passable,
            });
        }
        {
            let (lo, hi) = (
                HandValuation {
                    length: [5, 0, 0, 0].into(),
                    ..min
                },
                HandValuation {
                    length: [13, 13, 4, 4].into(),
                    ..max
                },
            );
            sheets.add(Convention::Rule {
                auctions: Auctions::new([format!(r"^(P )*{waiting} [PX] 3C$")]).unwrap(),
                the_description: format_as!(
                    HTML,
                    "5+ clubs, longer than diamonds, no 5 card major"
                ),
                the_name: "Strong two rebid",
                fits: vec![Fit::new(lo, hi).with(ShapeRule::Longer(Clubs, Diamonds))],
                forcing: Forcing::Passable,
            });
        }
        {
            let (lo, hi) = (
                HandValuation {
                    length: [0, 5, 0, 0].into(),
                    ..min
                },
                HandValuation {
                    length: [13, 13, 4, 4].into(),
                    ..max
                },
            );
            sheets.add(Convention::Rule {
                auctions: Auctions::new([format!(r"^(P )*{waiting} [PX] 3D$")]).unwrap(),
                the_description: format_as!(
                    HTML,
                    "5+ diamonds, at least as long as clubs, no 5 card major"
                ),
                the_name: "Strong two rebid",
                fits: vec![Fit::new(lo, hi).with(ShapeRule::AtLeastAsLong(Diamonds, Clubs))],
                forcing: Forcing::GameForcing,
            });
        }
        if two_notrump_rebid {
            sheets.add(Convention::Simple {
                auctions: Auctions::new([format!(r"^(P )*{waiting} [PX] 2N$")]).unwrap(),
                max: max.with_lhcp(base + 1),
                min: min.with_lhcp(base),
                the_description: format_as!(HTML, ""),
                the_name: "Game invite",
                forcing: Forcing::Passable,
            });
        }
        sheets.add(Convention::Simple {
            auctions: Auctions::new([format!(r"^(P )*{waiting} [PX] 3N$")]).unwrap(),
            max: max.with_lhcp(base + 4),
            min: min.with_lhcp(base + 2),
            the_description: format_as!(HTML, ""),
            the_name: "Strong two rebid",
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([format!(r"^(P )*{waiting} ..? 4N$")]).unwrap(),
            max: max.with_lhcp(base + 7),
            min: min.with_lhcp(base + 5),
            the_description: format_as!(HTML, ""),
            the_name: "Strong two rebid",
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([format!(r"^(P )*{waiting} ..? 5N$")]).unwrap(),
            max: max.with_lhcp(base + 9),
            min: min.with_lhcp(base + 8),
            the_description: format_as!(HTML, ""),
            the_name: "Strong two rebid",
            forcing: Forcing::Passable,
        });
        if natural_after_double {
            sheets.add(Convention::Simple {
                auctions: Auctions::new([r"^(P )*2C X 2D$"]).unwrap(),
                max,
                min: HandValuation {
                    length: [0, 5, 0, 0].into(),
                    hcp_in_suit: [0, 3, 0, 0].into(),
                    hcp: 8,
                    ..min
                },
                the_description: format_as!(HTML, ""),
                the_name: "Strong response",
                forcing: Forcing::GameForcing,
            });
        }
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*2C [PX] 2H$"]).unwrap(),
            max,
            min: HandValuation {
                length: [0, 0, 5, 0].into(),
                hcp_in_suit: [0, 0, 3, 0].into(),
                hcp: 8,
                ..min
            },
            the_description: format_as!(HTML, ""),
            the_name: "Strong response",
            forcing: Forcing::GameForcing,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*2C [PX] 2S$"]).unwrap(),
            max,
            min: HandValuation {
                length: [0, 0, 0, 5].into(),
                hcp_in_suit: [0, 0, 0, 3].into(),
                hcp: 8,
                ..min
            },
            the_description: format_as!(HTML, ""),
            the_name: "Strong response",
            forcing: Forcing::GameForcing,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*2C [PX] 3C$"]).unwrap(),
            max,
            min: HandValuation {
                length: [5, 0, 0, 0].into(),
                hcp_in_suit: [3, 0, 0, 0].into(),
                hcp: 8,
                ..min
            },
            the_description: format_as!(HTML, ""),
            the_name: "Strong response",
            forcing: Forcing::GameForcing,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([format!(r"^(P )*2C {diamonds} 3D$")]).unwrap(),
            max,
            min: HandValuation {
                length: [0, 5, 0, 0].into(),
                hcp_in_suit: [0, 3, 0, 0].into(),
                hcp: 8,
                ..min
            },
            the_description: format_as!(HTML, ""),
            the_name: "Strong response",
            forcing: Forcing::GameForcing,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*2C [PX] 2N$"]).unwrap(),
            max: HandValuation {
                length: [5, 5, 5, 5].into(),
                ..max
            },
            min: HandValuation {
                hcp: 8,
                length: [2, 2, 2, 2].into(),
                ..min
            },
            the_description: format_as!(HTML, ""),
            the_name: "Strong response",
            forcing: Forcing::GameForcing,
        });
    }

    /// Weak twos in the red suits and spades, and weak threes.
    fn add_preempts(&mut self) {
        let sheets = self;
        use bridge_deck::Suit::*;
        let max = HandValuation::MAX;
        let min = HandValuation::MIN;
        for opening in [Diamonds, Hearts, Spades].iter().cloned() {
            let mut max = max.with_hcp(10).with_lhcp(12);
            max.length[opening] = 6;
            let mut min = min.with_hcp(5);
            min.length[opening] = 6;
            min.hcp_in_suit[opening] = 4;
            sheets.add(Convention::Simple {
                auctions: Auctions::new([&format!(r"^(P )?(P )?2{:?}$", opening)]).unwrap(),
                max,
                min,
                the_description: format_as!(HTML, ""),
                the_name: "Weak two",
                forcing: Forcing::Passable,
            });
        }
        for opening in [Clubs, Diamonds, Hearts, Spades].iter().cloned() {
            let mut max = max.with_hcp(9).with_lhcp(12);
            max.length[opening] = 7;
            let mut min = min.with_hcp(5);
            min.length[opening] = 7;
            min.hcp_in_suit[opening] = 4;
            sheets.add(Convention::Simple {
                auctions: Auctions::new([&format!(r"^(P )?(P )?3{:?}$", opening)]).unwrap(),
                max,
                min,
                the_description: format_as!(HTML, ""),
                the_name: "Weak three",
                forcing: Forcing::Passable,
            });
        }
    }

    /// Splinters: a double jump in a new suit over a one-level opening,
    /// which raises opener's suit to game and shows at most one card in the
    /// suit bid, with no honour above the jack, and 10 to 12 high card
    /// points outside it.  A splinter takes four trumps, or `club_trumps`
    /// over 1C, and over a minor denies a four card major.  Over 1D, 4C is
    /// not a splinter, since it goes past 3NT.  The entries say nothing
    /// about opener's answer.
    fn add_splinters(&mut self, club_trumps: u8) {
        use bridge_deck::Suit::*;
        for opening in Suit::ALL {
            let trumps = if opening == Clubs { club_trumps } else { 4 };
            let shorts = Suit::ALL
                .into_iter()
                .filter(|&short| short != opening && (opening, short) != (Diamonds, Clubs));
            for short in shorts {
                let mut min = HandValuation::MIN.with_hcp(10);
                min.length[opening] = trumps;
                min.hcp_outside_suit[short] = 10;
                let mut max = HandValuation::MAX.with_hcp(12);
                max.length[short] = 1;
                max.hcp_in_suit[short] = 1;
                if opening < Hearts {
                    // Deny a four card major, but not in the splinter suit,
                    // which the singleton limit above already bounds.
                    for major in [Hearts, Spades].into_iter().filter(|&major| major != short) {
                        max.length[major] = 3;
                    }
                }
                let level = if short > opening { 3 } else { 4 };
                self.add(Convention::Simple {
                    the_name: "Splinter",
                    auctions: Auctions::new([&format!(
                        "^(P )*1{opening:?} [PX] {level}{short:?}$"
                    )])
                    .unwrap(),
                    the_description: format_as!(
                        HTML,
                        format!("{trumps}+ card support, a singleton or void")
                    ),
                    max,
                    min,
                    forcing: Forcing::GameForcing,
                });
            }
        }
    }

    /// Passing and natural bids in a suit or notrump, up to game or of a
    /// slam, weighed by the judgement (see `compete`) once somebody has bid.
    fn add_judged_bids(&mut self, ask: Option<compete::asking::Scheme>) {
        if let Some(scheme) = ask {
            self.explain(compete::asking::explanation(scheme));
        }
        self.explain(Explanation::new(
            "Passing, bidding and competing",
            [
                "When somebody has bid and no page describes your call, the robots choose \
              between passing and a natural bid in a suit or notrump, up to game, or of a \
              slam: the one that they expect to score best against passing.  They bid \
              notrump with any hand, and a suit where they hold six cards, or eight with the \
              fewest that partner has shown.  The chances come from the points sheet below.  \
              A bid is made only with a hand whose high card points are among those that it \
              shows, so that partner can rely on what it says.",
                "Over partner's forcing bid, or below game once your side has forced to it, \
              only games and slams are weighed.  Where they may not pass but would rather, \
              there or when a pass would let the opponents play, they bid the game or slam that \
              gains most of those that make more often than not, or leave the call to the \
              rest of the system.  Over a forcing bid, when nothing else in the system fits, \
              they do not pass but make the best bid below game.",
                "A slam is bid only when it makes at least two times in five.  A small slam is \
              weighed by what it gains over the game in its strain, and a grand slam by what \
              it gains over the small slam.  They never bid a small slam when the opponents \
              can surely cash two tricks, whatever partner holds of what has been shown, nor \
              a grand slam when they can cash one.",
                "Raising partner's suit or notrump short of game, when you could have passed, \
              invites partner to bid game: see Invitations below.",
                "Against their contract of game or more they count defence points instead, and \
              double for penalty: see the next section.",
                "They would rather make their contracts than score the most: they count a \
              contract of ours that goes down as somewhat worse than its score, so that they \
              go down less often.",
            ],
        ));
        self.add(Convention::Judged {
            the_name: JUDGEMENT,
            auctions: judged_auctions(true, ask.is_some()),
            caution: compete::CAUTION,
            told: false,
            ask,
        });
        self.explain(compete::defence_explanation());
    }

    /// The judgement's ask with 4NT alone, with partner answering by `ask`,
    /// to put before entries that the judgement would otherwise give way to:
    /// it asks where it would rather ask than make any natural call
    /// (`compete::Situation::decide`).
    fn add_judged_ask(&mut self, ask: Option<compete::asking::Scheme>) {
        self.add(Convention::Judged {
            the_name: JUDGEMENT,
            auctions: Auctions::new(["4N$"]).unwrap(),
            caution: compete::CAUTION,
            told: false,
            ask,
        });
    }

    /// Whether this is a `Judged` entry that gives way to the contract
    /// rules. An ask or a slam after a cue bid comes before those rules.
    fn gives_way(&self) -> bool {
        matches!(self, Convention::Judged { .. })
            && !self.is_judged_cue_slam()
            && self.bids_described() != ["4N"]
    }

    /// A notrump bid that partner forced and nothing else describes, which
    /// shows nothing.
    fn add_forced_notrump(&mut self) {
        self.add(Convention::Forced {
            the_name: "Forced NT",
            auctions: Auctions::new(["1. P 1N$", "2. P 2N$"]).unwrap(),
        });
    }

    /// Sheets' two-suited overcalls of a one-level `opening`: a Michaels
    /// cuebid, which over a minor shows both majors and over a major the
    /// other major and a minor, and the unusual 2NT for the two lowest unbid
    /// suits, with advancer's replies.
    fn add_two_suited_overcalls(&mut self, opening: Suit) {
        use bridge_deck::Suit::*;
        let o = opening.latin();
        let five_five = |a: Suit, b: Suit, (lo, hi): (u8, u8)| {
            let mut min = HandValuation::MIN.with_hcp(lo);
            min.length[a] = 5;
            min.length[b] = 5;
            Fit::new(min, HandValuation::MAX.with_hcp(hi))
        };
        let any = || Fit::new(HandValuation::MIN, HandValuation::MAX);
        let mut add = |the_name, regex: String, description: &str, forcing, fits| {
            self.add(Convention::Rule {
                auctions: Auctions::new([regex]).unwrap(),
                the_description: format_as!(HTML, description),
                the_name,
                fits,
                forcing,
            })
        };
        let cuebid = format!("^(P )*1{o} 2{o}");
        match opening {
            Clubs | Diamonds => {
                add(
                    "Michael's cuebid",
                    format!("{cuebid}$"),
                    "Both majors",
                    Forcing::Forcing,
                    vec![five_five(Hearts, Spades, (9, 12))],
                );
                // Advancer bids the longer major, spades with equal length.
                add(
                    "Michaels response",
                    format!("{cuebid} [PX] 2S$"),
                    "",
                    Forcing::Passable,
                    vec![any().with(ShapeRule::AtLeastAsLong(Spades, Hearts))],
                );
                add(
                    "Michaels response",
                    format!("{cuebid} [PX] 2H$"),
                    "",
                    Forcing::Passable,
                    vec![any()],
                );
            }
            Hearts | Spades => {
                let major = if opening == Hearts { Spades } else { Hearts };
                add(
                    "Michael's cuebid",
                    format!("{cuebid}$"),
                    "The other major and a minor",
                    Forcing::Forcing,
                    vec![
                        five_five(major, Clubs, (9, 12)),
                        five_five(major, Diamonds, (9, 12)),
                    ],
                );
                // Advancer supports the major with three, and otherwise asks
                // for the minor with 2NT.
                let mut support = HandValuation::MIN;
                support.length[major] = 3;
                let mut short = HandValuation::MAX;
                short.length[major] = 2;
                let level = if major == Spades { 2 } else { 3 };
                add(
                    "Michaels response",
                    format!("{cuebid} [PX] {level}{}$", major.latin()),
                    "3+ card support",
                    Forcing::Passable,
                    vec![Fit::new(support, HandValuation::MAX)],
                );
                add(
                    "Michaels response",
                    format!("{cuebid} [PX] 2N$"),
                    "Which minor?",
                    Forcing::Forcing,
                    vec![Fit::new(HandValuation::MIN, short)],
                );
                add(
                    "Michaels minor",
                    format!("{cuebid} [PX] 2N [PX] 3D$"),
                    "5+ diamonds",
                    Forcing::Passable,
                    vec![Fit::new(
                        HandValuation {
                            length: [0, 5, 0, 0].into(),
                            ..HandValuation::MIN
                        },
                        HandValuation::MAX,
                    )],
                );
                add(
                    "Michaels minor",
                    format!("{cuebid} [PX] 2N [PX] 3C$"),
                    "5+ clubs",
                    Forcing::Passable,
                    vec![any()],
                );
            }
        }
        let (low, high) = match opening {
            Clubs => (Diamonds, Hearts),
            Diamonds => (Clubs, Hearts),
            Hearts | Spades => (Clubs, Diamonds),
        };
        let unusual = format!("^(P )*1{o} 2N");
        add(
            "Unusual 2NT",
            format!("{unusual}$"),
            "The two lowest unbid suits",
            Forcing::Forcing,
            vec![
                five_five(low, high, (9, 12)),
                five_five(low, high, (17, 37)),
            ],
        );
        // Advancer bids the longer suit, the higher with equal length.
        add(
            "Unusual 2NT response",
            format!("{unusual} [PX] 3{}$", high.latin()),
            "",
            Forcing::Passable,
            vec![any().with(ShapeRule::AtLeastAsLong(high, low))],
        );
        add(
            "Unusual 2NT response",
            format!("{unusual} [PX] 3{}$", low.latin()),
            "",
            Forcing::Passable,
            vec![any()],
        );
    }

    /// The house conventions, asking for key cards by 1430.
    pub fn sheets() -> Self {
        Convention::sheets_with(Some(compete::asking::Scheme::KeyCards1430))
    }

    /// The house conventions, with partner answering the judgement's ask
    /// for aces or key cards by `ask`, or with no ask.
    pub(crate) fn sheets_with(ask: Option<compete::asking::Scheme>) -> Self {
        let mut sheets = Convention::new("Sheets");
        use bridge_deck::Suit::*;
        let max = HandValuation::MAX;
        let max_no_5_major = HandValuation {
            length: [13, 13, 4, 4].into(),
            ..max
        };
        let min = HandValuation::MIN;

        for bid in Suit::ALL.iter().cloned() {
            let mut all_unbid = min.length;
            for o in Suit::ALL.iter().cloned().filter(|&o| o != bid) {
                all_unbid[o] = 4;
            }
            sheets.add(Convention::Simple {
                auctions: Auctions::new([&format!(r"^(P )*[123]{:?} X$", bid)]).unwrap(),
                max,
                min: HandValuation {
                    lhcp: 9,
                    length: all_unbid,
                    ..min
                },
                the_description: format_as!(HTML, ""),
                the_name: "Takeout double",
                forcing: Forcing::Forcing,
            });
            for response in Suit::ALL.iter().cloned() {
                if response != bid {
                    let level = if response > bid { 1 } else { 2 };
                    let mut length = min.length;
                    length[response] = 4;
                    sheets.add(Convention::Simple {
                        auctions: Auctions::new([
                            &format!(r"^(P )*1{:?} X P {}{:?}$", bid, level, response),
                            &format!(r"^(P )*2{:?} X P {}{:?}$", bid, level + 1, response),
                            &format!(r"^(P )*3{:?} X P {}{:?}$", bid, level + 2, response),
                        ])
                        .unwrap(),
                        max,
                        min: HandValuation { length, ..min },
                        the_description: format_as!(HTML, ""),
                        the_name: "Takeout double response",
                        forcing: Forcing::Passable,
                    });
                }

                let mut all_unbid = min.length;
                for o in Suit::ALL
                    .iter()
                    .cloned()
                    .filter(|&o| o != bid && o != response)
                {
                    all_unbid[o] = 4;
                }
                sheets.add(Convention::Simple {
                    auctions: Auctions::new([&format!(
                        r"^(P )*[123]{:?} P [123]{:?} X$",
                        bid, response
                    )])
                    .unwrap(),
                    max,
                    min: HandValuation {
                        lhcp: 9,
                        length: all_unbid,
                        ..min
                    },
                    the_description: format_as!(HTML, ""),
                    the_name: "Takeout double",
                    forcing: Forcing::Forcing,
                });

                for takeout_response in Suit::ALL
                    .iter()
                    .cloned()
                    .filter(|&t| t != bid && t != response)
                {
                    let level = if takeout_response > response { 1 } else { 2 };
                    let mut length = min.length;
                    length[takeout_response] = 4;
                    sheets.add(Convention::Simple {
                        auctions: Auctions::new([
                            &format!(
                                r"^(P )*1{:?} P 1{:?} X P {}{:?}$",
                                bid, response, level, takeout_response
                            ),
                            &format!(
                                r"^(P )*.{:?} P 2{:?} X P {}{:?}$",
                                bid,
                                response,
                                level + 1,
                                takeout_response,
                            ),
                            &format!(
                                r"^(P )*.{:?} P 3{:?} X P {}{:?}$",
                                bid,
                                response,
                                level + 2,
                                takeout_response,
                            ),
                        ])
                        .unwrap(),
                        max,
                        min: HandValuation { length, ..min },
                        the_description: format_as!(HTML, ""),
                        the_name: "Takeout double response",
                        forcing: Forcing::Passable,
                    });
                }
            }
        }

        // In fourth seat a hand opens when its long points and its spades
        // come to 15, with at least 11 points: one fit for each number of
        // spades up to four, which needs 11.
        let rule_of_15 = |lo: HandValuation, hi: HandValuation, shape: &[ShapeRule]| {
            (0..=4)
                .map(|spades| {
                    let (mut lo, mut hi) = (lo, hi);
                    lo.length[Spades] = spades;
                    if spades < 4 {
                        hi.length[Spades] = spades;
                    }
                    lo.lhcp = 15 - spades;
                    shape
                        .iter()
                        .fold(Fit::new(lo, hi), |fit, &rule| fit.with(rule))
                })
                .collect::<Vec<_>>()
        };
        {
            let lo = HandValuation {
                length: [0, 0, 5, 0].into(),
                ..min
            };
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^P P P 1H$"]).unwrap(),
                the_description: format_as!(HTML, "15+ high card points + " Spades),
                the_name: "Rule of 15 opening",
                fits: rule_of_15(lo, max, &[ShapeRule::Longer(Hearts, Spades)]),
                forcing: Forcing::Passable,
            });
        }
        {
            let (lo, hi) = (
                HandValuation {
                    lhcp: 11,
                    length: [0, 0, 0, 5].into(),
                    ..min
                },
                max,
            );
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^P P P 1S$"]).unwrap(),
                the_description: format_as!(HTML, "15+ high card points + " Spades),
                the_name: "Rule of 15 opening",
                fits: vec![Fit::new(lo, hi).with(ShapeRule::AtLeastAsLong(Spades, Hearts))],
                forcing: Forcing::Passable,
            });
        }

        {
            let (lo, hi) = (
                HandValuation {
                    length: [3, 0, 0, 0].into(),
                    ..min
                },
                max_no_5_major,
            );
            let mut three = hi;
            three.length[Diamonds] = 3;
            let mut fits = rule_of_15(lo, hi, &[ShapeRule::Longer(Clubs, Diamonds)]);
            fits.extend(rule_of_15(
                lo,
                three,
                &[ShapeRule::AtLeastAsLong(Clubs, Diamonds)],
            ));
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^P P P 1C$"]).unwrap(),
                the_description: format_as!(HTML, "15+ high card points + " Spades),
                the_name: "Rule of 15 opening",
                fits,
                forcing: Forcing::Passable,
            });
        }
        {
            let (lo, hi) = (
                HandValuation {
                    length: [0, 3, 0, 0].into(),
                    ..min
                },
                max_no_5_major,
            );
            let mut four = lo;
            four.length[Diamonds] = 4;
            let mut fits = rule_of_15(lo, hi, &[ShapeRule::Longer(Diamonds, Clubs)]);
            fits.extend(rule_of_15(
                four,
                hi,
                &[ShapeRule::AtLeastAsLong(Diamonds, Clubs)],
            ));
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^P P P 1D$"]).unwrap(),
                the_description: format_as!(HTML, "15+ high card points + " Spades),
                the_name: "Rule of 15 opening",
                fits,
                forcing: Forcing::Passable,
            });
        }

        {
            let (lo, hi) = (
                HandValuation {
                    lhcp: 12,
                    length: [0, 0, 5, 0].into(),
                    ..min
                },
                max,
            );
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^P P 1H$"]).unwrap(),
                the_description: format_as!(HTML, "5+ hearts, longer than spades"),
                the_name: "Rule of 20 opening",
                fits: vec![Fit::new(lo, hi).with(ShapeRule::Longer(Hearts, Spades))],
                forcing: Forcing::Passable,
            });
        }
        {
            let (lo, hi) = (
                HandValuation {
                    lhcp: 12,
                    length: [0, 0, 0, 5].into(),
                    ..min
                },
                max,
            );
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^P P 1S$"]).unwrap(),
                the_description: format_as!(HTML, "5+ spades, at least as long as hearts"),
                the_name: "Rule of 20 opening",
                fits: vec![Fit::new(lo, hi).with(ShapeRule::AtLeastAsLong(Spades, Hearts))],
                forcing: Forcing::Passable,
            });
        }

        {
            let (lo, hi) = (
                HandValuation {
                    lhcp: 12,
                    length: [3, 0, 0, 0].into(),
                    ..min
                },
                max_no_5_major,
            );
            let mut three = hi;
            three.length[Diamonds] = 3;
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^P P 1C$"]).unwrap(),
                the_description: format_as!(
                    HTML,
                    "No 5 card major, more clubs than diamonds, or 3-3"
                ),
                the_name: "Rule of 20 opening",
                fits: vec![
                    Fit::new(lo, hi).with(ShapeRule::Longer(Clubs, Diamonds)),
                    Fit::new(lo, three).with(ShapeRule::AtLeastAsLong(Clubs, Diamonds)),
                ],
                forcing: Forcing::Passable,
            });
        }
        {
            let (lo, hi) = (
                HandValuation {
                    lhcp: 12,
                    length: [0, 3, 0, 0].into(),
                    ..min
                },
                max_no_5_major,
            );
            let mut four = lo;
            four.length[Diamonds] = 4;
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^P P 1D$"]).unwrap(),
                the_description: format_as!(
                    HTML,
                    "No 5 card major, more diamonds than clubs, or 4-4"
                ),
                the_name: "Rule of 20 opening",
                fits: vec![
                    Fit::new(lo, hi).with(ShapeRule::Longer(Diamonds, Clubs)),
                    Fit::new(four, hi).with(ShapeRule::AtLeastAsLong(Diamonds, Clubs)),
                ],
                forcing: Forcing::Passable,
            });
        }

        {
            let (lo, hi) = (
                HandValuation {
                    lhcp: 13,
                    length: [0, 0, 5, 0].into(),
                    ..min
                },
                max,
            );
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^(P )?1H$"]).unwrap(),
                the_description: format_as!(HTML, "5+ hearts, longer than spades"),
                the_name: "Opening bid",
                fits: vec![Fit::new(lo, hi).with(ShapeRule::Longer(Hearts, Spades))],
                forcing: Forcing::Passable,
            });
        }
        {
            let (lo, hi) = (
                HandValuation {
                    lhcp: 13,
                    length: [0, 0, 0, 5].into(),
                    ..min
                },
                max,
            );
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^(P )?1S$"]).unwrap(),
                the_description: format_as!(HTML, "5+ spades, at least as long as hearts"),
                the_name: "Opening bid",
                fits: vec![Fit::new(lo, hi).with(ShapeRule::AtLeastAsLong(Spades, Hearts))],
                forcing: Forcing::Passable,
            });
        }
        {
            let (lo, hi) = (
                HandValuation {
                    lhcp: 13,
                    length: [3, 0, 0, 0].into(),
                    ..min
                },
                max_no_5_major,
            );
            let mut three = hi;
            three.length[Diamonds] = 3;
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^(P )?1C$"]).unwrap(),
                the_description: format_as!(
                    HTML,
                    "No 5 card major, more clubs than diamonds, or 3-3"
                ),
                the_name: "Opening bid",
                fits: vec![
                    Fit::new(lo, hi).with(ShapeRule::Longer(Clubs, Diamonds)),
                    Fit::new(lo, three).with(ShapeRule::AtLeastAsLong(Clubs, Diamonds)),
                ],
                forcing: Forcing::Passable,
            });
        }
        {
            let (lo, hi) = (
                HandValuation {
                    lhcp: 13,
                    length: [0, 3, 0, 0].into(),
                    ..min
                },
                max_no_5_major,
            );
            let mut four = lo;
            four.length[Diamonds] = 4;
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^(P )?1D$"]).unwrap(),
                the_description: format_as!(
                    HTML,
                    "No 5 card major, more diamonds than clubs, or 4-4"
                ),
                the_name: "Opening bid",
                fits: vec![
                    Fit::new(lo, hi).with(ShapeRule::Longer(Diamonds, Clubs)),
                    Fit::new(four, hi).with(ShapeRule::AtLeastAsLong(Diamonds, Clubs)),
                ],
                forcing: Forcing::Passable,
            });
        }

        {
            let (lo, hi) = (
                HandValuation {
                    hcp: 6,
                    length: [0, 0, 0, 4].into(),
                    ..min
                },
                max,
            );
            let mut five = lo;
            five.length[Spades] = 5;
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^(P )*1. [PX] 1S$"]).unwrap(),
                the_description: format_as!(HTML, "4+ spades, longer than hearts, or 5-5"),
                the_name: "Response",
                fits: vec![
                    Fit::new(lo, hi).with(ShapeRule::Longer(Spades, Hearts)),
                    Fit::new(five, hi).with(ShapeRule::AtLeastAsLong(Spades, Hearts)),
                ],
                forcing: Forcing::Forcing,
            });
        }
        {
            let (lo, hi) = (
                HandValuation {
                    hcp: 6,
                    length: [0, 0, 4, 0].into(),
                    ..min
                },
                max,
            );
            let mut four = hi;
            four.length[Spades] = 4;
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^(P )*1. [PX] 1H$"]).unwrap(),
                the_description: format_as!(HTML, "4+ hearts, longer than spades, or 4-4"),
                the_name: "Response",
                fits: vec![
                    Fit::new(lo, hi).with(ShapeRule::Longer(Hearts, Spades)),
                    Fit::new(lo, four).with(ShapeRule::AtLeastAsLong(Hearts, Spades)),
                ],
                forcing: Forcing::Forcing,
            });
        }
        {
            let (lo, hi) = (
                HandValuation {
                    hcp: 6,
                    length: [0, 4, 0, 0].into(),
                    ..min
                },
                HandValuation {
                    length: [13, 13, 3, 3].into(),
                    ..max
                },
            );
            sheets.add(Convention::Rule {
                auctions: Auctions::new([r"^(P )*1. [PX] 1D$"]).unwrap(),
                the_description: format_as!(
                    HTML,
                    "4+ diamonds, at least as long as clubs, no 4 card major"
                ),
                the_name: "Response",
                fits: vec![Fit::new(lo, hi).with(ShapeRule::AtLeastAsLong(Diamonds, Clubs))],
                forcing: Forcing::Forcing,
            });
        }
        sheets.add(Convention::Simple {
            the_name: "Up the line",
            auctions: Auctions::new([r"^(P )*1[CD] P 1[DH] [PX] 1S$"]).unwrap(),
            the_description: format_as!(HTML, ""),
            max: HandValuation {
                length: [13, 13, 3, 4].into(),
                ..max
            },
            min: HandValuation {
                length: [0, 0, 0, 4].into(),
                ..min
            },
            forcing: Forcing::Forcing,
        });

        for opening in [Hearts, Spades].iter().cloned() {
            let mut min_support = min;
            min_support.length[opening] = 3;
            // No five card suit in the other major.
            let mut max = max_no_5_major;
            max.length[opening] = 13;
            sheets.add(Convention::Simple {
                the_name: "Single raise",
                auctions: Auctions::new([&format!("^(P )*1{:?} [PX] 2{:?}$", opening, opening)])
                    .unwrap(),
                the_description: format_as!(HTML, ""),
                max: max.with_hcp(10),
                min: min_support.with_hcp(6),
                forcing: Forcing::Passable,
            });
            sheets.add(Convention::Simple {
                the_name: "Limit raise",
                // Where the next opponent passes, the judgement invites.
                auctions: Auctions::new([&format!("^(P )*1{:?} X 3{:?}$", opening, opening)])
                    .unwrap(),
                the_description: format_as!(HTML, ""),
                max: max.with_hcp(12),
                min: min_support.with_hcp(11),
                forcing: Forcing::Passable,
            });
        }
        for opening in [Clubs, Diamonds].iter().cloned() {
            let mut min_support = min;
            min_support.length[opening] = 5;
            let max = HandValuation {
                length: [13, 13, 4, 4].into(),
                ..max
            };
            sheets.add(Convention::Simple {
                the_name: "Inverted minor weak raise",
                auctions: Auctions::new([&format!("^(P )*1{:?} [PX] 3{:?}$", opening, opening)])
                    .unwrap(),
                the_description: format_as!(HTML, ""),
                max: max.with_hcp(10),
                min: min_support.with_hcp(6),
                forcing: Forcing::Passable,
            });
            min_support.length[opening] = 4;
            sheets.add(Convention::Simple {
                the_name: "Inverted minor limit raise",
                // The table's, though it invites: the raise is inverted, and
                // opener may answer it with 3NT, which no raise could.
                auctions: Auctions::new([&format!("^(P )*1{:?} [PX] 2{:?}$", opening, opening)])
                    .unwrap(),
                the_description: format_as!(HTML, ""),
                max: max.with_hcp(12),
                min: min_support.with_hcp(11),
                forcing: Forcing::Passable,
            });
        }
        sheets.add_splinters(4);
        for opening in [Hearts, Spades].iter().cloned() {
            for response in [Clubs, Diamonds, Hearts, Spades]
                .iter()
                .cloned()
                .filter(|s| *s != opening)
            {
                let splinterbid = if response > opening { 3 } else { 4 };
                // Partner has forced to game, so opener may not pass.  The
                // natural game bids would ask opener for 26 points of their
                // own, since they count only the high card points that a
                // raise has shown, and this one shows suit high card points.
                sheets.add(Convention::Simple {
                    the_name: "Game after a splinter",
                    auctions: Auctions::new([&format!(
                        "^(P )*1{:?} [PX] {}{:?} [PX] 4{:?}$",
                        opening, splinterbid, response, opening
                    )])
                    .unwrap(),
                    the_description: format_as!(HTML, ""),
                    max,
                    min,
                    forcing: Forcing::Passable,
                });
                if response < opening {
                    let mut min = min.with_hcp(11);
                    min.length[response] = 4;
                    sheets.add(Convention::Simple {
                        the_name: "2/1 response",
                        auctions: Auctions::new([&format!(
                            "^(P )*1{:?} [PX] 2{:?}$",
                            opening, response
                        )])
                        .unwrap(),
                        the_description: format_as!(HTML, ""),
                        max,
                        min,
                        forcing: Forcing::Forcing,
                    });
                }
            }

            let mut min_jacoby = min;
            min_jacoby.length[opening] = 4;
            sheets.add(Convention::Simple {
                the_name: "Jacoby 2NT",
                auctions: Auctions::new([&format!("^(P )*1{:?} [PX] 2N$", opening)]).unwrap(),
                the_description: format_as!(HTML, ""),
                max,
                min: min_jacoby.with_shcp_in(opening, 13),
                forcing: Forcing::GameForcing,
            });
            // The uncontested rebid is in add_cue_bids. After a double,
            // opener goes straight to game.
            sheets.add(Convention::Simple {
                the_name: "Game after Jacoby 2NT",
                auctions: Auctions::new([format!(
                    "^(P )*1{opening:?} (X 2N [PX]|P 2N X) 4{opening:?}$"
                )])
                .unwrap(),
                the_description: format_as!(HTML, ""),
                max,
                min,
                forcing: Forcing::Passable,
            });
        }
        for opening in [Clubs, Diamonds].iter().cloned() {
            for response in [Diamonds, Hearts, Spades]
                .iter()
                .cloned()
                .filter(|s| *s != opening)
            {
                let splinterbid = if response > opening { 3 } else { 4 };
                // Opener answers the game force with 3NT when they stop the
                // short suit, with the ace, Kx or Qxx, and five of the minor
                // when they do not.
                let mut ace = min;
                ace.hcp_in_suit[response] = 4;
                let mut king = min;
                king.length[response] = 2;
                king.hcp_in_suit[response] = 3;
                let mut queen = min;
                queen.length[response] = 3;
                queen.hcp_in_suit[response] = 2;
                let mut small = max;
                small.hcp_in_suit[response] = 1;
                let mut short = max;
                short.length[response] = 2;
                short.hcp_in_suit[response] = 2;
                let mut bare = max;
                bare.length[response] = 1;
                bare.hcp_in_suit[response] = 3;
                let splintered = format!(
                    "^(P )*1{:?} [PX] {}{:?} [PX] ",
                    opening, splinterbid, response
                );
                sheets.add(Convention::Rule {
                    the_name: "3NT after a splinter",
                    auctions: Auctions::new([format!("{splintered}3N$")]).unwrap(),
                    the_description: format_as!(HTML, "Stops the short suit"),
                    fits: vec![
                        Fit::new(ace, max),
                        Fit::new(king, max),
                        Fit::new(queen, max),
                    ],
                    forcing: Forcing::Passable,
                });
                sheets.add(Convention::Rule {
                    the_name: "Game after a splinter",
                    auctions: Auctions::new([format!("{splintered}5{opening:?}$")]).unwrap(),
                    the_description: format_as!(HTML, "Does not stop the short suit"),
                    fits: vec![
                        Fit::new(min, small),
                        Fit::new(min, short),
                        Fit::new(min, bare),
                    ],
                    forcing: Forcing::Passable,
                });
            }
        }

        sheets.add(Convention::Simple {
            the_name: "Impossible response",
            auctions: Auctions::new([r"^(P )*1C [PX] 1N$"]).unwrap(),
            min: max,
            max,
            the_description: format_as!(HTML, "Never bid: bid a four card suit instead"),
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            the_name: "Weak response",
            auctions: Auctions::new([r"^(P )*1D [PX] 1N$"]).unwrap(),
            max: HandValuation {
                length: [13, 4, 3, 3].into(),
                hcp: 10,
                ..max
            },
            min: min.with_hcp(6),
            the_description: format_as!(HTML, ""),
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            the_name: "Weak response",
            auctions: Auctions::new([r"^(P )*1H [PX] 1N$"]).unwrap(),
            max: HandValuation {
                length: [13, 13, 2, 3].into(),
                hcp: 10,
                ..max
            },
            min: min.with_hcp(6),
            the_description: format_as!(HTML, ""),
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            the_name: "Weak response",
            auctions: Auctions::new([r"^(P )*1S [PX] 1N$"]).unwrap(),
            max: HandValuation {
                length: [13, 13, 13, 2].into(),
                hcp: 10,
                ..max
            },
            min: min.with_hcp(6),
            the_description: format_as!(HTML, ""),
            forcing: Forcing::Passable,
        });

        sheets.add_notrump((22, 23, 23), 0);

        sheets.add_strong_two_clubs(StrongTwo {
            base: 23,
            two_notrump_rebid: true,
            natural_after_double: false,
        });

        sheets.add_preempts();

        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*P$"]).unwrap(),
            max: max.with_lhcp(12),
            min,
            the_description: format_as!(HTML, ""),
            the_name: "Opening pass",
            forcing: Forcing::Passable,
        });
        sheets.add(Convention::Simple {
            auctions: Auctions::new([r"^(P )*1. P P$"]).unwrap(),
            max: max.with_hcp(5),
            min,
            the_description: format_as!(HTML, ""),
            the_name: "Response pass",
            forcing: Forcing::Passable,
        });

        // Overcall bids and responses!
        for opening in Suit::ALL.iter().cloned() {
            sheets.add_two_suited_overcalls(opening);

            for overcall in Suit::ALL.iter().cloned().filter(|s| *s != opening) {
                let mut min_overcall = min.with_hcp(9);
                min_overcall.length[overcall] = 5;
                let bid = if overcall > opening { 1 } else { 2 };
                sheets.add(Convention::Simple {
                    the_name: "Direct overcall",
                    auctions: Auctions::new([&format!(
                        "^(P )*1{:?} {}{:?}$",
                        opening, bid, overcall
                    )])
                    .unwrap(),
                    max: max.with_hcp(17),
                    min: min_overcall,
                    the_description: format_as!(HTML, ""),
                    forcing: Forcing::Passable,
                });

                sheets.add(Convention::Simple {
                    the_name: "Overcall",
                    auctions: Auctions::new([&format!(
                        "^(P )*1{:?} P P {}{:?}$",
                        opening, bid, overcall
                    )])
                    .unwrap(),
                    max: max.with_hcp(17),
                    min: min_overcall,
                    the_description: format_as!(HTML, ""),
                    forcing: Forcing::Passable,
                });
            }

            for response in Suit::ALL.iter().cloned().filter(|s| *s != opening) {
                let responsebid = if response > opening { 1 } else { 2 };
                for overcall in Suit::ALL
                    .iter()
                    .cloned()
                    .filter(|s| *s != opening && *s != response)
                {
                    let bid = if overcall > response {
                        responsebid
                    } else {
                        responsebid + 1
                    };
                    let mut min_overcall = min.with_hcp(9);
                    min_overcall.length[overcall] = 5;
                    sheets.add(Convention::Simple {
                        the_name: "Overcall",
                        auctions: Auctions::new([&format!(
                            "^(P )*1{:?} P {}{:?} {}{:?}$",
                            opening, responsebid, response, bid, overcall
                        )])
                        .unwrap(),
                        max: max.with_hcp(17),
                        min: min_overcall,
                        the_description: format_as!(HTML, ""),
                        forcing: Forcing::Passable,
                    });
                }
            }
        }

        sheets.add_forced_notrump();
        // In a cue auction, asking and bidding slam come before the
        // sign-off. The general judgement comes last.
        let mut sheets = sheets.most_forcing_then_highest();
        let raises = cue::Raises { minors: cue::MinorRaises::Inverted, jacoby: cue::JacobyRebids::Cues };
        sheets.add_cue_bids(ask.is_some(), raises);
        if ask.is_some() {
            sheets.add_judged_ask(ask);
        }
        sheets.add_judged_cue_slams(ask, raises);
        sheets.add_cue_replies(raises);
        sheets.add_judged_bids(ask);
        sheets
    }
}

#[test]
fn test_bidai() {
    use bridge_deck::Suit::*;
    use std::str::FromStr;
    use Bid::*;

    let mut sheets = ConventionalBid(BiddingSystem::Sheets.convention());
    let weak_hand = Cards::from_str("C 2345 D 234 H 234 S 234").unwrap();
    assert_eq!(
        Bid::NT(1),
        sheets.bid(&[Suit(1, Clubs), Pass, Suit(1, Hearts), Pass], weak_hand)
    );

    let nt_hand = Cards::from_str("C 23 D Q34 H AK4 S AK456").unwrap();
    assert_eq!(
        Bid::Suit(2, Spades),
        sheets.bid(&[NT(1), Pass, Suit(2, Clubs), Pass], nt_hand)
    );
}

#[test]
fn test_bidai_rebids_after_strong_two() {
    use bridge_deck::Suit::*;
    use std::str::FromStr;
    use Bid::*;

    let mut sheets = ConventionalBid(BiddingSystem::Sheets.convention());
    // Each of these opens 2C with 23 lhcp, and must not pass partner's 2D.
    for (hand, rebid) in [
        ("S AK3 H KQ4 D AQ5 C AJ32", NT(2)),
        ("S A3 H A4 D AQ5 C AQJ932", Suit(3, Clubs)),
        ("S A3 H A4 D AQJ932 C AQ5", Suit(3, Diamonds)),
    ] {
        let hand = Cards::from_str(hand).unwrap();
        assert_eq!(Suit(2, Clubs), sheets.bid(&[], hand));
        assert_eq!(
            rebid,
            sheets.bid(&[Suit(2, Clubs), Pass, Suit(2, Diamonds), Pass], hand)
        );
    }
}

#[test]
fn test_bidai_third_seat_rule_of_20() {
    use bridge_deck::Suit::*;
    use std::str::FromStr;
    use Bid::*;

    let mut sheets = ConventionalBid(BiddingSystem::Sheets.convention());
    // With 12 lhcp, third seat opens a five-card major.
    let spades = Cards::from_str("S AQ432 H 32 D KJ2 C J32").unwrap();
    assert_eq!(Suit(1, Spades), sheets.bid(&[Pass, Pass], spades));
    let hearts = Cards::from_str("S 32 H AQ432 D KJ2 C J32").unwrap();
    assert_eq!(Suit(1, Hearts), sheets.bid(&[Pass, Pass], hearts));
}

#[test]
fn test_sheets() {
    use bridge_deck::Suit::*;
    use Bid::*;
    let sheets = Convention::sheets();
    assert_eq!(None, sheets.refine(&[]).map(|c| c.name()));
    assert_eq!(
        Some(format_as!(HTML, "Opening pass")),
        sheets.refine(&[Pass]).map(|c| c.name())
    );
    assert_eq!(
        Some(format_as!(HTML, "Opening bid")),
        sheets.refine(&[Suit(1, Clubs)]).map(|c| c.name())
    );
    assert_eq!(
        None,
        sheets
            .refine(&[Suit(1, Clubs), Suit(1, Clubs)])
            .map(|c| c.name())
    );
}

/// Bid `deals` seeded deals with the robot in all four seats.  Each result is
/// the seed, the hands (dealer first) and the auction.
#[cfg(any(test, feature = "benchmarks"))]
fn seeded_deals(convention: Arc<Convention>, deals: u64) -> Vec<(u64, Vec<Cards>, Vec<Bid>)> {
    // The deals are bid in parallel in the tests, since the competitive
    // judgement takes a while; each is the same however they are bid.
    #[cfg(test)]
    {
        use rayon::prelude::*;
        (0..deals).into_par_iter().map(|seed| seeded_deal(&convention, seed)).collect()
    }
    #[cfg(not(test))]
    {
        (0..deals).map(|seed| seeded_deal(&convention, seed)).collect()
    }
}

/// The deal of [`seeded_deals`] from `seed`.
#[cfg(any(test, feature = "benchmarks"))]
fn seeded_deal(convention: &Arc<Convention>, seed: u64) -> (u64, Vec<Cards>, Vec<Bid>) {
    use rand::SeedableRng;
    let bidder = ConventionalBid(convention.clone());
    let mut rng = rand::rngs::StdRng::seed_from_u64(seed);
    let mut deck = Cards::ALL;
    let mut hands = Vec::new();
    for _ in 0..3 {
        hands.push(deck.pick_rng(&mut rng, 13).unwrap());
    }
    hands.push(deck);
    let mut bids = Vec::new();
    while bids.len() < 4 || bids[bids.len() - 3..] != [Bid::Pass, Bid::Pass, Bid::Pass] {
        let bid = bidder
            .choose(&bids, hands[bids.len() % 4])
            .map_or(Bid::Pass, |(bid, _)| bid);
        bids.push(bid);
        assert!(
            bids.len() < 60,
            "auction never ends: {}",
            bids_string(&bids)
        );
    }
    (seed, hands, bids)
}

/// One line per deal with the seed and the auction.
#[cfg(test)]
fn seeded_auctions(convention: Arc<Convention>, deals: u64) -> String {
    let mut out = String::new();
    for (seed, _, bids) in seeded_deals(convention, deals) {
        out.push_str(&format!("{} {}\n", seed, bids_string(&bids)));
    }
    out
}

/// Write the auctions of `AUCTION_DEALS` seeded deals to the file named by
/// `AUCTION_DUMP`, for the system named by `AUCTION_SYSTEM` (default Sheets),
/// so that a change to the conventions can be diffed against the old one.  Set
/// `AUCTION_HANDS` to include the hands.
#[test]
#[ignore]
fn dump_auctions() {
    let system = match std::env::var("AUCTION_SYSTEM").as_deref() {
        Ok("sayc") => BiddingSystem::Sayc,
        Ok("2/1") => BiddingSystem::TwoOverOne,
        _ => BiddingSystem::Sheets,
    };
    let deals = std::env::var("AUCTION_DEALS").map_or(2000, |n| n.parse().unwrap());
    let mut out = String::new();
    let table = system.convention();
    // Without the judgement's penalty doubles, if `AUCTION_NO_PENALTY_DOUBLES` is set.
    let table = if std::env::var("AUCTION_NO_PENALTY_DOUBLES").is_ok() { Arc::new(table.without_penalty_doubles()) } else { table };
    for (seed, hands, bids) in seeded_deals(table, deals) {
        out.push_str(&format!("{} {}\n", seed, bids_string(&bids)));
        if std::env::var("AUCTION_HANDS").is_ok() {
            for (i, hand) in hands.iter().enumerate() {
                let v = hand.values();
                out.push_str(&format!(
                    "    {} {} hcp {} lhcp {}\n",
                    i,
                    format_as!(UTF8, hand).into_string().replace('\n', " "),
                    v.hcp,
                    v.lhcp
                ));
            }
        }
    }
    std::fs::write(std::env::var("AUCTION_DUMP").unwrap(), out).unwrap();
}

/// Write to the file named by `MATCH_DUMP`, for each system, which of the
/// entries of its table match each of many auctions: the auctions that
/// seeded deals lead to and every bid that could follow each prefix, and
/// random legal auctions.  Each entry is its name and a hash of its bounds, in
/// table order.  Diff the file from before a change to how entries match
/// auctions against the file from after it.
#[test]
#[ignore]
fn dump_matches() {
    use rand::{Rng, SeedableRng};
    use std::collections::hash_map::DefaultHasher;
    use std::hash::{Hash, Hasher};
    let mut out = String::new();
    for system in BiddingSystem::ALL {
        let table = system.convention();
        // Every auction to ask about, by how `bids_string` writes it.
        let mut auctions: std::collections::BTreeMap<String, Vec<Bid>> = Default::default();
        let mut add_prefixes = |bids: &[Bid]| {
            for n in 0..bids.len() {
                for b in legal_bids(&bids[..n]) {
                    let mut auction = bids[..n].to_vec();
                    auction.push(b);
                    auctions.insert(bids_string(&auction), auction);
                }
            }
        };
        for (_, _, bids) in seeded_deals(table.clone(), 200) {
            add_prefixes(&bids);
        }
        let mut rng = rand::rngs::StdRng::seed_from_u64(1);
        for _ in 0..3000 {
            let mut bids: Vec<Bid> = Vec::new();
            while bids.len() < 4 || bids[bids.len() - 3..] != [Bid::Pass, Bid::Pass, Bid::Pass] {
                if bids.len() >= 14 {
                    break;
                }
                let legal = legal_bids(&bids);
                bids.push(if rng.gen_bool(0.4) {
                    Bid::Pass
                } else {
                    legal[rng.gen_range(0..legal.len())]
                });
            }
            add_prefixes(&bids);
        }
        out.push_str(&format!("{} auctions: {}\n", system.name(), auctions.len()));
        for (auction, bids) in &auctions {
            let matching: Vec<String> = table
                .entries()
                .iter()
                .filter(|e| e.matches(bids))
                .map(|e| {
                    let mut hasher = DefaultHasher::new();
                    format!("{:?}", e.bounds()).hash(&mut hasher);
                    format!("{}#{:x}", e.name().into_string(), hasher.finish())
                })
                .collect();
            if !matching.is_empty() {
                out.push_str(&format!(
                    "{} {} => {}\n",
                    system.name(),
                    auction,
                    matching.join(" | ")
                ));
            }
        }
    }
    std::fs::write(std::env::var("MATCH_DUMP").unwrap(), out).unwrap();
}

/// The memo of what bids show, kept by each thread, must answer as a table
/// that has never been asked would, however the questions are interleaved with
/// those of another table.
#[test]
fn shown_bounds_are_the_same_remembered_or_not() {
    let sayc = Arc::new(Convention::sayc());
    let other = Convention::two_over_one();
    for (seed, _, bids) in seeded_deals(sayc.clone(), 12) {
        for n in 0..=bids.len() {
            for offset in 0..4 {
                // A copy of a table starts with nothing remembered, here or in
                // the thread's memo.
                let expected = Convention::clone(&sayc).shown_bounds(&bids[..n], offset);
                // Ask twice, so that the second answer comes from the memo, with
                // another table asking in between.
                let first = sayc.shown_bounds(&bids[..n], offset);
                other.shown_bounds(&bids[..n], offset);
                let second = sayc.shown_bounds(&bids[..n], offset);
                assert_eq!(first, expected, "seed {seed}, {n} bids, offset {offset}");
                assert_eq!(second, expected, "seed {seed}, {n} bids, offset {offset}");
            }
        }
    }
}

/// How long the play's questions about what the auction showed take, with the
/// thread's memo and without it: `cargo test -p robot --release
/// shown_bounds_timing -- --ignored --nocapture`.
#[test]
#[ignore = "a timing"]
fn shown_bounds_timing() {
    let convention = Arc::new(Convention::sayc());
    let deals = seeded_deals(convention.clone(), 20);
    // A playout asks about the same auction again and again, from every
    // position of every game, on every thread of the trainer.
    let run = |threads: usize, memo: bool| {
        let start = std::time::Instant::now();
        let sums: Vec<usize> = std::thread::scope(|scope| {
            let handles: Vec<_> = (0..threads)
                .map(|_| {
                    scope.spawn(|| {
                        let mut sum = 0usize;
                        for (_, _, bids) in &deals {
                            for _ in 0..2000 {
                                for offset in 0..4 {
                                    let (min, _) = if memo {
                                        convention.shown_bounds(bids, offset)
                                    } else {
                                        convention.shown_bounds_unmemoised(bids, offset)
                                    };
                                    sum += min.hcp as usize;
                                }
                            }
                        }
                        sum
                    })
                })
                .collect();
            handles.into_iter().map(|h| h.join().unwrap()).collect()
        });
        (start.elapsed(), sums[0])
    };
    for threads in [1, 8] {
        let (before, a) = run(threads, false);
        let (after, b) = run(threads, true);
        assert_eq!(a, b);
        println!(
            "{threads} threads: without the memo {before:?}, with it {after:?}, {:.1} times as fast",
            before.as_secs_f64() / after.as_secs_f64()
        );
    }
}

#[test]
fn a_matcher_leaves_the_remembered_meanings_to_what_is_asked() {
    use bridge_deck::Suit::*;
    use Bid::*;
    // Tables of their own, since the shared one is asked by every test.
    let convention = Convention::sayc();
    let Convention::Ordered { meanings, .. } = &convention else {
        panic!("the table is ordered");
    };
    let histories = [vec![], vec![Suit(1, Clubs), Pass], vec![NT(1), Pass, Suit(2, Clubs), Pass]];
    let before = meanings.len();
    for history in &histories {
        convention.matcher(history);
    }
    let added = meanings.len() - before;
    // Asking `refine` for the meaning of every legal bid, as the matcher
    // once did besides, remembers far more.
    let asked = Convention::sayc();
    let Convention::Ordered { meanings: asked_meanings, .. } = &asked else {
        panic!("the table is ordered");
    };
    for history in &histories {
        for b in legal_bids(history) {
            let mut bids = history.clone();
            bids.push(b);
            asked.refine(&bids);
        }
    }
    assert!(added * 3 < asked_meanings.len(), "{added} against {}", asked_meanings.len());
}

#[test]
fn test_sayc_openings() {
    use bridge_deck::Suit::*;
    use std::str::FromStr;
    use Bid::*;

    let mut sayc = ConventionalBid(BiddingSystem::Sayc.convention());
    for (hand, opening) in [
        ("S AK3 H KQ4 D QJ5 C J932", NT(1)),
        ("S AQ432 H K32 D KJ2 C 32", Suit(1, Spades)),
        ("S 32 H AQ432 D KJ2 C K32", Suit(1, Hearts)),
        ("S AK3 H Q42 D KJ54 C 432", Suit(1, Diamonds)),
        ("S AK3 H Q42 D 543 C KJ54", Suit(1, Clubs)),
        ("S KQJ876 H 32 D 876 C 32", Suit(2, Spades)),
        ("S AK3 H AK4 D KQ5 C AQJ2", NT(3)),
        ("S AKQJ32 H AK4 D K5 C A2", Suit(2, Clubs)),
        ("S 432 H K32 D Q32 C KJ32", Pass),
    ] {
        let hand = Cards::from_str(hand).unwrap();
        assert_eq!(opening, sayc.bid(&[], hand));
    }
}

#[test]
fn test_sayc_responses() {
    use bridge_deck::Suit::*;
    use std::str::FromStr;
    use Bid::*;

    let mut sayc = ConventionalBid(BiddingSystem::Sayc.convention());
    for (hand, response) in [
        ("S Q32 H K54 D J543 C 654", Suit(2, Spades)),
        ("S AJ43 H Q32 D K32 C 432", Suit(3, Spades)),
        ("S 32 H J32 D KJ43 C Q432", NT(1)),
        ("S 32 H AKJ32 D Q32 C 432", Suit(2, Hearts)),
        ("S 32 H 5432 D 432 C 5432", Pass),
    ] {
        let hand = Cards::from_str(hand).unwrap();
        assert_eq!(response, sayc.bid(&[Suit(1, Spades), Pass], hand));
    }
    // A four card major is shown before the diamonds.
    let hand = Cards::from_str("S 32 H KJ32 D Q432 C 432").unwrap();
    assert_eq!(Suit(1, Hearts), sayc.bid(&[Suit(1, Clubs), Pass], hand));
}

#[test]
fn test_sayc_opener_rebids() {
    use bridge_deck::Suit::*;
    use std::str::FromStr;
    use Bid::*;

    let mut sayc = ConventionalBid(BiddingSystem::Sayc.convention());
    // Opening 1H, partner responds 1S.
    for (hand, rebid) in [
        ("S K432 H AQ876 D 32 C K2", Suit(2, Spades)),
        ("S 32 H AQJ876 D K2 C K32", Suit(2, Hearts)),
        ("S 32 H AQ876 D KJ43 C K2", Suit(2, Diamonds)),
    ] {
        let hand = Cards::from_str(hand).unwrap();
        assert_eq!(Suit(1, Hearts), sayc.bid(&[], hand));
        assert_eq!(
            rebid,
            sayc.bid(&[Suit(1, Hearts), Pass, Suit(1, Spades), Pass], hand)
        );
    }
}

#[test]
fn test_two_over_one_differs_from_sayc() {
    use bridge_deck::Suit::*;
    use std::str::FromStr;
    use Bid::*;

    let mut sayc = ConventionalBid(BiddingSystem::Sayc.convention());
    let mut two_over_one = ConventionalBid(BiddingSystem::TwoOverOne.convention());
    let auction = [Suit(1, Spades), Pass];
    // Ten points with a five card suit: a two level response in SAYC, a
    // forcing notrump in two over one.
    let ten = Cards::from_str("S 32 H AKJ32 D Q32 C 432").unwrap();
    assert_eq!(Suit(2, Hearts), sayc.bid(&auction, ten));
    assert_eq!(NT(1), two_over_one.bid(&auction, ten));
    // With a game force both bid the suit (balanced, with two spades, it
    // would be 3NT).
    let fifteen = Cards::from_str("S 3 H AKQ32 D Q32 C KJ32").unwrap();
    assert_eq!(Suit(2, Hearts), sayc.bid(&auction, fifteen));
    assert_eq!(Suit(2, Hearts), two_over_one.bid(&auction, fifteen));
    // A two over one opener must not pass the forcing notrump.
    let minimum = Cards::from_str("S AJ432 H Q3 D K32 C K32").unwrap();
    assert_eq!(Suit(1, Spades), two_over_one.bid(&[], minimum));
    assert_eq!(
        Suit(2, Clubs),
        two_over_one.bid(&[Suit(1, Spades), Pass, NT(1), Pass], minimum)
    );
    assert_eq!(
        Pass,
        sayc.bid(&[Suit(1, Spades), Pass, NT(1), Pass], minimum)
    );
}

#[test]
fn test_major_raise_with_three_card_support() {
    use bridge_deck::Suit::*;
    use std::str::FromStr;
    use Bid::*;

    for (name, mut system) in [
        ("SAYC", ConventionalBid(BiddingSystem::Sayc.convention())),
        ("2/1", ConventionalBid(BiddingSystem::TwoOverOne.convention())),
    ] {
        // Three card support and a minimum raises the major, even though
        // the two over one forcing notrump is also available.
        for (hand, opening, raise) in [
            ("S Q32 H KJ4 D J543 C 654", Spades, Suit(2, Spades)),
            ("S 432 H KJ2 D QJ43 C 654", Hearts, Suit(2, Hearts)),
        ] {
            let hand = Cards::from_str(hand).unwrap();
            assert_eq!(
                raise,
                system.bid(&[Suit(1, opening), Pass], hand),
                "{} over 1{:?}",
                name,
                opening
            );
        }
    }
}

#[test]
fn test_two_over_one_forcing_notrump_and_limit_raise() {
    use bridge_deck::Suit::*;
    use std::str::FromStr;
    use Bid::*;

    let mut two_over_one = ConventionalBid(BiddingSystem::TwoOverOne.convention());
    let mut sayc = ConventionalBid(BiddingSystem::Sayc.convention());
    // Eleven points with a doubleton in the major still start with 1NT.
    for (hand, opening) in [
        ("S 32 H KQ4 D QJ543 C K54", Spades),
        ("S KJ4 H 32 D QJ543 C K54", Hearts),
    ] {
        let hand = Cards::from_str(hand).unwrap();
        assert_eq!(NT(1), two_over_one.bid(&[Suit(1, opening), Pass], hand));
    }
    // Three card support and a limit raise bids three of the major in both,
    // since the SAYC booklet's limit raise takes three trumps.
    let three = Cards::from_str("S KJ4 H Q32 D AJ43 C 654").unwrap();
    let auction = [Suit(1, Spades), Pass];
    assert_eq!(Suit(3, Spades), two_over_one.bid(&auction, three));
    assert_eq!(Suit(3, Spades), sayc.bid(&auction, three));
    // Four card support is a limit raise in both.
    let four = Cards::from_str("S KJ43 H Q32 D AJ4 C 654").unwrap();
    assert_eq!(Suit(3, Spades), two_over_one.bid(&auction, four));
    assert_eq!(Suit(3, Spades), sayc.bid(&auction, four));
}

#[test]
fn test_every_system_finishes_seeded_auctions() {
    for system in BiddingSystem::ALL.iter().cloned() {
        let auctions = seeded_auctions(system.convention(), 300);
        let passed_out = auctions.lines().filter(|l| l.ends_with("P P P P")).count();
        let first_round_pass = auctions
            .lines()
            .filter(|l| l.split_once(' ').unwrap().1.starts_with("P P P P"))
            .count();
        assert_eq!(passed_out, first_round_pass, "{:?}", system);
        // About one deal in eight is passed out when nobody has an opening.
        assert!(
            passed_out < 60,
            "{:?} passes out {} of 300",
            system,
            passed_out
        );
    }
}

#[test]
fn robot_bids_are_what_the_server_accepts() {
    use bridge_deck::Suit::*;
    use Bid::*;
    let mut every_bid = all_bids();
    every_bid.extend([Suit(0, Clubs), NT(0), NT(8)]);
    for history in [
        vec![],
        vec![Pass, Pass],
        vec![Suit(1, Hearts)],
        vec![Suit(1, Hearts), Pass, Pass],
        vec![Suit(1, Hearts), Double],
        vec![Suit(1, Hearts), Double, Pass, Pass],
        vec![Suit(1, Hearts), Pass, NT(1), Pass],
        vec![NT(7)],
    ] {
        let mut game = GameState::<()>::new();
        game.bids = history.clone();
        let seat = game.bidder().unwrap();
        let accepted: Vec<Bid> = every_bid
            .iter()
            .cloned()
            .filter(|&b| game.bid_is_legal(seat, b))
            .collect();
        let mut robot = legal_bids(&history);
        assert!(robot.iter().all(|&b| game.bid_is_legal(seat, b)));
        robot.sort();
        assert_eq!(accepted, robot, "after {}", bids_string(&history));
    }
    assert!(legal_bids(&[Suit(1, Hearts), Pass, Pass]).contains(&Double));
    assert!(!legal_bids(&[Suit(1, Hearts), Double]).contains(&Double));
    assert!(legal_bids(&[Suit(1, Hearts), Double]).contains(&Redouble));
    assert!(legal_bids(&[Suit(1, Hearts), Double, Pass, Pass]).contains(&Redouble));
    assert!(!legal_bids(&[Suit(1, Hearts), Double, Pass]).contains(&Redouble));
    assert!(!legal_bids(&[Suit(1, Hearts), Double, Redouble]).contains(&Redouble));
    assert!(!legal_bids(&[Suit(1, Hearts), Pass]).contains(&Redouble));
    assert_eq!(legal_bids(&[NT(7)]), vec![Pass, Double]);
}

/// The bid `system` makes with `hand` after `auction` with its table built
/// without the judgement's ask for aces or key cards, so that the contract
/// rules ask with their own Blackwood, as they did before it.
#[cfg(test)]
fn rules_asking_bid(system: BiddingSystem, auction: &[Bid], hand: &str) -> Bid {
    use std::str::FromStr;
    ConventionalBid(rules_asking_table(system)).bid(auction, Cards::from_str(hand).unwrap())
}

/// `system`'s table without the judgement's ask ([`rules_asking_bid`]),
/// built once.
#[cfg(test)]
fn rules_asking_table(system: BiddingSystem) -> Arc<Convention> {
    static TABLES: [OnceLock<Arc<Convention>>; 2] = [const { OnceLock::new() }; 2];
    match system {
        BiddingSystem::Sayc => TABLES[0].get_or_init(|| Arc::new(Convention::sayc_with(None))),
        BiddingSystem::TwoOverOne => TABLES[1].get_or_init(|| Arc::new(Convention::two_over_one_with(None))),
        BiddingSystem::Sheets => panic!("the Sheets table has no contract rules"),
    }
    .clone()
}

/// The bid `system` makes with `hand` after `auction`.
#[cfg(test)]
fn system_bid(system: BiddingSystem, auction: &[Bid], hand: &str) -> Bid {
    use std::str::FromStr;
    let cards = Cards::from_str(hand).unwrap();
    assert_eq!(13, cards.len(), "{} is not a hand", hand);
    ConventionalBid(system.convention()).bid(auction, cards)
}

#[test]
fn opener_rebids_after_a_two_level_response() {
    use bridge_deck::Suit::*;
    use Bid::*;

    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        for (auction, hand, rebid) in [
            // A new suit lower than the opening.
            (
                [Suit(1, Spades), Pass, Suit(2, Clubs), Pass],
                "S AQ432 H KJ32 D K32 C 3",
                Suit(2, Hearts),
            ),
            // A reverse.
            (
                [Suit(1, Hearts), Pass, Suit(2, Clubs), Pass],
                "S AKJ2 H AQ876 D K2 C K2",
                Suit(2, Spades),
            ),
            // A new suit at the three level.
            (
                [Suit(1, Spades), Pass, Suit(2, Hearts), Pass],
                "S AQ432 H 3 D K2 C KJ432",
                Suit(3, Clubs),
            ),
        ] {
            assert_eq!(
                rebid,
                system_bid(system, &auction, hand),
                "{:?} after {}",
                system,
                bids_string(&auction)
            );
        }
    }
}

#[test]
fn two_over_one_opener_bids_over_the_forcing_notrump() {
    use bridge_deck::Suit::*;
    use Bid::*;

    // A minimum 5-3-3-2 with two clubs bids its doubleton club in two over
    // one, and passes in SAYC, where 1NT is not forcing.
    let auction = [Suit(1, Spades), Pass, NT(1), Pass];
    let hand = "S AJ432 H K32 D Q32 C K2";
    assert_eq!(
        Suit(2, Clubs),
        system_bid(BiddingSystem::TwoOverOne, &auction, hand)
    );
    assert_eq!(Pass, system_bid(BiddingSystem::Sayc, &auction, hand));
}

#[test]
fn takeout_doubles_are_never_passed_for_want_of_a_suit() {
    use bridge_deck::Suit::*;
    use Bid::*;

    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        for (auction, hand, advance) in [
            (
                [Suit(1, Clubs), Double, Pass],
                "S 432 H 432 D 432 C 5432",
                Suit(1, Diamonds),
            ),
            (
                [Suit(1, Clubs), Double, Pass],
                "S 432 H Q432 D 432 C 432",
                Suit(1, Hearts),
            ),
            (
                [Suit(1, Spades), Double, Pass],
                "S 5432 H 432 D 432 C 432",
                Suit(2, Clubs),
            ),
        ] {
            assert_eq!(
                advance,
                system_bid(system, &auction, hand),
                "{:?} with {}",
                system,
                hand
            );
        }
    }
}

#[test]
fn sayc_raises_a_major_as_the_booklet_says() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let auction = [Suit(1, Spades), Pass];
    for (hand, sayc, two_over_one) in [
        // A limit raise, with four trumps or three, rather than a new suit.
        ("S KJ43 H 32 D A32 C Q432", Suit(3, Spades), Suit(3, Spades)),
        ("S KJ4 H 32 D A32 C Q5432", Suit(3, Spades), Suit(3, Spades)),
        // A game force with three trumps bids a new suit, and Jacoby 2NT
        // takes four.
        (
            "S KJ4 H 32 D AK32 C Q432",
            Suit(2, Diamonds),
            Suit(2, Diamonds),
        ),
        ("S KJ43 H 32 D AK3 C Q432", NT(2), NT(2)),
        // Twelve suit high card points with three trumps is too strong for SAYC's
        // limit raise, but not for two over one's.
        ("S KJ4 H 432 D AK3 C J543", Suit(2, Clubs), Suit(3, Spades)),
        // Raises count suit high card points, so with three trumps a doubleton adds
        // only ½, so twelve high card points stay twelve.
        ("S KJ4 H 32 D AK3 C J5432", Suit(2, Clubs), Suit(3, Spades)),
    ] {
        assert_eq!(sayc, system_bid(BiddingSystem::Sayc, &auction, hand));
        assert_eq!(
            two_over_one,
            system_bid(BiddingSystem::TwoOverOne, &auction, hand)
        );
    }
    // Four trumps raise 1D.
    assert_eq!(
        Suit(2, Diamonds),
        system_bid(
            BiddingSystem::Sayc,
            &[Suit(1, Diamonds), Pass],
            "S 432 H 32 D KJ43 C Q432"
        )
    );
}

#[test]
fn sayc_opener_rebids_as_the_booklet_says() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let sayc = Convention::sayc();
    let forcing = |auction: &[Bid]| {
        let description = format_as!(HTML, sayc.refine(auction).unwrap().description());
        description.into_string().contains("Forcing")
    };
    let one_level = [Suit(1, Diamonds), Pass, Suit(1, Hearts), Pass];
    // A new suit that is not a reverse does not force, after a one level
    // response, but everything forces after a two level response.
    assert!(!forcing(&[
        Suit(1, Diamonds),
        Pass,
        Suit(1, Hearts),
        Pass,
        Suit(2, Clubs)
    ]));
    assert!(!forcing(&[
        Suit(1, Diamonds),
        Pass,
        Suit(1, Hearts),
        Pass,
        Suit(1, Spades)
    ]));
    assert!(forcing(&[
        Suit(1, Diamonds),
        Pass,
        Suit(1, Spades),
        Pass,
        Suit(2, Hearts)
    ]));
    assert!(forcing(&[
        Suit(1, Spades),
        Pass,
        Suit(2, Clubs),
        Pass,
        Suit(2, Spades)
    ]));
    assert!(forcing(&[
        Suit(1, Spades),
        Pass,
        Suit(2, Clubs),
        Pass,
        Suit(2, Diamonds)
    ]));
    for (hand, rebid) in [
        ("S 3 H K32 D AQ432 C KJ32", Suit(2, Clubs)),
        // A four card spade suit is shown at the one level.
        ("S KJ32 H 3 D AQ43 C KJ32", Suit(1, Spades)),
        // 16 points with six diamonds is a jump rebid.
        ("S Q2 H 3 D AKJ432 C KJ32", Suit(3, Diamonds)),
    ] {
        assert_eq!(
            rebid,
            system_bid(BiddingSystem::Sayc, &one_level, hand),
            "{}",
            hand
        );
    }
    // A 1NT overcall is 15-18.
    assert_eq!(
        NT(1),
        system_bid(
            BiddingSystem::Sayc,
            &[Suit(1, Clubs)],
            "S AQ3 H KJ4 D Q54 C K432"
        )
    );
}

#[test]
fn sheets_patterns_each_end_in_one_bid() {
    // Sorting Sheets panics if any entry names more than one bid.
    Convention::sheets();
}

#[test]
fn shape_rules_and_alternatives() {
    use bridge_deck::Suit::*;
    use std::str::FromStr;
    let values = |hand: &str| Hand::from(Cards::from_str(hand).unwrap());
    let balanced = |hand: &str| ShapeRule::Balanced.holds(&values(hand));
    assert!(balanced("S AK3 H KQ4 D QJ5 C J932"));
    assert!(balanced("S AK32 H KQ4 D QJ C J932"));
    assert!(balanced("S AK432 H KQ4 D QJ C J93"));
    assert!(!balanced("S AK43 H KQ42 D QJ32 C J"));
    assert!(!balanced("S AK432 H KQ42 D QJ C J9"));
    assert!(ShapeRule::AtLeastAsLong(Spades, Hearts).holds(&values("S AK432 H KQ432 D Q C J2")));
    assert!(!ShapeRule::Longer(Spades, Hearts).holds(&values("S AK432 H KQ432 D Q C J2")));
    // A rule fits a hand that fits any of its ways.
    let rule = Convention::Rule {
        auctions: Auctions::new(["1C$"]).unwrap(),
        the_description: format_as!(HTML, ""),
        the_name: "Test",
        fits: vec![
            Fit::new(HandValuation::MIN.with_hcp(15), HandValuation::MAX),
            Fit::new(HandValuation::MIN, HandValuation::MAX.with_hcp(5)).with(ShapeRule::Balanced),
        ],
        forcing: Forcing::Passable,
    };
    assert!(rule.fits(&values("S AK3 H KQ4 D QJ5 C J932")));
    assert!(rule.fits(&values("S 432 H 432 D 432 C 5432")));
    assert!(!rule.fits(&values("S 5432 H 5432 D 5432 C 2")));
    assert!(!rule.fits(&values("S K32 H Q32 D J32 C K432")));
    // What partner learns is the hull of the ways.
    let (min, max) = rule.bounds();
    assert_eq!((0, 37), (min.hcp, max.hcp));
}

#[test]
fn sayc_opens_as_the_booklet_says() {
    use bridge_deck::Suit::*;
    use Bid::*;

    for (hand, opening) in [
        // Four spades, four hearts, three diamonds and two clubs open 1D.
        ("S AK32 H KQ32 D J32 C 32", Suit(1, Diamonds)),
        // 3-3 in the minors opens 1C, and 4-4 opens 1D.
        ("S AK32 H KQ3 D J32 C 432", Suit(1, Clubs)),
        ("S AK3 H K2 D QJ32 C 5432", Suit(1, Diamonds)),
        // The higher of two long suits of the same length, or the longer.
        ("S AK432 H KQ432 D 2 C 32", Suit(1, Spades)),
        ("S AK8765 H KQ8765 D C 2", Suit(1, Spades)),
        ("S AK432 H KQ8765 D C 32", Suit(1, Hearts)),
        ("S 2 H 32 D AK432 C KQ432", Suit(1, Diamonds)),
        ("S 32 H D AK8765 C KQ432", Suit(1, Diamonds)),
        // A 5-4-2-2 hand is not balanced, so it does not open 1NT.
        ("S AK432 H KQ42 D Q2 C 32", Suit(1, Spades)),
    ] {
        assert_eq!(
            opening,
            system_bid(BiddingSystem::Sayc, &[], hand),
            "{}",
            hand
        );
    }
}

#[test]
fn sayc_responds_as_the_booklet_says() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let over =
        |opening: crate::Bid, hand: &str| system_bid(BiddingSystem::Sayc, &[opening, Pass], hand);
    // Up the line with 4-4 in the majors, the higher with 5-5, and the
    // longer with 5-4.
    assert_eq!(
        Suit(1, Hearts),
        over(Suit(1, Clubs), "S KJ32 H Q432 D 432 C 32")
    );
    assert_eq!(
        Suit(1, Spades),
        over(Suit(1, Clubs), "S KJ432 H Q5432 D 3 C 32")
    );
    assert_eq!(
        Suit(1, Spades),
        over(Suit(1, Clubs), "S KJ432 H Q432 D 32 C 32")
    );
    // 16-18 balanced with no major responds 3NT to a minor, and 15-17 with
    // two trumps responds 3NT to a major.
    assert_eq!(NT(3), over(Suit(1, Clubs), "S AQ3 H KJ2 D KQ54 C Q32"));
    assert_eq!(NT(3), over(Suit(1, Spades), "S 32 H AKQ2 D Q32 C KJ32"));
    // Responder with values never passes for want of a bid.
    assert_eq!(
        Suit(2, Clubs),
        over(Suit(1, Spades), "S A73 H AK83 D J103 C 964")
    );
    assert_eq!(
        Suit(1, Diamonds),
        over(Suit(1, Clubs), "S AQ10 H 4 D KQ5 C K108743")
    );
    // The waiting response to a strong 2C.
    assert_eq!(
        Suit(2, Diamonds),
        system_bid(
            BiddingSystem::Sayc,
            &[Suit(2, Clubs), Pass],
            "S J32 H Q432 D 432 C 432"
        )
    );
}

#[test]
fn opener_rebids_a_five_card_suit_when_nothing_else_fits() {
    use bridge_deck::Suit::*;
    use Bid::*;

    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        assert_eq!(
            Suit(2, Hearts),
            system_bid(
                system,
                &[Suit(1, Hearts), Pass, Suit(2, Clubs), Pass],
                "S KJ32 H AQ876 D K32 C 3"
            )
        );
        assert_eq!(
            Suit(2, Diamonds),
            system_bid(
                system,
                &[Suit(1, Diamonds), Pass, Suit(1, Spades), Pass],
                "S 3 H KJ32 D AQ876 C K32"
            )
        );
    }
}

#[test]
fn sayc_competes_as_the_booklet_says() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let over = |hand: &str| system_bid(BiddingSystem::Sayc, &[Suit(1, Hearts)], hand);
    // A 1NT overcall before a takeout double, an overcall in a five card
    // suit before one, and a double with a hand too strong to overcall.
    assert_eq!(NT(1), over("S AQ3 H KJ4 D KQ54 C 432"));
    assert_eq!(Suit(1, Spades), over("S AQ432 H 4 D KQ54 C 432"));
    assert_eq!(Double, over("S AK2 H 4 D AKQ54 C K432"));
}

/// An unusual 2NT forces advancer to choose one of the two suits it shows: the
/// longer, and the higher when they are as long.  Any hand does, though one
/// with game values bids the game.
#[test]
fn sayc_advances_an_unusual_2nt() {
    use bridge_deck::Suit::*;
    use Bid::*;

    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        let advance = |opening: Bid, hand: &str| system_bid(system, &[opening, NT(2), Pass], hand);
        // Over a major the suits are the minors.
        let hearts = Suit(1, Hearts);
        assert_eq!(
            Suit(3, Diamonds),
            advance(hearts, "S KQJ74 H 65 D 863 C T87")
        );
        assert_eq!(
            Suit(3, Diamonds),
            advance(hearts, "S KQJ74 H 652 D 863 C T8")
        );
        assert_eq!(Suit(3, Clubs), advance(hearts, "S KQJ74 H 652 D T8 C 863"));
        assert_eq!(Suit(3, Clubs), advance(hearts, "S KQJ7 H 652 D 86 C T874"));
        let spades = Suit(1, Spades);
        assert_eq!(
            Suit(3, Diamonds),
            advance(spades, "S 65 H KQJ74 D 863 C T87")
        );
        // Over diamonds they are clubs and hearts, and over clubs diamonds
        // and hearts.
        let diamonds = Suit(1, Diamonds);
        assert_eq!(
            Suit(3, Hearts),
            advance(diamonds, "S KQJ74 H 652 D T8 C 863")
        );
        assert_eq!(
            Suit(3, Clubs),
            advance(diamonds, "S KQJ74 H 65 D T8 C 8632")
        );
        let clubs = Suit(1, Clubs);
        assert_eq!(Suit(3, Hearts), advance(clubs, "S KQJ7 H 652 D 863 C T87"));
        assert_eq!(
            Suit(3, Diamonds),
            advance(clubs, "S KQJ74 H 65 D 863 C T87")
        );
        // A double of the 2NT changes nothing, and game values bid a game.
        let after_double = [hearts, NT(2), Double];
        assert_eq!(
            Suit(3, Diamonds),
            system_bid(system, &after_double, "S KQJ74 H 65 D 863 C T87")
        );
        // The judgement chooses the contract: here a slam in clubs, with nine
        // trumps and 19 points.
        assert_eq!(Suit(6, Clubs), advance(hearts, "S AKQ2 H 65 D AK3 C KT87"));
    }
}

#[test]
fn bids_with_several_entries_describe_them_all() {
    use bridge_deck::Suit::*;
    use Bid::*;
    // 2C over a forcing notrump is a new suit, or what is left.
    let two_over_one = Convention::two_over_one();
    let auction = [Suit(1, Spades), Pass, NT(1), Pass, Suit(2, Clubs)];
    let description = two_over_one.refine(&auction).unwrap().description();
    let description = description.into_string();
    assert!(description.contains("<em>or</em>"), "{}", description);
    assert!(description.contains("may be short"), "{}", description);
}

/// The places in seeded auctions where two entries of `convention` that are
/// not defaults describe the same bid, or where a default is listed before an
/// entry that is not, with how often each occurs.
#[cfg(test)]
fn overlaps(convention: &Arc<Convention>, deals: u64) -> Vec<(usize, String)> {
    let mut seen = std::collections::BTreeMap::new();
    for (_, _, bids) in seeded_deals(convention.clone(), deals) {
        for n in 0..bids.len() {
            for b in legal_bids(&bids[..n]) {
                let mut auction = bids[..n].to_vec();
                auction.push(b);
                let matching: Vec<&Convention> = convention
                    .entries()
                    .iter()
                    .filter(|e| e.matches(&auction))
                    .collect();
                let is_default = |e: &&Convention| {
                    matches!(e, Convention::Forced { .. } | Convention::Judged { .. })
                };
                let conventional = matching.iter().filter(|e| !is_default(e)).count();
                // Before tables were read in order, the first entry to match
                // decided, so a default listed before a conventional entry
                // also changes what Sheets means.
                let default_first = matching.first().is_some_and(is_default) && conventional > 0;
                if conventional > 1 || default_first {
                    let names: Vec<String> = matching
                        .iter()
                        .map(|e| {
                            format!(
                                "{} {}",
                                e.name().into_string(),
                                e.auctions().unwrap().patterns()[0].source()
                            )
                        })
                        .collect();
                    *seen.entry(names.join("  &&  ")).or_insert(0) += 1;
                }
            }
        }
    }
    seen.into_iter().map(|(k, v)| (v, k)).collect()
}

/// The holes the robots fall into in seeded auctions: a pass when partner's
/// bid forces, for want of anything that fits, and a call whose meaning does
/// not cover the hand that made it, so that partner is told something false.
#[cfg(test)]
fn holes(convention: &Arc<Convention>, deals: u64) -> Vec<String> {
    use rayon::prelude::*;
    let holes_in = |(seed, hands, bids): (u64, Vec<Cards>, Vec<Bid>)| {
        let mut holes = Vec::new();
        for n in 0..bids.len() {
            let hand = hands[n % 4];
            let values = Hand::from(hand);
            let auction = &bids[..=n];
            let mut hole = |what: String| {
                holes.push(format!(
                    "{seed} {}: {what} with {}",
                    bids_string(auction),
                    format_as!(UTF8, hand).into_string().replace('\n', " ")
                ))
            };
            let forced = n >= 2
                && bids[n - 1] == Bid::Pass
                && convention.check_forcing(&bids[..n - 1]) >= Forcing::Forcing;
            if bids[n] == Bid::Pass && forced {
                hole("passes a forcing bid".to_string());
            }
            if let Some(meaning) = convention.refine(auction) {
                if !meaning.describes(&values) {
                    hole(format!("{} does not describe the hand", meaning.the_name()));
                }
            }
        }
        holes
    };
    seeded_deals(convention.clone(), deals).into_par_iter().flat_map_iter(holes_in).collect()
}

#[test]
fn sayc_has_no_holes() {
    let mut report = String::new();
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        let holes = holes(&system.convention(), 300);
        if !holes.is_empty() {
            report.push_str(&format!("{:?} has {} holes:\n", system, holes.len()));
            report.push_str(&holes[..holes.len().min(40)].join("\n"));
            report.push('\n');
        }
    }
    assert!(report.is_empty(), "{}", report);
}

/// The contract rules invite a game only in a suit that one of the partners
/// has shown, so the first bid of a suit, such as a jump shift or a new suit
/// over a weak two, is not an invitation with eight cards in it.
#[test]
fn the_rules_invite_only_in_a_suit_that_was_shown() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let table = BiddingSystem::Sayc.convention();
    let invites = |bids: &[Bid]| {
        matches!(
            table.refine(bids),
            Some(Convention::Contracted { reason, .. }) if reason.rule == rules::Rule::Invite
        )
    };
    // The first bid of a suit.
    assert!(!invites(&[Suit(1, Diamonds), Pass, Suit(2, Spades)]));
    assert!(!invites(&[Suit(1, Spades), Pass, Suit(3, Hearts)]));
    assert!(!invites(&[Suit(2, Clubs), Pass, Suit(3, Hearts)]));
    assert!(!invites(&[Suit(2, Diamonds), Pass, Suit(2, Spades)]));
    assert!(!invites(&[NT(2), Pass, Suit(3, Spades)]));
    assert!(!invites(&[NT(1), Pass, NT(2), Pass, Suit(3, Hearts)]));
    // A raise of partner's suit, and notrump, are invitations as before.
    assert!(invites(&[Suit(1, Hearts), Pass, Suit(3, Hearts)]));
    assert!(invites(&[NT(1), Pass, NT(2)]));
}

/// Sheets opens and responds in its longer suit, and in the higher of two
/// suits of the same length, except that it opens 1C with three cards in
/// each minor and responds 1H with four cards in each major.
#[test]
fn sheets_bids_the_longer_suit() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let sheets = |auction: &[Bid], hand: &str| system_bid(BiddingSystem::Sheets, auction, hand);
    // The opening is the same in the first three seats.
    for passes in 0..3 {
        let opens = |hand: &str| sheets(&vec![Pass; passes], hand);
        // Six hearts and five spades, then five of each.
        assert_eq!(Suit(1, Hearts), opens("S AK752 H KQ8643 D 9 C 2"));
        assert_eq!(Suit(1, Spades), opens("S AK752 H KQ864 D 92 C 2"));
        // Four clubs and three diamonds, four of each, then three of each.
        assert_eq!(Suit(1, Clubs), opens("S AK7 H KQ8 D 964 C Q732"));
        assert_eq!(Suit(1, Diamonds), opens("S AK7 H Q8 D K964 C Q873"));
        assert_eq!(Suit(1, Clubs), opens("S AK72 H KQ8 D 964 C Q73"));
        assert_eq!(Suit(1, Diamonds), opens("S AK72 H KQ83 D 964 C Q7"));
    }
    // Responder bids four card majors up the line, the longer major
    // first, and spades first with five of each.
    let responds = |hand: &str| sheets(&[Suit(1, Diamonds), Pass], hand);
    assert_eq!(Suit(1, Hearts), responds("S A972 H AQJ7 D 106 C K87"));
    assert_eq!(Suit(1, Hearts), responds("S A987 H J108643 D 4 C J2"));
    assert_eq!(Suit(1, Spades), responds("S KJ972 H AQJ73 D 10 C 87"));
    assert_eq!(Suit(1, Spades), responds("S KJ972 H AQJ7 D 106 C 87"));
}

/// After a strong 2C and a weak 2D, opener rebids the longer suit, and the
/// higher of two suits of the same length, in every system.
#[test]
fn a_strong_two_rebids_the_longer_suit() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let auction = [Suit(2, Clubs), Pass, Suit(2, Diamonds), Pass];
    for system in BiddingSystem::ALL {
        let rebids = |hand: &str| system_bid(system, &auction, hand);
        // These hands have too few points for the notrump rebids, which go
        // by points alone.
        assert_eq!(Suit(3, Clubs), rebids("S A H 2 D AQJ52 C KQJ762"));
        assert_eq!(Suit(3, Diamonds), rebids("S A2 H 2 D AQJ52 C KQJ76"));
        assert_eq!(Suit(2, Hearts), rebids("S AQJ52 H KQJ762 D A C 2"));
        assert_eq!(Suit(2, Spades), rebids("S AQJ52 H KQJ76 D A C 32"));
    }
}

/// Sheets has no fallbacks, so that read in order it bids just as it did
/// when the most forcing bid won and only the first entry for a bid counted.
#[test]
fn sheets_entries_do_not_overlap() {
    assert_eq!(
        Vec::<(usize, String)>::new(),
        overlaps(&BiddingSystem::Sheets.convention(), 200)
    );
}

#[test]
fn sayc_responds_to_1nt_as_the_booklet_says() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let over = |hand: &str| system_bid(BiddingSystem::Sayc, &[NT(1), Pass], hand);
    // Stayman needs a four card major, so game and invitational hands
    // without one bid notrump.
    assert_eq!(NT(3), over("S 8 H AJ9 D QJ842 C Q975"));
    assert_eq!(NT(2), over("S 65 H 52 D AK42 C J10963"));
    assert_eq!(Suit(2, Clubs), over("S KJ32 H 52 D AK42 C J63"));
    // A transfer with five hearts, however weak, and the relay to 3C with
    // a weak six card minor.
    assert_eq!(Suit(2, Diamonds), over("S 32 H 97532 D 542 C 763"));
    assert_eq!(Suit(2, Spades), over("S J76 H 92 D J98653 C Q5"));
    assert_eq!(NT(4), over("S KQ2 H AJ3 D KQ54 C Q32"));
    // Opener accepts the transfer, at the three level with 17 and four
    // trumps.
    let transfer = [NT(1), Pass, Suit(2, Diamonds), Pass];
    assert_eq!(
        Suit(3, Hearts),
        system_bid(BiddingSystem::Sayc, &transfer, "S AQ43 H K732 D KQ8 C A5")
    );
    assert_eq!(
        Suit(2, Hearts),
        system_bid(BiddingSystem::Sayc, &transfer, "S AQ4 H Q73 D KQ82 C A54")
    );
}

#[test]
fn stayman_is_understood_alike_in_every_seat() {
    use bridge_deck::Suit::*;
    use Bid::*;

    for system in BiddingSystem::ALL {
        let convention = system.convention();
        let understood = |history: &[crate::Bid]| -> Vec<crate::Bid> {
            legal_bids(history)
                .into_iter()
                .filter(|&b| convention.refine2(b, history).is_some())
                .collect()
        };
        assert_eq!(
            understood(&[NT(1), Pass, Suit(2, Clubs), Pass]),
            understood(&[Pass, Pass, NT(1), Pass, Suit(2, Clubs), Pass]),
            "{:?}",
            system
        );
    }
}

#[test]
fn sayc_opener_jumps_with_a_maximum() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let auction = [Suit(1, Clubs), Pass, Suit(1, Spades), Pass];
    // Four trumps and 19 or more go straight to game.
    assert_eq!(
        Suit(4, Spades),
        system_bid(BiddingSystem::Sayc, &auction, "S AKJ3 H KQ62 D 3 C KQJ10")
    );
    // A jump shift otherwise.
    assert_eq!(
        Suit(3, Hearts),
        system_bid(
            BiddingSystem::Sayc,
            &[Suit(1, Diamonds), Pass, Suit(1, Spades), Pass],
            "S A3 H AKJ4 D AQJ54 C 32"
        )
    );
}

#[test]
fn sheets_two_suited_overcalls() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let sheets =
        |auction: &[crate::Bid], hand: &str| system_bid(BiddingSystem::Sheets, auction, hand);
    // Michaels over a minor shows both majors, and advancer bids the
    // longer.
    assert_eq!(
        Suit(2, Clubs),
        sheets(&[Suit(1, Clubs)], "S KQ432 H AJ432 D 32 C 2")
    );
    let michaels = [Suit(1, Clubs), Suit(2, Clubs), Pass];
    assert_eq!(
        Suit(2, Hearts),
        sheets(&michaels, "S 32 H Q54 D K5432 C 432")
    );
    // Michaels forces, and with nine trumps advancer bids 2H all the same,
    // as there is no law of total tricks any more.
    assert_eq!(
        Suit(2, Hearts),
        sheets(&michaels, "S 32 H Q542 D K543 C 432")
    );
    assert_eq!(
        Suit(2, Spades),
        sheets(&michaels, "S Q32 H 542 D K543 C 432")
    );
    // Over a major it shows the other major and a minor, and advancer
    // without support asks which minor with 2NT.
    assert_eq!(
        Suit(2, Hearts),
        sheets(&[Suit(1, Hearts)], "S KQ432 H 2 D AJ432 C 32")
    );
    let michaels = [Suit(1, Hearts), Suit(2, Hearts), Pass];
    assert_eq!(
        Suit(2, Spades),
        sheets(&michaels, "S Q32 H 5432 D K54 C 432")
    );
    assert_eq!(NT(2), sheets(&michaels, "S 32 H 5432 D K543 C Q43"));
    assert_eq!(
        Suit(3, Diamonds),
        sheets(
            &[Suit(1, Hearts), Suit(2, Hearts), Pass, NT(2), Pass],
            "S KQ432 H 2 D AJ432 C 32"
        )
    );
    // The unusual 2NT, and advancer's choice of its suits.
    assert_eq!(
        NT(2),
        sheets(&[Suit(1, Spades)], "S 2 H 32 D KQ432 C AJ432")
    );
    assert_eq!(
        Suit(3, Clubs),
        sheets(&[Suit(1, Spades), NT(2), Pass], "S 5432 H K543 D 32 C Q43")
    );
}

#[test]
fn sheets_stayman_needs_a_four_card_major() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let over = |hand: &str| system_bid(BiddingSystem::Sheets, &[NT(1), Pass], hand);
    assert_eq!(Suit(2, Clubs), over("S KJ32 H 52 D AK42 C J63"));
    assert_ne!(Suit(2, Clubs), over("S 8 H AJ9 D QJ842 C Q975"));
    assert_ne!(Suit(2, Clubs), over("S 432 H 432 D 5432 C 432"));
}

/// Sheets competes over an opening made in any seat: with shortness in the
/// opened suit and support for the others, a hand makes a takeout double of
/// a third or fourth seat opening just as it does of a first or second seat
/// one, and partner answers the double.
#[test]
fn sheets_makes_a_takeout_double_in_any_seat() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let hand = "S KJ97 H K762 D 9 C KQ63";
    for opened in [
        vec![Suit(1, Diamonds)],
        vec![Pass, Suit(1, Diamonds)],
        vec![Pass, Pass, Suit(1, Diamonds)],
        vec![Pass, Pass, Pass, Suit(1, Diamonds)],
    ] {
        assert_eq!(
            Double,
            system_bid(BiddingSystem::Sheets, &opened, hand),
            "{:?}",
            opened
        );
    }
    // Partner, with four spades and a weak hand, answers the double in the
    // same way after a third seat opening.
    assert_eq!(
        Suit(1, Spades),
        system_bid(
            BiddingSystem::Sheets,
            &[Pass, Pass, Suit(1, Diamonds), Double, Pass],
            "S 8632 H J84 D K75 C J97"
        )
    );
    // The same double of the response to a third seat opening.
    assert_eq!(
        Double,
        system_bid(
            BiddingSystem::Sheets,
            &[Pass, Pass, Suit(1, Diamonds), Pass, Suit(1, Hearts)],
            "S KJ97 H 9 D K76 C KQ632"
        )
    );
}

/// In fourth seat a hand opens when its points and its spades come to 15,
/// and opens a five card major as in the other seats.
#[test]
fn sheets_opens_by_the_rule_of_15_in_fourth_seat() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let opens = |hand: &str| system_bid(BiddingSystem::Sheets, &[Pass, Pass, Pass], hand);
    // 15 long points and two spades, or 13 and three.
    assert_eq!(Suit(1, Hearts), opens("S K2 H AQJ54 D 432 C A53"));
    assert_eq!(Suit(1, Hearts), opens("S K32 H AQJ54 D 432 C A5"));
    assert_eq!(Suit(1, Clubs), opens("S K32 H K32 D 432 C AQJ4"));
    // 11 long points and three spades is not enough.
    assert_eq!(Pass, opens("S K32 H QJ32 D 432 C AJ4"));
    // 11 and four spades is.
    assert_eq!(Suit(1, Diamonds), opens("S K432 H 32 D AQ32 C Q43"));
}

/// The answer to a takeout double of a response takes four cards in the suit
/// it bids, and says nothing about the opponents' suits.
#[test]
fn sheets_answers_a_double_of_a_response_in_its_own_suit() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let doubled = [Suit(1, Diamonds), Pass, Suit(1, Hearts), Double, Pass];
    let answers = |hand: &str| system_bid(BiddingSystem::Sheets, &doubled, hand);
    assert_eq!(Suit(2, Clubs), answers("S 432 H 32 D 432 C 65432"));
    assert_eq!(Suit(1, Spades), answers("S 5432 H 32 D 5432 C 432"));

    let mut answered = doubled.to_vec();
    answered.push(Suit(2, Clubs));
    let (shown, _) = Convention::sheets().valuation(&answered);
    assert_eq!(
        [4, 0, 0, 0],
        [Clubs, Diamonds, Hearts, Spades].map(|s| shown.length[s])
    );
}

/// A raise of partner's major may have any number of trumps from three up.
#[test]
fn sheets_raises_a_major_with_five_trumps() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let sheets = |auction: &[Bid], hand: &str| system_bid(BiddingSystem::Sheets, auction, hand);
    let hearts = [Suit(1, Hearts), Pass];
    assert_eq!(Suit(2, Hearts), sheets(&hearts, "S 32 H K9652 D Q43 C J54"));
    // With a limit raise's points the judgement bids game itself.
    assert_eq!(Suit(4, Hearts), sheets(&hearts, "S 32 H K9652 D AQ3 C Q54"));
    let spades = [Suit(1, Spades), Pass];
    assert_eq!(Suit(2, Spades), sheets(&spades, "S K9652 H 32 D Q43 C J54"));
    assert_eq!(Suit(4, Spades), sheets(&spades, "S K9652 H 32 D AQ3 C Q54"));
}

/// A splinter takes 10 to 12 points outside its short suit, wherever among
/// the other suits they are.
#[test]
fn sheets_splinters_in_any_short_suit() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let sheets = |auction: &[Bid], hand: &str| system_bid(BiddingSystem::Sheets, auction, hand);
    let hearts = [Suit(1, Hearts), Pass];
    assert_eq!(Suit(4, Clubs), sheets(&hearts, "S K32 H KJ32 D AJ432 C 2"));
    assert_eq!(
        Suit(4, Diamonds),
        sheets(&hearts, "S K32 H KJ32 D 2 C AJ432")
    );
    assert_eq!(Suit(3, Spades), sheets(&hearts, "S 2 H KJ32 D K32 C AJ432"));
    let spades = [Suit(1, Spades), Pass];
    assert_eq!(Suit(4, Clubs), sheets(&spades, "S KJ32 H K32 D AJ432 C 2"));
    assert_eq!(
        Suit(4, Diamonds),
        sheets(&spades, "S KJ32 H K32 D 2 C AJ432")
    );
    assert_eq!(Suit(4, Hearts), sheets(&spades, "S KJ32 H 2 D K32 C AJ432"));
}

/// A game force has to be answered. Opener bids game over Jacoby 2NT or a
/// splinter, with the option to cue after Jacoby even on a hand with few
/// high card points and enough suit high card points.
#[test]
fn sheets_opener_bids_game_after_a_game_forcing_raise() {
    use bridge_deck::Suit::*;
    use rand::SeedableRng;
    use Bid::*;

    // Jacoby 2NT, and a splinter in each of the other suits.
    let forcing_raises = |major: bridge_deck::Suit| -> Vec<Bid> {
        bridge_deck::Suit::ALL
            .iter()
            .filter(|&&suit| suit != major)
            .map(|&suit| Suit(if suit > major { 3 } else { 4 }, suit))
            .chain([NT(2)])
            .collect()
    };

    // Openers with the least and a little more.
    let sheets = |auction: &[Bid], hand: &str| system_bid(BiddingSystem::Sheets, auction, hand);
    for (major, hands) in [
        (
            Hearts,
            [
                ("S K3 H AJ872 D Q92 C 854", Suit(4, Hearts)),
                ("S K3 H AKJ72 D Q92 C J54", Suit(4, Hearts)),
            ],
        ),
        (
            Spades,
            [
                // Sheets cues the heart ace at three over Jacoby.
                ("S AJ1073 H A5 D K542 C Q8", Suit(3, Hearts)),
                ("S AKJ72 H K4 D Q92 C J54", Suit(4, Spades)),
            ],
        ),
    ] {
        for force in forcing_raises(major) {
            for (hand, over_jacoby) in hands {
                let auction = [Suit(1, major), Pass, force, Pass];
                let expected = if force == NT(2) { over_jacoby } else { Suit(4, major) };
                assert_eq!(expected, sheets(&auction, hand), "{auction:?} {hand}");
            }
        }
    }

    // However it is held, the hand does not pass.
    let mut bidder = ConventionalBid(BiddingSystem::Sheets.convention());
    let mut rng = rand::rngs::StdRng::seed_from_u64(0);
    for major in [Hearts, Spades] {
        let mut tested = 0;
        while tested < 150 {
            let mut deck = Cards::ALL;
            let hand = deck.pick_rng(&mut rng, 13).unwrap();
            // Opener has the five cards that opening a major takes.
            if hand.in_suit(major).len() < 5 {
                continue;
            }
            tested += 1;
            for force in forcing_raises(major) {
                let auction = [Suit(1, major), Pass, force, Pass];
                assert_ne!(Pass, bidder.bid(&auction, hand), "{auction:?} {hand}");
            }
        }
    }
}

/// Over a splinter after 1C or 1D, opener bids 3NT when they stop the short
/// suit, with the ace, Kx or Qxx, and five of the minor when they do not.
#[test]
fn sheets_opener_bids_game_after_a_minor_splinter() {
    use bridge_deck::Suit::*;
    use rand::SeedableRng;
    use Bid::*;

    let sheets = |auction: &[Bid], hand: &str| system_bid(BiddingSystem::Sheets, auction, hand);
    let over_spades = [Suit(1, Clubs), Pass, Suit(3, Spades), Pass];
    assert_eq!(NT(3), sheets(&over_spades, "S A93 H Q1042 D K C KQJ32"));
    assert_eq!(NT(3), sheets(&over_spades, "S K9 H Q1042 D K3 C AQJ32"));
    assert_eq!(NT(3), sheets(&over_spades, "S Q93 H A1042 D K C KQJ32"));
    assert_eq!(
        Suit(5, Clubs),
        sheets(&over_spades, "S J93 H Q1042 D K C AKQJ2")
    );
    assert_eq!(
        Suit(5, Clubs),
        sheets(&over_spades, "S Q9 H A1042 D K3 C KQJ32")
    );
    assert_eq!(
        Suit(5, Clubs),
        sheets(&over_spades, "S K H AJ1042 D 93 C KQJ32")
    );
    let over_hearts = [Suit(1, Diamonds), Pass, Suit(3, Hearts), Pass];
    assert_eq!(NT(3), sheets(&over_hearts, "S 10976 H AK85 D AJ7 C Q2"));
    assert_eq!(
        Suit(5, Diamonds),
        sheets(&over_hearts, "S A976 H 8 D AJ742 C KQ2")
    );

    // However it is held, the hand does not pass, and bids 3NT exactly when
    // it stops the short suit, if it is short of a strong 2C opening, which
    // opposite the splinter's 10 points might look for a slam.
    let mut bidder = ConventionalBid(BiddingSystem::Sheets.convention());
    let mut rng = rand::rngs::StdRng::seed_from_u64(0);
    for opening in [Clubs, Diamonds] {
        for short in [Diamonds, Hearts, Spades] {
            if short == opening {
                continue;
            }
            let level = if short > opening { 3 } else { 4 };
            let auction = [Suit(1, opening), Pass, Suit(level, short), Pass];
            for _ in 0..100 {
                let mut deck = Cards::ALL;
                let hand = deck.pick_rng(&mut rng, 13).unwrap();
                if hand.values().lhcp >= 23 {
                    continue;
                }
                let held = hand.in_suit(short);
                let points = held.values().hcp_in_suit[short];
                let stopped = points >= 4
                    || (held.len() >= 2 && points >= 3)
                    || (held.len() >= 3 && points >= 2);
                let expected = if stopped { NT(3) } else { Suit(5, opening) };
                assert_eq!(expected, bidder.bid(&auction, hand), "{auction:?} {hand}");
            }
        }
    }
}

/// Every system splinters, with the same hands, but SAYC and 2/1 take five
/// trumps over 1C, as their raises do.
#[test]
fn every_system_splinters() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let one = |suit| [Suit(1, suit), Pass];
    for system in BiddingSystem::ALL {
        let bid = |auction: &[Bid], hand| system_bid(system, auction, hand);
        let hand = "S 5 H KJ74 D AJ43 C Q852";
        assert_eq!(Suit(3, Spades), bid(&one(Hearts), hand), "{system:?}");
        let hand = "S AJ43 H 5 D Q852 C KJ74";
        assert_eq!(Suit(4, Hearts), bid(&one(Spades), hand), "{system:?}");
        // Too strong, with 13 points outside the singleton.
        let hand = "S 5 H KJ74 D AQ43 C K852";
        assert_ne!(Suit(3, Spades), bid(&one(Hearts), hand), "{system:?}");
        // A singleton king is not a splinter.
        let hand = "S K H KJ74 D A743 C Q852";
        assert_ne!(Suit(3, Spades), bid(&one(Hearts), hand), "{system:?}");
        let hand = "S 5 H 874 D AJ43 C KQ852";
        assert_eq!(Suit(3, Spades), bid(&one(Clubs), hand), "{system:?}");
        let hand = "S 5 H 874 D AJ432 C KQ85";
        assert_eq!(
            system == BiddingSystem::Sheets,
            bid(&one(Clubs), hand) == Suit(3, Spades),
            "{system:?}"
        );
    }
}

#[test]
fn sayc_responder_rebids_as_the_booklet_says() {
    use bridge_deck::Suit::*;
    use Bid::*;

    // 1D 1H 1S: with ten points and four spades responder invites, and
    // opener with 17 bids game.
    let auction = [
        Pass,
        Suit(1, Diamonds),
        Pass,
        Suit(1, Hearts),
        Pass,
        Suit(1, Spades),
        Pass,
    ];
    let west = "S J432 H AQ975 D C K1032";
    assert_eq!(
        Suit(3, Spades),
        system_bid(BiddingSystem::Sayc, &auction, west)
    );
    let mut invited = auction.to_vec();
    invited.extend([Suit(3, Spades), Pass]);
    let east = "S AK96 H 2 D KQJ6 C A876";
    assert_eq!(
        Suit(4, Spades),
        system_bid(BiddingSystem::Sayc, &invited, east)
    );

    let after = |hand: &str| system_bid(BiddingSystem::Sayc, &auction[1..], hand);
    // Weaker hands sign off: a raise with four spades, a rebid with six
    // hearts, preference with three diamonds, or 1NT.
    assert_eq!(Suit(2, Spades), after("S J432 H Q9875 D 32 C K2"));
    assert_eq!(Suit(2, Hearts), after("S 2 H KQ9875 D 32 C 5432"));
    assert_eq!(Suit(2, Diamonds), after("S 2 H KQ987 D 432 C 5432"));
    assert_eq!(NT(1), after("S Q2 H KJ98 D 43 C Q5432"));
    // Game values without a fit bid 3NT, and a new suit forces.
    assert_eq!(NT(3), after("S Q2 H AKJ8 D 432 C KQ32"));
    let sayc = Convention::sayc();
    let mut new_suit = auction[1..].to_vec();
    new_suit.push(Suit(2, Clubs));
    let description = sayc.refine(&new_suit).unwrap().description().into_string();
    assert!(description.contains("Forcing"), "{}", description);
}

#[test]
fn sayc_jumps_to_three_and_four_of_a_major_as_the_booklet_says() {
    use bridge_deck::Suit::*;
    use Bid::*;

    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        for (auction, hand, bid) in [
            // 1M-4M is five trumps and a singleton or void with at most 9
            // HCP.  Without the shortness it is a single raise, and with 10
            // HCP it is too strong.
            (
                &[Suit(1, Spades), Pass][..],
                "S Q5432 H 3 D 8765 C 432",
                Suit(4, Spades),
            ),
            (
                &[Suit(1, Spades), Pass],
                "S KJ432 H - D QJ765 C 432",
                Suit(4, Spades),
            ),
            (
                &[Suit(1, Spades), Pass],
                "S KJ432 H 32 D Q76 C 432",
                Suit(2, Spades),
            ),
            // 1NT-3M is a six card suit with slam interest: slam may make
            // with 16 long points opposite 1NT's maximum.  With less,
            // responder transfers.
            (&[NT(1), Pass], "S AKJ432 H K2 D A32 C 32", Suit(3, Spades)),
            (&[NT(1), Pass], "S 32 H AKJ432 D A32 C K2", Suit(3, Hearts)),
            (&[NT(1), Pass], "S AKJ432 H K2 D Q32 C 32", Suit(2, Hearts)),
            // Opener bids the slam that is sure opposite 16, and otherwise
            // game, after which responder bids the slam that is sure.
            (
                &[NT(1), Pass, Suit(3, Spades), Pass],
                "S Q2 H AQ3 D KJ54 C AJ43",
                Suit(6, Spades),
            ),
            (
                &[NT(1), Pass, Suit(3, Spades), Pass],
                "S Q2 H AQ3 D KJ54 C K543",
                Suit(4, Spades),
            ),
            // The judgement asks for key cards with three of them, where the
            // booklet would pass.
            (
                &[NT(1), Pass, Suit(3, Spades), Pass, Suit(4, Spades), Pass],
                "S AKJ432 H K2 D A32 C 32",
                NT(4),
            ),
            (
                &[NT(1), Pass, Suit(3, Spades), Pass, Suit(4, Spades), Pass],
                "S AKJ432 H K2 D A32 C A2",
                NT(4),
            ),
        ] {
            assert_eq!(
                bid,
                system_bid(system, auction, hand),
                "{:?} {}",
                auction,
                hand
            );
        }
    }
}

#[test]
fn sayc_answers_2nt_after_2c_and_a_weak_two_as_the_booklet_says() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let two_clubs = [Suit(2, Clubs), Pass, Suit(2, Diamonds), Pass];
    let two_notrump = [Suit(2, Clubs), Pass, Suit(2, Diamonds), Pass, NT(2), Pass];
    let weak_two = [Suit(2, Diamonds), Pass, NT(2), Pass];
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        for (auction, hand, bid) in [
            // 2NT after 2C-2D is 22-24 balanced, and a 21 opens 2NT.
            (&[][..], "S AKQ2 H AK3 D AJ2 C 432", NT(2)),
            (&two_clubs, "S AKQ2 H AK3 D AQ2 C Q32", NT(2)),
            (&two_clubs, "S AKQ2 H AK3 D AQ2 C 432", NT(2)),
            // Responder answers as over a 2NT opening: game with the 3
            // points that make 25, Stayman with a four card major, and a
            // transfer with five.
            (&two_notrump, "S Q52 H 932 D Q10 C 98732", NT(3)),
            (&two_notrump, "S Q532 H 932 D Q10 C 9873", Suit(3, Clubs)),
            (&two_notrump, "S Q5432 H 932 D Q10 C 987", Suit(3, Hearts)),
            (&two_notrump, "S 5432 H 932 D 1092 C 987", Pass),
            // Over a weak two's 2NT, which forces, opener rebids the suit
            // with a minimum.
            (&weak_two, "S 7 H 1076 D AJ9762 C J97", Suit(3, Diamonds)),
        ] {
            assert_eq!(
                bid,
                system_bid(system, auction, hand),
                "{system:?} {auction:?} {hand}"
            );
        }
    }
}

#[test]
fn sayc_responds_to_3nt_as_the_booklet_says() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let stayman = [NT(3), Pass, Suit(4, Clubs), Pass];
    let no_major = [NT(3), Pass, Suit(4, Clubs), Pass, Suit(4, Diamonds), Pass];
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        for (auction, hand, bid) in [
            // 25-27 balanced opens 3NT rather than 2C.
            (&[][..], "S AKQ2 H AK3 D AQ2 C KJ3", NT(3)),
            // Responder transfers with a five card major, and passes with
            // too little for a slam.
            (
                &[NT(3), Pass][..],
                "S 32 H KJ432 D A32 C 432",
                Suit(4, Diamonds),
            ),
            (&[NT(3), Pass], "S 65432 H 432 D 432 C 32", Suit(4, Hearts)),
            (&[NT(3), Pass], "S 5432 H 432 D 432 C 432", Pass),
            // Stayman takes a four card major and the 6 points that make a
            // slam possible opposite 27, or 5-5 in the majors at any
            // strength.  Without a major the rules invite with 4NT.
            (&[NT(3), Pass], "S Q432 H K32 D 432 C Q32", Suit(4, Clubs)),
            (&[NT(3), Pass], "S J8765 H 98765 D 32 C 3", Suit(4, Clubs)),
            (&[NT(3), Pass], "S 532 H 432 D K432 C QJ2", NT(4)),
            (&stayman, "S AKQ H AK32 D AQ2 C K32", Suit(4, Hearts)),
            (&stayman, "S AKQ H AK3 D AQ32 C K32", Suit(4, Diamonds)),
            // After 4D, 4NT is quantitative, and 5-5 lets opener choose.
            (&no_major, "S Q432 H K32 D 432 C Q32", NT(4)),
            (&no_major, "S Q432 H K32 D K32 C Q32", NT(6)),
            (&no_major, "S J8765 H 98765 D 32 C 3", Suit(4, Hearts)),
            (
                &[
                    NT(3),
                    Pass,
                    Suit(4, Clubs),
                    Pass,
                    Suit(4, Diamonds),
                    Pass,
                    Suit(4, Hearts),
                    Pass,
                ],
                "S AK H AQ3 D AKJ4 C KQJ2",
                Pass,
            ),
            (
                &[
                    NT(3),
                    Pass,
                    Suit(4, Clubs),
                    Pass,
                    Suit(4, Diamonds),
                    Pass,
                    Suit(4, Hearts),
                    Pass,
                ],
                "S AKQ H A3 D AKJ4 C KQJ2",
                Suit(4, Spades),
            ),
            // A fit found by Stayman, and slam when it is sure: 8 dummy
            // points, with the doubleton club, opposite 25.
            (
                &[NT(3), Pass, Suit(4, Clubs), Pass, Suit(4, Hearts), Pass],
                "S Q432 H K432 D 432 C Q2",
                Suit(6, Hearts),
            ),
            (
                &[NT(3), Pass, Suit(4, Clubs), Pass, Suit(4, Hearts), Pass],
                "S Q432 H K432 D K32 C Q2",
                Suit(6, Hearts),
            ),
        ] {
            assert_eq!(
                bid,
                system_bid(system, auction, hand),
                "{:?} {}",
                auction,
                hand
            );
        }
    }
}

#[test]
fn sayc_stayman_asks_and_shows_nothing() {
    use bridge_deck::Suit::*;
    use Bid::*;

    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        let convention = system.convention();
        for stayman in [
            &[NT(1), Pass, Suit(2, Clubs)][..],
            &[NT(2), Pass, Suit(3, Clubs)],
            &[NT(3), Pass, Suit(4, Clubs)],
        ] {
            // Partner learns nothing from the question.
            assert_eq!(
                convention.refine(stayman).map(|c| c.bounds()),
                Some((HandValuation::MIN, HandValuation::MAX)),
                "{system:?} {stayman:?}"
            );
            // The robot asks only with a hand like those its entries give.
            assert_ne!(
                system_bid(system, &stayman[..2], "S 432 H 432 D AKQ2 C AQ2"),
                stayman[2],
                "{system:?} {stayman:?}"
            );
        }
    }
}

#[test]
fn sayc_jump_shifts_and_explores_in_a_game_force() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let jump = [Suit(1, Hearts), Pass, Suit(3, Clubs), Pass];
    let then = |rebid: Bid| [Suit(1, Hearts), Pass, Suit(3, Clubs), Pass, rebid, Pass];
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        for (auction, hand, bid) in [
            // A jump shift takes 18 points and a five card suit, the longest,
            // without four card support for a major, which bids Jacoby 2NT.
            (
                &[Suit(1, Hearts), Pass][..],
                "S A2 H 32 D K32 C AKQJ32",
                Suit(3, Clubs),
            ),
            (
                &[Suit(1, Spades), Pass],
                "S A2 H AKQ32 D K32 C K32",
                Suit(3, Hearts),
            ),
            (
                &[Suit(1, Clubs), Pass],
                "S AKJ32 H A2 D K32 C K32",
                Suit(2, Spades),
            ),
            (&[Suit(1, Spades), Pass], "S KQ32 H AKQ32 D K2 C 32", NT(2)),
            // Opener explores with the cheapest true bid: a sixth heart, a
            // new suit, or a raise past 3NT, since a slam is possible
            // opposite 18 and two more.  With none of them, 3NT.
            (&jump, "S K2 H AQJ1032 D A32 C 32", Suit(3, Hearts)),
            (&jump, "S 32 H AKJ32 D KQ32 C 32", Suit(3, Diamonds)),
            (&jump, "S KJ32 H AQ1032 D A2 C 32", Suit(3, Spades)),
            (&jump, "S K32 H AQ1032 D A2 C 432", Suit(4, Clubs)),
            (&jump, "S KQ3 H AQ1032 D QJ2 C 32", NT(3)),
            // Responder then places the game, or a slam when it is sure.
            (
                &then(Suit(3, Hearts)),
                "S A2 H 32 D K32 C AKQJ32",
                Suit(4, Hearts),
            ),
            // With a slam sure and hearts not agreed, the slam: the
            // judgement asks only in a suit that both have bid.
            (&then(Suit(3, Hearts)), "S A2 H K32 D A2 C AKJ432", Suit(6, Hearts)),
            (&then(Suit(3, Spades)), "S A2 H 32 D K32 C AKQJ32", NT(3)),
            // Over the raise, the judgement asks for key cards with three
            // of them, where the booklet places the game.
            (
                &then(Suit(4, Clubs)),
                "S A2 H 32 D K32 C AKQJ32",
                NT(4),
            ),
            (&then(Suit(4, Clubs)), "S A2 H K32 D A2 C AKJ432", NT(4)),
            (&then(NT(3)), "S A2 H 32 D K32 C AKQJ32", Pass),
        ] {
            assert_eq!(
                bid,
                system_bid(system, auction, hand),
                "{system:?} {auction:?} {hand}"
            );
        }
        // Skipping a cheaper bid denies it: 3S denies six hearts and four
        // diamonds, and the raise to 4C denies all three.
        let convention = system.convention();
        let max = |rebid| convention.refine(&then(rebid)[..5]).unwrap().bounds().1;
        let three_spades = max(Suit(3, Spades));
        assert_eq!(
            (3, 5),
            (three_spades.length[Diamonds], three_spades.length[Hearts])
        );
        let four_clubs = max(Suit(4, Clubs));
        assert_eq!(
            (3, 5, 3),
            (
                four_clubs.length[Diamonds],
                four_clubs.length[Hearts],
                four_clubs.length[Spades]
            )
        );
    }
}

#[test]
fn sayc_game_force_explores_before_an_unsupported_game() {
    use bridge_deck::Suit::*;
    use Bid::*;

    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        for (auction, hand, bid) in [
            // Six hearts opposite a void would be game in hearts with no fit
            // known (it used to be bid, and the auction ended there), so the
            // hand explores with its cheapest true bid instead.
            (
                &[Suit(2, Clubs), Pass, Suit(3, Clubs), Pass][..],
                "S A3 H AKQ975 D AK10 C 97",
                Suit(3, Hearts),
            ),
            (
                &[
                    Pass,
                    Suit(2, Clubs),
                    Pass,
                    Suit(2, Diamonds),
                    Pass,
                    Suit(3, Clubs),
                    Pass,
                ],
                "S 1073 H QJ8642 D 932 C Q",
                Suit(3, Hearts),
            ),
            // A hand that suits neither the waiting nor the positive response
            // to 2C has no bid that explores.  It used to jump to 4S; the game
            // with no fit, in a suit it has not shown, is a last resort, and
            // 3NT, which also fits, comes before it.
            (
                &[Pass, Suit(2, Clubs), Pass],
                "S AK9865 H 73 D 865 C 42",
                NT(3),
            ),
            // A hand that has shown its suit, here with a jump shift, may
            // insist on it when nothing explores, rather than bid 3NT.
            (
                &[
                    Suit(1, Spades),
                    Pass,
                    Suit(3, Hearts),
                    Pass,
                    Suit(3, Spades),
                    Pass,
                ],
                "S 2 H AKJ763 D 95 C AK97",
                Suit(4, Hearts),
            ),
        ] {
            assert_eq!(
                bid,
                system_bid(system, auction, hand),
                "{system:?} {auction:?} {hand}"
            );
        }
    }
}

#[test]
fn sayc_invites_a_notrump_slam_only_with_4nt() {
    use bridge_deck::Suit::*;
    use Bid::*;

    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        // Over 1NT the quantitative 4NT invites a slam.
        assert_eq!(
            NT(4),
            system_bid(system, &[NT(1), Pass], "S KQ2 H KQ4 D AJ32 C Q32"),
            "{system:?}"
        );
        // After exploring went past 3NT and 4NT is taken, 5NT was bid as an
        // invitation to 6NT that partner then passed, needing eleven tricks
        // for 3NT's score.  Nothing in notrump above 4NT is bid now.
        let auction = [
            Pass,
            Pass,
            Suit(2, Clubs),
            Pass,
            NT(2),
            Pass,
            Suit(3, Clubs),
            Pass,
            Suit(3, Diamonds),
            Pass,
            Suit(3, Spades),
            Pass,
            Suit(4, Clubs),
            Pass,
            Suit(5, Clubs),
            Pass,
        ];
        assert_eq!(
            Pass,
            system_bid(system, &auction, "S K8 H K73 D QJ85 C 7543"),
            "{system:?}"
        );
    }
}

#[test]
fn sayc_asks_for_aces_and_kings_as_the_booklet_says() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let jump = [
        Suit(1, Hearts),
        Pass,
        Suit(3, Clubs),
        Pass,
        Suit(3, Hearts),
        Pass,
    ];
    let after = |calls: &[Bid]| {
        let mut bids = jump.to_vec();
        for &call in calls {
            bids.push(call);
            bids.push(Pass);
        }
        bids
    };
    let gerber = |calls: &[Bid]| {
        let mut bids = vec![NT(1), Pass, Suit(4, Clubs), Pass];
        for &call in calls {
            bids.push(call);
            bids.push(Pass);
        }
        bids
    };
    // Hearts agreed after 1C-1H-4H, and a hand without an ace, or with one.
    let no_ace = |calls: &[Bid]| {
        let mut bids = vec![
            Suit(1, Clubs),
            Pass,
            Suit(1, Hearts),
            Pass,
            Suit(4, Hearts),
            Pass,
        ];
        for &call in calls {
            bids.push(call);
            bids.push(Pass);
        }
        bids
    };
    let no_ace_hand = "S Q6 H KQJ1086 D KJ9 C 96";
    let one_ace_hand = "S A6 H KQJ1086 D KJ9 C 96";
    // Three aces, and two.
    let asker = "S A2 H K32 D A2 C AKJ432";
    let short = "S 2 H KQ2 D AQ2 C AKJ432";
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        for (auction, hand, bid) in [
            // Blackwood, answered in steps.
            (jump.to_vec(), asker, NT(4)),
            (jump.to_vec(), short, NT(4)),
            (after(&[NT(4)]), "S K2 H KQJ1032 D KQ2 C K2", Suit(5, Clubs)),
            (
                after(&[NT(4)]),
                "S K2 H AQJ1032 D K32 C K2",
                Suit(5, Diamonds),
            ),
            (
                after(&[NT(4)]),
                "S A2 H AQJ1032 D K32 C K2",
                Suit(5, Hearts),
            ),
            // Two aces missing sign off, one missing bids the slam, and the
            // one who answered passes.
            (after(&[NT(4), Suit(5, Clubs)]), short, Suit(5, Hearts)),
            (after(&[NT(4), Suit(5, Clubs)]), asker, Suit(6, Hearts)),
            (
                after(&[NT(4), Suit(5, Diamonds), Suit(6, Hearts)]),
                "S K2 H AQJ1032 D K32 C K2",
                Pass,
            ),
            // Before a slam in a suit a hand asks whether or not it has an
            // ace (it used to bid the slam on its points).  Without one it
            // reads the first step as all four aces, and bids the slam;
            // with one or two aces missing it signs off, and with three it
            // bids the slam.
            (no_ace(&[]), no_ace_hand, NT(4)),
            (
                no_ace(&[NT(4), Suit(5, Clubs)]),
                no_ace_hand,
                Suit(6, Hearts),
            ),
            (
                no_ace(&[NT(4), Suit(5, Diamonds)]),
                no_ace_hand,
                Suit(5, Hearts),
            ),
            (no_ace(&[NT(4), Suit(5, Hearts)]), no_ace_hand, Pass),
            (
                no_ace(&[NT(4), Suit(5, Spades)]),
                no_ace_hand,
                Suit(6, Hearts),
            ),
            // With one ace the same first step means none, so the hand
            // signs off.
            (
                no_ace(&[NT(4), Suit(5, Clubs)]),
                one_ace_hand,
                Suit(5, Hearts),
            ),
            // Gerber over 1NT, before a slam in a suit or in notrump.
            (
                vec![NT(1), Pass],
                "S A3 H K4 D AQ2 C AKQJ32",
                Suit(4, Clubs),
            ),
            (gerber(&[]), "S KQ2 H AQJ103 D K32 C 32", Suit(4, Hearts)),
            (
                gerber(&[Suit(4, Diamonds)]),
                "S KQ3 H KQ4 D KQ2 C AKJ2",
                NT(4),
            ),
            // With every ace, and the points for a grand slam, 5C asks for
            // kings, and the grand slam needs them all.
            (gerber(&[NT(4)]), "S K3 H K4 D KQ2 C AKQJ32", Suit(5, Clubs)),
            (
                gerber(&[NT(4), Suit(5, Clubs), Suit(5, Diamonds)]),
                "S K3 H K4 D KQ2 C AKQJ32",
                Suit(7, Clubs),
            ),
        ] {
            assert_eq!(
                bid,
                rules_asking_bid(system, &auction, hand),
                "{system:?} {auction:?} {hand}"
            );
        }
    }
}

/// A double of the ask turns the other conventions off, but not the answers
/// to Blackwood and Gerber.
#[test]
fn sayc_answers_a_doubled_ask_for_aces() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let blackwood = [
        Suit(1, Hearts),
        Pass,
        Suit(3, Clubs),
        Pass,
        Suit(3, Hearts),
        Pass,
        NT(4),
        Double,
    ];
    let gerber = [NT(1), Pass, Suit(4, Clubs), Double];
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        for (auction, hand, bid) in [
            (
                &blackwood[..],
                "S K2 H AQJ1032 D K32 C K2",
                Suit(5, Diamonds),
            ),
            (&gerber[..], "S KQ2 H AQJ103 D K32 C 32", Suit(4, Hearts)),
        ] {
            assert_eq!(
                bid,
                rules_asking_bid(system, auction, hand),
                "{system:?} {auction:?} {hand}"
            );
        }
    }
}

#[test]
fn sayc_answers_a_takeout_double_as_the_booklet_says() {
    use bridge_deck::Suit::*;
    use Bid::*;
    let sayc = |bids: &[Bid], hand| system_bid(BiddingSystem::Sayc, bids, hand);
    let name = |bids: &[Bid]| {
        Convention::sayc()
            .refine(bids)
            .map(|m| m.name().into_string())
    };

    // 1D (X), with the booklet's answers.
    let doubled = [Suit(1, Diamonds), Double];
    assert_eq!(Suit(1, Hearts), sayc(&doubled, "S 32 H KQ94 D 32 C K8432"));
    assert_eq!(Suit(2, Clubs), sayc(&doubled, "S 32 H 432 D 32 C KQJ1043"));
    assert_eq!(NT(2), sayc(&doubled, "S A32 H K2 D QJ54 C 5432"));
    assert_eq!(
        Suit(3, Diamonds),
        sayc(&doubled, "S 32 H 432 D QJ543 C 432")
    );
    assert_eq!(Redouble, sayc(&doubled, "S A32 H K32 D 32 C KJ432"));
    assert_eq!(Suit(2, Hearts), sayc(&doubled, "S 32 H KQJ943 D 32 C 432"));
    // After the redouble opener defends, and doubles an escape with four
    // of their trumps.
    let redoubled = [Suit(1, Diamonds), Double, Redouble, Pass];
    assert_eq!(Pass, sayc(&redoubled, "S A2 H K32 D AQ932 C J32"));
    assert_eq!(
        Double,
        sayc(
            &[Suit(1, Diamonds), Double, Redouble, Suit(2, Clubs)],
            "S A2 H K32 D AQ32 C QJ32"
        )
    );

    // A double turns conventions off: Jacoby 2NT becomes a limit raise or
    // better, and Stayman is off over a doubled 2NT, though not 1NT.
    assert_eq!(
        Some(String::from("Limit raise or better")),
        name(&[Suit(1, Hearts), Double, NT(2)])
    );
    assert_eq!(
        Some(String::from("Jacoby 2NT")),
        name(&[Suit(1, Hearts), Pass, NT(2)])
    );
    assert_eq!(
        Some(String::from("Stayman")),
        name(&[NT(1), Double, Suit(2, Clubs)])
    );
    assert_ne!(
        Some(String::from("Stayman")),
        name(&[NT(2), Double, Suit(3, Clubs)])
    );
    // Over a doubled 2C, 2D is natural and positive, and a pass waits.
    assert_eq!(
        Pass,
        sayc(&[Suit(2, Clubs), Double], "S J32 H Q432 D 432 C 432")
    );
    assert_eq!(
        Suit(2, Diamonds),
        sayc(&[Suit(2, Clubs), Double], "S 2 H K32 D AQJ32 C 5432")
    );
}

/// After our side redoubles a takeout double, the opponents may not play
/// their escape undoubled: with four cards in their suit a hand doubles it
/// at once, and when it is about to be passed out any hand does, but only as
/// a last resort, so that a bid that fits better is still preferred.
#[test]
fn sayc_does_not_let_them_play_an_escape_undoubled_after_a_redouble() {
    use bridge_deck::Suit::*;
    use Bid::*;
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        let bid = |bids: &[Bid], hand| system_bid(system, bids, hand);
        // Responder redoubled and 2C is about to be passed out: with three
        // clubs and 10 points responder doubles it.
        assert_eq!(
            Double,
            bid(
                &[
                    Suit(1, Diamonds),
                    Double,
                    Redouble,
                    Suit(2, Clubs),
                    Pass,
                    Pass
                ],
                "S AK32 H Q432 D 32 C J32"
            ),
            "{system:?}"
        );
        // Opener passed the redouble, and now 2C is about to be passed out:
        // opener doubles it with three clubs and a minimum.
        assert_eq!(
            Double,
            bid(
                &[
                    Suit(1, Diamonds),
                    Double,
                    Redouble,
                    Pass,
                    Pass,
                    Suit(2, Clubs),
                    Pass,
                    Pass
                ],
                "S Q32 H K2 D KJ932 C K32"
            ),
            "{system:?}"
        );
        // With 13 points, opposite the redouble's 10, opener has the game
        // that the judgement expects to make, 3NT, and bids it rather than
        // doubling.
        assert_eq!(
            NT(3),
            bid(
                &[
                    Suit(1, Diamonds),
                    Double,
                    Redouble,
                    Pass,
                    Pass,
                    Suit(2, Clubs),
                    Pass,
                    Pass
                ],
                "S Q32 H K2 D KJ932 C A32"
            ),
            "{system:?}"
        );
        // The double is a last resort, so a bid that fits better is chosen
        // instead.  Responder has the strength for game and three clubs, and
        // bids 3NT rather than doubling.
        assert_eq!(
            NT(3),
            bid(
                &[
                    Suit(1, Diamonds),
                    Double,
                    Redouble,
                    Suit(2, Clubs),
                    Pass,
                    Pass
                ],
                "S AKJ2 H KQ32 D 32 C Q32"
            ),
            "{system:?}"
        );
        // Opener has five good diamonds and 14 points, and with three clubs
        // too bids the game that the judgement expects to make, 3NT, rather
        // than double.
        assert_eq!(
            NT(3),
            bid(
                &[
                    Suit(1, Diamonds),
                    Double,
                    Redouble,
                    Pass,
                    Pass,
                    Suit(2, Clubs),
                    Pass,
                    Pass
                ],
                "S K32 H A2 D AQ932 C J32"
            ),
            "{system:?}"
        );
        // With four clubs opener doubles directly, before it is passed out.
        assert_eq!(
            Double,
            bid(
                &[Suit(1, Diamonds), Double, Redouble, Suit(2, Clubs)],
                "S A2 H K32 D AQ32 C QJ32"
            ),
            "{system:?}"
        );
    }
}

#[test]
fn sayc_blackwood_asks_only_when_it_can_stop() {
    use bridge_deck::Suit::*;
    use Bid::*;

    // Blackwood's answers are 5C, 5D, 5H and 5S, so an answer that leaves two
    // aces missing must not go past five of the suit.  Asking before a slam
    // in clubs takes two aces, in diamonds one, and in a major none.
    let after = |suit, calls: &[Bid]| {
        let mut bids = vec![
            Suit(1, Hearts),
            Pass,
            Suit(3, suit),
            Pass,
            Suit(4, suit),
            Pass,
        ];
        for &call in calls {
            bids.push(call);
            bids.push(Pass);
        }
        bids
    };
    let one_ace_clubs = "S KQ H K2 D KQ2 C AKJ432";
    let two_aces_clubs = "S A2 H K2 D KQ2 C AKJ432";
    let one_ace_diamonds = "S K2 H K2 D AKJ432 C KQ2";
    let no_ace_diamonds = "S KQ2 H K2 D KQJ432 C KQ";
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        for (auction, hand, bid) in [
            // Partner's 5D would leave a hand with one ace in clubs nothing to
            // sign off in, so it does not ask, and bids the game instead.
            (after(Clubs, &[]), one_ace_clubs, Suit(5, Clubs)),
            // With two aces only 5C leaves two missing (with 5D there are
            // three), and it passes that, since 5C is the sign-off.
            (after(Clubs, &[]), two_aces_clubs, NT(4)),
            (after(Clubs, &[NT(4), Suit(5, Clubs)]), two_aces_clubs, Pass),
            (
                after(Clubs, &[NT(4), Suit(5, Diamonds)]),
                two_aces_clubs,
                Suit(6, Clubs),
            ),
            // In diamonds one ace is enough, and no ace is not.
            (after(Diamonds, &[]), one_ace_diamonds, NT(4)),
            (
                after(Diamonds, &[NT(4), Suit(5, Clubs)]),
                one_ace_diamonds,
                Suit(5, Diamonds),
            ),
            (
                after(Diamonds, &[NT(4), Suit(5, Diamonds)]),
                one_ace_diamonds,
                Pass,
            ),
            (after(Diamonds, &[]), no_ace_diamonds, Suit(5, Diamonds)),
        ] {
            assert_eq!(
                bid,
                rules_asking_bid(system, &auction, hand),
                "{system:?} {auction:?} {hand}"
            );
        }
    }
}

#[test]
fn sayc_slam_asks_need_the_cards_to_ask_with() {
    use bridge_deck::Suit::*;
    use Bid::*;

    let gerber = [NT(1), Pass, Suit(4, Clubs), Pass];
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        for (auction, hand, bid) in [
            // In notrump a hand without an ace bids the small slam on its
            // points, and no grand slam without asking.
            (&[NT(1), Pass][..], "S KQJ H KQ5 D KQ10 C KQ32", NT(6)),
            (
                &[Suit(2, Clubs), Pass, Suit(2, Diamonds), Pass, NT(2), Pass],
                "S KQJ H KJ2 D KJ2 C KQJ10",
                NT(6),
            ),
            // With two aces missing, Gerber signs off in notrump.
            (
                &[NT(1), Pass, Suit(4, Clubs), Pass, Suit(4, Hearts), Pass],
                "S KQ2 H KQ3 D AQ2 C KQ32",
                NT(4),
            ),
            // The answer to Blackwood's 5NT counts kings.
            (
                &[
                    Suit(1, Hearts),
                    Pass,
                    Suit(3, Clubs),
                    Pass,
                    Suit(3, Hearts),
                    Pass,
                    NT(4),
                    Pass,
                    Suit(5, Clubs),
                    Pass,
                    NT(5),
                    Pass,
                ],
                "S K2 H AQJ103 D K32 C K32",
                Suit(6, Spades),
            ),
        ] {
            assert_eq!(
                bid,
                rules_asking_bid(system, auction, hand),
                "{system:?} {auction:?} {hand}"
            );
        }
        // An ask holds what it asks with, as far as partner can tell: for
        // kings a king and every ace that partner did not show, and for aces
        // none, since a hand without an ace asks before a slam in a suit.
        let convention = rules_asking_table(system);
        assert_eq!(0, convention.refine(&gerber[..3]).unwrap().bounds().0.aces);
        let kings = [
            Suit(1, Hearts),
            Pass,
            Suit(3, Clubs),
            Pass,
            Suit(3, Hearts),
            Pass,
            NT(4),
            Pass,
            Suit(5, Diamonds),
            Pass,
            NT(5),
        ];
        let (min, _) = convention.refine(&kings).unwrap().bounds();
        assert_eq!((3, 1), (min.aces, min.kings));
        // After the first step the asker may hold all four aces, or none,
        // when partner has all four.
        let mut first_step = kings.to_vec();
        first_step[8] = Suit(5, Clubs);
        let (min, _) = convention.refine(&first_step).unwrap().bounds();
        assert_eq!((0, 1), (min.aces, min.kings));
    }
}
