//! The contracts within reach, and how to bid toward them.
//!
//! The judgement says how often each game and slam would make, over
//! partner's hands dealt to fit what partner has shown, and whether it is
//! worth bidding: a game against passing, a small slam against the game in
//! its strain and a grand slam against the small slam, as it weighs them.
//! When a contract depends on partner, what matters is what our next bid
//! tells them: the judgement also says with which hands partner would bid
//! the contract after it.
use super::{versus, versus_passing, Bound, Candidate, Line, Measure, Shown, Strain};
use crate::ai::compete::{self, trump, ContractKind as Kind};
use crate::ai::explore::TRUMPS;
use crate::ai::{legal_bids, Convention};
use crate::Bid;
use bridge_deck::{HandValuation, Suit};
use wording::{and, Text};

/// How many contracts the advice lists, so that it fits on a screen.
const CONTRACTS: usize = 6;

/// A contract the partnership might reach, as the judgement weighs it.
struct Contract {
    bid: Bid,
    /// How often it makes, over partner's dealt hands.
    chance: f64,
    /// The IMPs it is expected to gain over passing.
    score: f64,
}

impl Convention {
    /// The contracts worth bidding toward after `history`, in words, each
    /// with its strain.  In each strain where the partnership is likely to
    /// have a fit, it takes the cheapest game, which is the one played
    /// (3NT, four of a major or five of a minor), and the slams.  It lists
    /// the highest of those that is worth bidding and the next one up, so
    /// no slam unless the game is worth bidding, and leaves out a contract
    /// that is not worth bidding unless partner might bid it after the bid
    /// suggested.  `chosen` is the bid
    /// suggested and `candidates` are the bids the hand could make now.
    pub(super) fn contracts(
        &self,
        history: &[Bid],
        hand: &super::super::Hand,
        partner: &Shown,
        chosen: Option<Bid>,
        candidates: &[Candidate],
    ) -> Vec<(Strain, Line)> {
        // The games and slams, without 4NT and 5NT, which are not played
        // for game and may be asks.
        let calls: Vec<Bid> = legal_bids(history)
            .into_iter()
            .filter(|&b| b.is_contract() && Kind::of(b) >= Kind::Game && !matches!(b, Bid::NT(4 | 5)))
            .collect();
        let Some(situation) = compete::Situation::new(self, history, calls) else {
            return Vec::new();
        };
        let contracts: Vec<Contract> = situation
            .weigh(hand)
            .into_iter()
            .filter(|w| w.call != Bid::Pass && w.call == w.contract)
            .map(|w| Contract { bid: w.call, chance: w.chance, score: w.score })
            .collect();

        let mut worth: Vec<(&Contract, Option<&Contract>)> = Vec::new();
        for strain in Strain::all() {
            // Cheapest first, one of each kind: the cheapest game.
            let mut kinds: Vec<&Contract> = Vec::new();
            for c in contracts.iter().filter(|c| strain_of(c.bid) == strain && likely_fit(c.bid, hand, partner)) {
                if kinds.last().is_none_or(|k| Kind::of(k.bid) != Kind::of(c.bid)) {
                    kinds.push(c);
                }
            }
            // Each is weighed against the one below it, the game against
            // passing.
            let below = |i: usize| i.checked_sub(1).map(|j| kinds[j]);
            let beats = |i: usize| kinds[i].score > below(i).map_or(0.0, |b| b.score);
            let best = (0..kinds.len()).rev().find(|&i| beats(i));
            worth.extend(
                (best.unwrap_or(0)..kinds.len())
                    .take(2)
                    .filter(|&i| best.is_some() || Kind::of(kinds[i].bid) <= Kind::Game)
                    .map(|i| (kinds[i], below(i))),
            );
        }
        worth
            .into_iter()
            .filter_map(|(c, below)| {
                let compared = match below {
                    Some(b) => versus(c.score - b.score, Text::from(b.bid)),
                    None => versus_passing(c.score),
                };
                let route = self.route(history, c.bid, chosen, candidates);
                // A contract that is not worth bidding, and that partner
                // would not bid after the bid suggested, is out of reach.
                if c.score <= below.map_or(0.0, |b| b.score) && route.is_empty() {
                    return None;
                }
                let text = Text::from(Kind::of(c.bid).name())
                    + format!(": makes about {:.0}%,", 100.0 * c.chance)
                    + compared
                    + "."
                    + route;
                Some((strain_of(c.bid), Line { bid: c.bid, text }))
            })
            .take(CONTRACTS)
            .collect()
    }

    /// How to bid toward `contract`: now, if a bid of it fits the hand, or
    /// else after `chosen`, the bid suggested, if partner's bid of it then
    /// is the judgement's, with what partner bids it with.
    fn route(&self, history: &[Bid], contract: Bid, chosen: Option<Bid>, candidates: &[Candidate]) -> Text {
        if candidates.iter().any(|c| c.fits() && c.bid == contract) {
            return Text::from("You can bid it now.");
        }
        let Some(bid) = chosen.filter(|&b| b != Bid::Pass && b < contract) else {
            return Text::new();
        };
        let mut bids = history.to_vec();
        bids.extend([bid, Bid::Pass, contract]);
        let meaning = self.refine(&bids).filter(|m| matches!(m, Convention::Judging { .. }));
        let shown = meaning.and_then(|m| {
            let (min, max) = m.probable();
            (min.hcp <= max.hcp).then(|| Bound::at_least(Measure::Hcp, min.hcp)).flatten()
        });
        match shown {
            Some(bound) => Text::from("After") + bid + ", partner bids it with" + bound.text() + ".",
            None => Text::new(),
        }
    }
}

/// What the hand and partner have between them, as far as anyone knows.
pub(super) fn together(hand: &HandValuation, partner: &Shown) -> Option<Text> {
    let points = Measure::Hcp;
    let (lo, hi) = partner.range(points);
    let mut has: Vec<Bound> = Bound::new(points, hand.hcp + lo, hand.hcp.saturating_add(hi))
        .into_iter()
        .collect();
    for &suit in Suit::ALL.iter().rev() {
        let cards = hand.length[suit] + partner.min.length[suit];
        if cards >= 8 {
            has.extend(Bound::at_least(Measure::Length(suit), cards));
        }
    }
    if has.is_empty() {
        None
    } else {
        Some(Text::from("Together you have") + and(has.into_iter().map(Bound::text)) + ".")
    }
}

/// The strain of a contract.
fn strain_of(contract: Bid) -> Strain {
    trump(contract).map_or(Strain::Notrump, Strain::Suit)
}

/// Is the partnership likely to have the trumps `contract` needs?  Partner
/// is expected to have what they have shown in a suit, or an even share of
/// their other cards in a suit they have said nothing about.
fn likely_fit(contract: Bid, hand: &HandValuation, partner: &Shown) -> bool {
    let Some(suit) = trump(contract) else {
        return true;
    };
    let shown = partner.min.length;
    let silent = Suit::ALL.iter().filter(|&&s| shown[s] == 0).count() as u8;
    let expected = if shown[suit] > 0 {
        shown[suit]
    } else {
        13u8.saturating_sub(shown.sum()) / silent
    };
    hand.length[suit] + expected >= TRUMPS
}

#[test]
fn likely_fit_copes_with_lengths_that_add_up_to_more_than_a_hand() {
    // Partner has shown 5+ spades, 5+ hearts and 4+ clubs, which is more
    // cards than a hand holds, and nothing in diamonds.
    let mut min = HandValuation::MIN;
    min.length[Suit::Spades] = 5;
    min.length[Suit::Hearts] = 5;
    min.length[Suit::Clubs] = 4;
    let partner = Shown {
        bids: Vec::new(),
        min,
        max: HandValuation::MAX,
    };
    let contract = Bid::Suit(3, Suit::Diamonds);
    // Partner has no spare cards to expect in diamonds, so a hand with two of
    // them is not enough.
    assert!(!likely_fit(contract, &HandValuation::MIN, &partner));
    let mut hand = HandValuation::MIN;
    hand.length[Suit::Diamonds] = 8;
    assert!(likely_fit(contract, &hand, &partner));
}
