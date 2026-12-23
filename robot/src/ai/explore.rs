//! Exploring in a game force: while no eight-card fit is known, a player
//! whose side has forced to game, and has not reached it, makes the cheapest
//! natural bid that is true of the hand, so that a bid denies the cheaper
//! ones.  The bid raises partner's suit with the cards that make eight,
//! rebids a suit of one's own with one more card than shown, or bids a new
//! suit with four.  Only a raise goes past 3NT: it finds the fit below the
//! game, which partner has shown strength enough to bid a suit at the three
//! level for, so that the slam can be looked for.  With nothing to show, or
//! once a fit is known, the contract is placed by the rest of the table.
//!
//! The booklet leaves this to the players, and in principle it is the
//! judgement's to decide; but the judgement values every bid as the final
//! contract, so a bid that only learns something is worth nothing to it.
//! Until it can value that, exploring is an entry of the table.

use super::compete::{trump, ContractKind as Kind};
use super::{bids_string, earlier_auctions, legal_bids, Convention, Explanation, Forcing};
use crate::Bid;
use bridge_deck::{HandValuation, Suit};
use wording::Text;

/// The cards that a new suit shows.
const A_SUIT: u8 = 4;

/// The trumps a suit contract needs between the two hands.
pub(crate) const TRUMPS: u8 = 8;

/// What a bid that explores says about its suit.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Explore {
    /// Partner's suit, with the cards that make eight.
    Raise,
    /// A suit of one's own, with one more card than shown.
    Rebid,
    /// A suit neither has shown, with four cards.
    NewSuit,
}

/// What a bid that explores shows of its suit.
#[derive(Clone, Copy, Debug)]
pub struct Exploration {
    explore: Explore,
    suit: Suit,
    /// The cards in `suit` that the bid shows.
    length: u8,
}

impl Exploration {
    /// The exploration in words.
    pub(crate) fn text(&self) -> Text {
        Text::from("In a game force, the cheapest bid that is true explores, so this shows")
            + Text::from(format!("{}+", self.length))
            + self.suit
            + match self.explore {
                Explore::Raise => ", a fit with partner.",
                Explore::Rebid => ", one more than shown.",
                Explore::NewSuit => ".",
            }
            + "It denies the cheaper bids."
    }
}

/// Exploring in words, for the booklet.
pub(crate) fn explanation() -> Explanation {
    Explanation::new(
        "Exploring in a game force",
        [Text::from(format!(
            "When your side has forced to game and not reached it, and no fit of {TRUMPS} \
             trumps is known, the cheapest bid that is true explores: a raise of partner's \
             suit that makes {TRUMPS} trumps, a suit of your own one longer than you have \
             shown, or a new suit of {A_SUIT} cards, so that skipping a bid denies it. Only \
             a raise goes past 3NT, to look for a slam in the suit it finds. With nothing \
             to show, or once a fit is known, place the contract."
        ))],
    )
}

impl Convention {
    /// The least lengths that the player making the last of `bids` has
    /// shown before it, counting `skip` = 4, or that their partner has,
    /// counting `skip` = 2.
    fn lengths_shown(&self, bids: &[Bid], skip: usize) -> bridge_deck::PerSuit<u8> {
        let mut least = HandValuation::MIN;
        for earlier in earlier_auctions(bids, skip) {
            least = least.max(self.valuation(earlier).0);
        }
        least.length
    }

    /// What the last of `bids` shows, if it explores: a suit bid below
    /// game, and below 3NT unless it raises, the cheapest in its suit, in a
    /// game force that has not reached game, when no eight-card fit is
    /// known.
    pub(crate) fn explored_meaning(&self, bids: &[Bid]) -> Option<Convention> {
        let (&bid, history) = bids.split_last()?;
        let legal = legal_bids(history);
        // Only the cheapest part-score bid in a suit explores, which is
        // quicker to tell than the rest, so it comes first.
        let cheapest = |b: Bid| match b {
            Bid::Suit(_, suit) => legal.iter().find(|c| trump(**c) == Some(suit)) == Some(&b) && matches!(Kind::of(b), Kind::PartScore),
            _ => false,
        };
        if !cheapest(bid) || !self.game_forced_after(history) {
            return None;
        }
        let theirs = self.lengths_shown(bids, 2);
        let mine = self.lengths_shown(bids, 4);
        if Suit::ALL.iter().any(|&s| theirs[s] + mine[s] >= TRUMPS) {
            return None;
        }
        // What a bid would show, if it explores.
        let explores = |b: Bid| {
            let Bid::Suit(level, suit) = b else {
                return None;
            };
            if !cheapest(b) {
                return None;
            }
            let (shown, partners) = (mine[suit], theirs[suit]);
            let (explore, length) = if shown >= A_SUIT && shown >= partners {
                (Explore::Rebid, shown + 1)
            } else if partners >= 3 {
                (Explore::Raise, (TRUMPS - partners).max(shown))
            } else {
                (Explore::NewSuit, A_SUIT)
            };
            (length <= 13 && (level < 4 || explore == Explore::Raise)).then_some(Exploration { explore, suit, length })
        };
        let exploration = explores(bid)?;

        // The bid denies the cheaper bids that would explore.
        let (mut min, mut max) = (HandValuation::MIN, HandValuation::MAX);
        min.length[exploration.suit] = exploration.length;
        let mut auction = bids.to_vec();
        for &cheaper in legal.iter().take_while(|&&c| c != bid) {
            let Some(e) = explores(cheaper) else { continue };
            *auction.last_mut().unwrap() = cheaper;
            if !self.conventional(&auction) {
                max.length[e.suit] = max.length[e.suit].min(e.length - 1);
            }
        }
        if min.exceeds(max) {
            return None;
        }
        Some(Convention::Explored {
            the_name: match exploration.explore {
                Explore::Raise => "Raise",
                Explore::Rebid => "Rebid",
                Explore::NewSuit => "New suit",
            },
            min,
            max,
            exploration,
        })
    }
}

impl Convention {
    /// Does a table entry, rather than a default, describe the last of
    /// `bids`?
    pub(crate) fn conventional(&self, bids: &[Bid]) -> bool {
        let auction = bids_string(bids);
        self.candidates(bids, &auction).into_iter().any(|i| {
            matches!(
                &self.entries()[i],
                Convention::Simple { auctions, .. } | Convention::Rule { auctions, .. }
                    if auctions.matches(bids)
            )
        })
    }

    /// Whether our side has forced to game and has not reached it, for the
    /// seat to call after `history`.
    pub(crate) fn game_forced_after(&self, history: &[Bid]) -> bool {
        !ours(history).is_some_and(|c| Kind::of(c) >= Kind::Game)
            && earlier_auctions(history, 1)
                .chain(earlier_auctions(history, 3))
                .any(|earlier| self.check_forcing(earlier) == Forcing::GameForcing)
    }
}

/// The contract this side already plays after `history`, if it does.
fn ours(history: &[Bid]) -> Option<Bid> {
    history
        .iter()
        .rposition(|b| b.is_contract())
        .and_then(|i| (history.len() - i).is_multiple_of(2).then(|| history[i]))
}
