//! Asking for aces or key cards before a slam: the schemes that partner
//! answers by, the answers, and the suit that an ask counts key cards in.
//!
//! An ask is 4NT, and its answers are the four calls above it, each a step
//! that shows a count of the scheme's cards (and for key cards, in two
//! steps, whether partner holds the queen of trumps). A step shows more
//! than one count, which the asker's own cards tell apart: a hand that
//! holds an ace knows partner cannot hold all four.

use super::super::Fit;
use crate::Bid;
use bridge_deck::{HandValuation, Suit};

/// How partner answers an ask for aces or key cards.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum Scheme {
    /// Plain Blackwood: the four aces, in steps of none or four, one, two
    /// and three.
    Aces,
    /// Roman key-card Blackwood, 1430: the four aces and the king of
    /// trumps, in steps of one or four, none or three, and two without the
    /// queen of trumps or with it.
    KeyCards1430,
    /// Roman key-card Blackwood, 0314: as 1430, with the first two steps
    /// the other way round.
    KeyCards0314,
}

impl Scheme {
    /// How many cards the scheme counts: the four aces, or with the king of
    /// trumps five key cards.
    pub(crate) fn cards(self) -> u8 {
        match self {
            Scheme::Aces => 4,
            Scheme::KeyCards1430 | Scheme::KeyCards0314 => 5,
        }
    }

    /// The scheme's cards in `hand`, with `trumps` as trumps.
    pub(crate) fn held(self, hand: &HandValuation, trumps: Suit) -> u8 {
        match self {
            Scheme::Aces => hand.aces,
            Scheme::KeyCards1430 | Scheme::KeyCards0314 => hand.keycards[trumps],
        }
    }

    /// The step, from 0 to 3, with which `hand` answers, with `trumps` as
    /// trumps.  Key cards go by their count less threes: the steps for one
    /// or four and none or three, and for two (or all five) a step without
    /// the queen of trumps and one with it.
    pub(crate) fn step(self, hand: &HandValuation, trumps: Suit) -> usize {
        let held = self.held(hand, trumps);
        let queen = usize::from(hand.queen_in_suit[trumps] > 0);
        match (self, held % 3) {
            (Scheme::Aces, _) => usize::from(held % 4),
            (Scheme::KeyCards1430, 1) | (Scheme::KeyCards0314, 0) => 0,
            (Scheme::KeyCards1430, 0) | (Scheme::KeyCards0314, 1) => 1,
            _ => 2 + queen,
        }
    }

    /// What `step` shows: each count of the scheme's cards that it may
    /// mean, with whether partner holds the queen of trumps, where it says.
    pub(crate) fn shown(self, step: usize) -> Vec<(u8, Option<bool>)> {
        let counts = |of: &[u8], queen: Option<bool>| of.iter().map(|&n| (n, queen)).collect();
        match (self, step) {
            (Scheme::Aces, 0) => counts(&[0, 4], None),
            (Scheme::Aces, n) => counts(&[n as u8], None),
            (Scheme::KeyCards1430, 0) | (Scheme::KeyCards0314, 1) => counts(&[1, 4], None),
            (Scheme::KeyCards1430, 1) | (Scheme::KeyCards0314, 0) => counts(&[0, 3], None),
            (_, n) => counts(&[2, 5], Some(n == 3)),
        }
    }

    /// The hands that answer with `step`, with `trumps` as trumps, as fits
    /// for a table's entry: one for each count that it may mean.
    pub(crate) fn fits(self, step: usize, trumps: Suit) -> Vec<Fit> {
        self.shown(step)
            .into_iter()
            .filter(|&(n, _)| n <= self.cards())
            .map(|(n, queen)| {
                let (mut min, mut max) = (HandValuation::MIN, HandValuation::MAX);
                match self {
                    Scheme::Aces => (min.aces, max.aces) = (n, n),
                    Scheme::KeyCards1430 | Scheme::KeyCards0314 => (min.keycards[trumps], max.keycards[trumps]) = (n, n),
                }
                if let Some(queen) = queen {
                    (min.queen_in_suit[trumps], max.queen_in_suit[trumps]) = (u8::from(queen), u8::from(queen));
                }
                Fit::new(min, max)
            })
            .collect()
    }

    /// The count of the scheme's cards that partner's answer `step` shows,
    /// to the seat that holds `mine`, with `trumps` as trumps: of the counts
    /// that it may mean, the one that, with the seat's own, makes no more
    /// than the scheme has.  `None` if more than one does, as when a hand
    /// with no ace hears "none or four" (all four, if our side has the
    /// strength for a slam, but the asker must judge that).
    pub(crate) fn partner_holds(self, step: usize, mine: &HandValuation, trumps: Suit) -> Option<u8> {
        let held = self.held(mine, trumps);
        let mut possible = self.shown(step).into_iter().map(|(n, _)| n).filter(|&n| n + held <= self.cards());
        let first = possible.next()?;
        possible.next().is_none().then_some(first)
    }
}

/// The ask for aces or key cards.
pub(crate) const ASK: Bid = Bid::NT(4);

/// The answers to the ask, by step: the four calls above it.
pub(crate) fn answers() -> [Bid; 4] {
    std::array::from_fn(|step| Bid::from_index(ASK.index() + 1 + step))
}

/// The suit that an ask after `history` counts key cards in: the last suit
/// that the seat to call or partner has bid and the other has bid too.
/// `None` if our side has agreed no suit.
pub(crate) fn agreed_suit(history: &[Bid]) -> Option<Suit> {
    let n = history.len();
    // Our side's calls, the latest first, each with whether it is the
    // seat's own (four calls back) or partner's (two calls back).
    let ours: Vec<(bool, Suit)> = (0..n)
        .rev()
        .filter(|i| (n - i).is_multiple_of(2))
        .filter_map(|i| match history[i] {
            Bid::Suit(_, suit) => Some(((n - i).is_multiple_of(4), suit)),
            _ => None,
        })
        .collect();
    ours.iter().find(|&&(mine, suit)| ours.iter().any(|&(other, s)| other != mine && s == suit)).map(|&(_, suit)| suit)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ai::datagen::parse_call;
    use bridge_deck::Cards;

    fn hand(cards: &str) -> HandValuation {
        cards.parse::<Cards>().unwrap().values()
    }

    fn auction(calls: &str) -> Vec<Bid> {
        calls.split_whitespace().map(|c| parse_call(c).unwrap()).collect()
    }

    #[test]
    fn steps_of_each_scheme() {
        // Two key cards in spades without the queen: the ace of clubs and
        // the king of spades.
        let two = hand("♠K432♥5432♦32♣A32");
        assert_eq!(Scheme::KeyCards1430.step(&two, Suit::Spades), 2);
        assert_eq!(Scheme::KeyCards0314.step(&two, Suit::Spades), 2);
        assert_eq!(Scheme::Aces.step(&two, Suit::Spades), 1);
        // With the queen of trumps too.
        let with_queen = hand("♠KQ43♥5432♦32♣A32");
        assert_eq!(Scheme::KeyCards1430.step(&with_queen, Suit::Spades), 3);
        // Hearts as trumps: the king of spades is no key card.
        assert_eq!(Scheme::KeyCards1430.step(&two, Suit::Hearts), 0);
        assert_eq!(Scheme::KeyCards0314.step(&two, Suit::Hearts), 1);
        // All four aces answer as none.
        let four = hand("♠A432♥A432♦A2♣A32");
        assert_eq!(Scheme::Aces.step(&four, Suit::Spades), 0);
        assert_eq!(Scheme::KeyCards1430.step(&four, Suit::Clubs), 0);
        // Four aces and the king of trumps are all five key cards, which
        // answer as two.
        let five = hand("♠AK32♥A432♦A2♣A32");
        assert_eq!(Scheme::KeyCards1430.step(&five, Suit::Spades), 2);
    }

    #[test]
    fn every_hand_fits_its_own_step() {
        for cards in ["♠K432♥5432♦32♣A32", "♠KQ43♥5432♦32♣A32", "♠A432♥A432♦A2♣A32", "♠AKQ4♥AK32♦A2♣A32", "♠5432♥5432♦32♣432"] {
            let v = hand(cards);
            for scheme in [Scheme::Aces, Scheme::KeyCards1430, Scheme::KeyCards0314] {
                for trumps in Suit::ALL {
                    let step = scheme.step(&v, trumps);
                    assert!(scheme.fits(step, trumps).iter().any(|f| f.holds(&v)), "{cards} {scheme:?} {trumps:?} step {step}");
                    for other in (0..4).filter(|&s| s != step) {
                        assert!(!scheme.fits(other, trumps).iter().any(|f| f.holds(&v)), "{cards} {scheme:?} {trumps:?} fits step {other} too");
                    }
                }
            }
        }
    }

    #[test]
    fn the_asker_tells_the_counts_apart() {
        let one_ace = hand("♠A432♥5432♦32♣432");
        let two = hand("♠K432♥5432♦32♣A32");
        let none = hand("♠5432♥5432♦32♣432");
        // 1430's first step is one or four key cards: one, to a hand with
        // two, as five is all there are; either, to a hand with one.
        assert_eq!(Scheme::KeyCards1430.partner_holds(0, &two, Suit::Spades), Some(1));
        assert_eq!(Scheme::KeyCards1430.partner_holds(0, &one_ace, Suit::Spades), None);
        assert_eq!(Scheme::KeyCards1430.partner_holds(0, &none, Suit::Spades), None);
        // "None or four" aces, to a hand with an ace, is none.
        assert_eq!(Scheme::Aces.partner_holds(0, &one_ace, Suit::Spades), Some(0));
    }

    #[test]
    fn the_agreed_suit() {
        // The seat opened 1H and partner raised: hearts.
        assert_eq!(agreed_suit(&auction("1H P 3H P")), Some(Suit::Hearts));
        // The seat opened 1S, partner bid 2C and then raised spades.
        assert_eq!(agreed_suit(&auction("1S P 2C P 2D P 3S P")), Some(Suit::Spades));
        // The last suit both have bid.
        assert_eq!(agreed_suit(&auction("1S P 2H P 3H P 4S P")), Some(Suit::Spades));
        // Nothing agreed, and the opponents' suits count for nothing.
        assert_eq!(agreed_suit(&auction("1S 2H 3C 3H")), None);
    }
}
