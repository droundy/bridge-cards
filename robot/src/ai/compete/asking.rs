//! Asking for aces or key cards before a slam: the schemes that partner
//! answers by, the answers, and the suit that an ask counts key cards in.
//!
//! An ask is 4NT, and its answers are the four calls above it, each a step
//! that shows a count of the scheme's cards (and for key cards, in two
//! steps, whether partner holds the queen of trumps). A step shows more
//! than one count, which the asker's own cards tell apart: a hand that
//! holds an ace knows partner cannot hold all four.

use super::super::{Explanation, Fit};
use crate::Bid;
use bridge_deck::{HandValuation, Suit};
use wording::{and, or, Text};

/// How partner answers an ask for aces or key cards.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Scheme {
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

    /// The name of the ask in this scheme.
    pub(crate) fn name(self) -> &'static str {
        match self {
            Scheme::Aces => "Blackwood",
            Scheme::KeyCards1430 => "Key-card Blackwood 1430",
            Scheme::KeyCards0314 => "Key-card Blackwood 0314",
        }
    }

    /// What answering with `step` shows, in words, with `trumps` agreed.
    pub(crate) fn describe(self, step: usize, trumps: Suit) -> String {
        let counts: Vec<String> = self.shown(step).iter().filter(|&&(n, _)| n <= self.cards()).map(|(n, _)| n.to_string()).collect();
        let what = match self {
            Scheme::Aces => "aces".to_string(),
            _ => format!("key cards (the aces and the king of {})", trumps.name()),
        };
        let queen = match self.shown(step)[0].1 {
            Some(true) => format!(", with the queen of {}", trumps.name()),
            Some(false) => format!(", without the queen of {}", trumps.name()),
            None => String::new(),
        };
        format!("Answers partner's ask: {} {what}{queen}.", counts.join(" or "))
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
}

/// What a table whose judgement asks by `scheme` says of the ask, its
/// answers and the placement after them, worded from the scheme itself.
pub(crate) fn explanation(scheme: Scheme) -> Explanation {
    let what = match scheme {
        Scheme::Aces => "aces",
        Scheme::KeyCards1430 | Scheme::KeyCards0314 => "key cards, the four aces and the king of the agreed suit,",
    };
    let steps = answers().into_iter().enumerate().map(|(step, answer)| {
        let shown = scheme.shown(step);
        let counts = or(shown.iter().filter(|&&(n, _)| n <= scheme.cards()).map(|(n, _)| n.to_string()));
        let queen = match shown[0].1 {
            Some(true) => "with the queen of trumps",
            Some(false) => "without the queen of trumps",
            None => "",
        };
        Text::from(answer) + counts + queen
    });
    Explanation::new(
        "Asking for aces or key cards",
        [
            Text::from(format!(
                "When your side has agreed a suit by both bidding it, or by Jacoby 2NT followed by a cue bid, \
                 4NT asks partner how many {what} \
                 they hold, by {}. It is the judgement's: the hand asks when it expects asking, and \
                 then placing the contract, to gain more IMPs than any other call it weighs, against the \
                 hands that it deals partner. It does not ask in response to partner's judged bid.",
                scheme.name(),
            )),
            Text::from("Partner answers in steps:")
                + and(steps)
                + format!(". Where a step may mean either of two counts, the asker's own {} tell which.", scheme_cards(scheme)),
            Text::from(
                "The asker then places the contract against the hands it dealt partner that give that \
                 answer: in five of the agreed suit, if the answer is no higher (passing an answer that \
                 is that bid), or in six or seven of the suit or of notrump, whichever gains most. \
                 Partner passes it. A double of the ask or of the answer changes nothing: partner \
                 still answers, and the asker still places the contract.",
            ),
        ],
    )
}

/// What the ask of `scheme` counts, in words.
pub(crate) fn scheme_cards(scheme: Scheme) -> &'static str {
    match scheme {
        Scheme::Aces => "aces",
        Scheme::KeyCards1430 | Scheme::KeyCards0314 => "key cards",
    }
}

/// The ask for aces or key cards.
pub(crate) const ASK: Bid = Bid::NT(4);

/// The answers to the ask, by step: the four calls above it.
pub(crate) fn answers() -> [Bid; 4] {
    std::array::from_fn(|step| Bid::from_index(ASK.index() + 1 + step))
}

/// Five of the agreed suit `trumps`, in which the asker stops short of a
/// slam if the answer is below it.
pub(crate) fn sign_off(trumps: Suit) -> Bid {
    Bid::Suit(5, trumps)
}

/// Whether the asker may place the contract in `call` after partner's
/// answer `step`, with `trumps` agreed: in five of the suit if the answer
/// is not above it (which it is when it is that bid, by passing), or in a
/// small or grand slam in the suit or in notrump.
pub(crate) fn continues(step: usize, trumps: Suit, call: Bid) -> bool {
    let answer = answers()[step];
    match call {
        Bid::Suit(5, suit) => suit == trumps && call >= answer,
        Bid::Suit(6 | 7, suit) => suit == trumps,
        Bid::NT(6 | 7) => true,
        _ => false,
    }
}

/// The suit that an ask after `history` counts key cards in: the last suit
/// that the seat to call or partner has bid and the other has bid too.
/// `None` if our side has agreed no suit.  (Partner's last suit would be
/// asked in without support, as the judgement counts the table's forcing
/// bids as contracts, which undervalues exploring.)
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

    /// The booklet says what each table's judgement asks by, and the
    /// contract rules say Blackwood only where they still ask with it.
    #[test]
    fn the_booklet_says_how_each_table_asks() {
        use crate::ai::Convention;
        use display_as::{format_as, UTF8};
        let words = |table: &Convention| -> String {
            table.explanations().iter().flat_map(|e| std::iter::once(e.title.to_string()).chain(e.paragraphs.iter().map(|p| format_as!(UTF8, p).into_string()))).collect::<Vec<_>>().join("\n")
        };
        let (sayc, two_over_one, sheets, old) = (words(&Convention::sayc()), words(&Convention::two_over_one()), words(&Convention::sheets()), words(&Convention::sayc_with(None)));
        assert!(sayc.contains("by Blackwood.") && sayc.contains("5♣ 0 or 4"), "{sayc}");
        assert!(two_over_one.contains("by Key-card Blackwood 1430") && two_over_one.contains("5♥ 2 or 5 without the queen of trumps"), "{two_over_one}");
        assert!(sheets.contains("by Key-card Blackwood 1430"), "{sheets}");
        for (name, text) in [("sayc", &sayc), ("two_over_one", &two_over_one)] {
            assert!(!text.contains("Blackwood's answers go up to") && text.contains("is the judgement's to ask for first"), "{name}: {text}");
        }
        assert!(old.contains("Blackwood's answers go up to") && !old.contains("Asking for aces or key cards"), "{old}");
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

    /// A deal that the judgement of the Sheets table asks on: North has
    /// agreed spades with South and holds three key cards; South answers
    /// two with the queen, North bids the small slam (the grand makes only
    /// 12 tricks double dummy, one club or a ruff short), and South passes it.
    #[test]
    fn it_asks_answers_and_places() {
        use crate::ai::{Convention, Hand};
        let table = Convention::sheets();
        let south: Hand = "♠KQJ8♥AJ87♦64♣K82".parse::<Cards>().unwrap().into();
        let north: Hand = "♠A9532♥3♦AK5♣A1054".parse::<Cards>().unwrap().into();
        let mut bids = auction("1C P 1S P 1N P 3N P 4S P");
        for (hand, call) in [(&north, "4N"), (&south, "5S"), (&north, "6S"), (&south, "P")] {
            assert_eq!(table.bid_for(&bids, hand), parse_call(call).unwrap(), "after {bids:?}");
            bids.extend([parse_call(call).unwrap(), Bid::Pass]);
        }
        // In 2/1, whose sorted table splits the judgement's entry by bid and
        // whose contract rules take 5C for a game, partner still answers:
        // one key card, the ace of diamonds.
        let two_over_one = Convention::two_over_one();
        let partner: Hand = "♠Q95♥9♦AT6432♣KQ3".parse::<Cards>().unwrap().into();
        assert_eq!(two_over_one.bid_for(&auction("1S P 1N P 2H P 4S P 4N P"), &partner), Bid::Suit(5, Suit::Clubs));
        // Without the ask, the same table does not bid 4NT.
        let without = Convention::sheets_with(None);
        assert_ne!(without.bid_for(&auction("1C P 1S P 1N P 3N P 4S P"), &north), ASK);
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
        assert_eq!(agreed_suit(&auction("1H P 3C P 3H P")), None);
    }
}
