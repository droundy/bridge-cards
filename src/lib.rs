#![deny(missing_docs)]
//! This crate defines a type [`Card`] for an individual card ([`Card`]) and
//! another type [`Cards`] for a deck or hand of cards.

use rand::Rng;
use serde::{Deserialize, Serialize};

/// A single card
#[derive(Copy, Clone, PartialEq, Eq, Serialize, Deserialize, Hash, PartialOrd, Ord)]
#[serde(try_from = "UncheckedCard")]
pub struct Card {
    offset: u8,
}

/// A card as it is read, before it is checked to be one of the 52.
#[derive(Deserialize)]
struct UncheckedCard {
    offset: u8,
}

impl TryFrom<UncheckedCard> for Card {
    type Error = String;

    fn try_from(card: UncheckedCard) -> Result<Self, Self::Error> {
        // A card has a rank from 2 to 14 in one of the four suits.  An offset
        // of 64 or more would shift past the end of a `Cards` bitset, so it
        // must be refused rather than tested as some other card.
        if card.offset < 64 && (2..=14).contains(&(card.offset % 16)) {
            Ok(Card {
                offset: card.offset,
            })
        } else {
            Err(format!("{} is not a card", card.offset))
        }
    }
}

impl std::fmt::Debug for Card {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let rank = self.rank();
        match rank {
            11 => write!(f, "J{:?}", self.suit()),
            12 => write!(f, "Q{:?}", self.suit()),
            13 => write!(f, "K{:?}", self.suit()),
            14 => write!(f, "A{:?}", self.suit()),
            _ => write!(f, "{}{:?}", rank, self.suit()),
        }
    }
}
impl std::fmt::Debug for Suit {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Suit::Clubs => write!(f, "C"),
            Suit::Diamonds => write!(f, "D"),
            Suit::Hearts => write!(f, "H"),
            Suit::Spades => write!(f, "S"),
        }
    }
}

#[test]
fn debug() {
    assert_eq!(&format!("{:?}", Card::new(Suit::Hearts, 4)), "4H");
    assert_eq!(&format!("{:?}", Card::SA), "AS");
}

/// This module defines card constants
impl Card {
    /// Create a new card with given rank and suit.
    pub const fn new(suit: Suit, rank: u8) -> Card {
        // debug_assert!(rank < 15);
        // debug_assert!(rank > 1);
        Card {
            offset: rank + 16 * suit as u8,
        }
    }
    /// What is the Suit?
    pub const fn suit(self) -> Suit {
        match self.offset >> 4 {
            0 => Suit::Clubs,
            1 => Suit::Diamonds,
            2 => Suit::Hearts,
            _ => Suit::Spades,
        }
    }
    /// What is my rank?
    pub const fn rank(self) -> u8 {
        self.offset % 16
    }
    /// What is my rank called?
    pub const fn rankname(self) -> &'static str {
        match self.rank() {
            2 => "2",
            3 => "3",
            4 => "4",
            5 => "5",
            6 => "6",
            7 => "7",
            8 => "8",
            9 => "9",
            10 => "10",
            11 => "J",
            12 => "Q",
            13 => "K",
            14 => "A",
            _ => "?",
        }
    }
    /// What is my rank called?
    pub const fn rankchar(self) -> char {
        match self.rank() {
            2 => '2',
            3 => '3',
            4 => '4',
            5 => '5',
            6 => '6',
            7 => '7',
            8 => '8',
            9 => '9',
            10 => 'T',
            11 => 'J',
            12 => 'Q',
            13 => 'K',
            14 => 'A',
            _ => '?',
        }
    }
    /// 2 of Clubs
    pub const C2: Card = Card::new(Suit::Clubs, 2);
    /// 3 of Clubs
    pub const C3: Card = Card::new(Suit::Clubs, 3);
    /// 4 of Clubs
    pub const C4: Card = Card::new(Suit::Clubs, 4);
    /// 5 of Clubs
    pub const C5: Card = Card::new(Suit::Clubs, 5);
    /// 6 of Clubs
    pub const C6: Card = Card::new(Suit::Clubs, 6);
    /// 7 of Clubs
    pub const C7: Card = Card::new(Suit::Clubs, 7);
    /// 8 of Clubs
    pub const C8: Card = Card::new(Suit::Clubs, 8);
    /// 9 of Clubs
    pub const C9: Card = Card::new(Suit::Clubs, 9);
    /// 10 of Clubs
    pub const C10: Card = Card::new(Suit::Clubs, 10);
    /// Jack of Clubs
    pub const CJ: Card = Card::new(Suit::Clubs, 11);
    /// Queen of Clubs
    pub const CQ: Card = Card::new(Suit::Clubs, 12);
    /// King of Clubs
    pub const CK: Card = Card::new(Suit::Clubs, 13);
    /// Ace of Clubs
    pub const CA: Card = Card::new(Suit::Clubs, 14);

    /// 2 of Diamonds
    pub const D2: Card = Card::new(Suit::Diamonds, 2);
    /// 3 of Diamonds
    pub const D3: Card = Card::new(Suit::Diamonds, 3);
    /// 4 of Diamonds
    pub const D4: Card = Card::new(Suit::Diamonds, 4);
    /// 5 of Diamonds
    pub const D5: Card = Card::new(Suit::Diamonds, 5);
    /// 6 of Diamonds
    pub const D6: Card = Card::new(Suit::Diamonds, 6);
    /// 7 of Diamonds
    pub const D7: Card = Card::new(Suit::Diamonds, 7);
    /// 8 of Diamonds
    pub const D8: Card = Card::new(Suit::Diamonds, 8);
    /// 9 of Diamonds
    pub const D9: Card = Card::new(Suit::Diamonds, 9);
    /// 10 of Diamonds
    pub const D10: Card = Card::new(Suit::Diamonds, 10);
    /// Jack of Diamonds
    pub const DJ: Card = Card::new(Suit::Diamonds, 11);
    /// Queen of Diamonds
    pub const DQ: Card = Card::new(Suit::Diamonds, 12);
    /// King of Diamonds
    pub const DK: Card = Card::new(Suit::Diamonds, 13);
    /// Ace of Diamonds
    pub const DA: Card = Card::new(Suit::Diamonds, 14);

    /// 2 of Hearts
    pub const H2: Card = Card::new(Suit::Hearts, 2);
    /// 3 of Hearts
    pub const H3: Card = Card::new(Suit::Hearts, 3);
    /// 4 of Hearts
    pub const H4: Card = Card::new(Suit::Hearts, 4);
    /// 5 of Hearts
    pub const H5: Card = Card::new(Suit::Hearts, 5);
    /// 6 of Hearts
    pub const H6: Card = Card::new(Suit::Hearts, 6);
    /// 7 of Hearts
    pub const H7: Card = Card::new(Suit::Hearts, 7);
    /// 8 of Hearts
    pub const H8: Card = Card::new(Suit::Hearts, 8);
    /// 9 of Hearts
    pub const H9: Card = Card::new(Suit::Hearts, 9);
    /// 10 of Hearts
    pub const H10: Card = Card::new(Suit::Hearts, 10);
    /// Jack of Hearts
    pub const HJ: Card = Card::new(Suit::Hearts, 11);
    /// Queen of Hearts
    pub const HQ: Card = Card::new(Suit::Hearts, 12);
    /// King of Hearts
    pub const HK: Card = Card::new(Suit::Hearts, 13);
    /// Ace of Hearts
    pub const HA: Card = Card::new(Suit::Hearts, 14);

    /// 2 of Spades
    pub const S2: Card = Card::new(Suit::Spades, 2);
    /// 3 of Spades
    pub const S3: Card = Card::new(Suit::Spades, 3);
    /// 4 of Spades
    pub const S4: Card = Card::new(Suit::Spades, 4);
    /// 5 of Spades
    pub const S5: Card = Card::new(Suit::Spades, 5);
    /// 6 of Spades
    pub const S6: Card = Card::new(Suit::Spades, 6);
    /// 7 of Spades
    pub const S7: Card = Card::new(Suit::Spades, 7);
    /// 8 of Spades
    pub const S8: Card = Card::new(Suit::Spades, 8);
    /// 9 of Spades
    pub const S9: Card = Card::new(Suit::Spades, 9);
    /// 10 of Spades
    pub const S10: Card = Card::new(Suit::Spades, 10);
    /// Jack of Spades
    pub const SJ: Card = Card::new(Suit::Spades, 11);
    /// Queen of Spades
    pub const SQ: Card = Card::new(Suit::Spades, 12);
    /// King of Spades
    pub const SK: Card = Card::new(Suit::Spades, 13);
    /// Ace of Spades
    pub const SA: Card = Card::new(Suit::Spades, 14);
}

impl Card {
    fn unicode(self) -> char {
        let start = 0x1F0D1 - (self.suit() as u32) * 16;
        let shift = match self.rank() {
            14 => 1,
            13 => 14,
            12 => 13,
            n => n as u32,
        };
        char::try_from(start + shift - 1).unwrap()
    }
}

#[test]
fn unicode_test() {
    assert_eq!('🃑', Card::CA.unicode());
    assert_eq!('🃒', Card::C2.unicode());

    assert_eq!('🃁', Card::DA.unicode());
    assert_eq!('🃂', Card::D2.unicode());

    assert_eq!('🂱', Card::HA.unicode());
    assert_eq!('🂲', Card::H2.unicode());

    assert_eq!('🂡', Card::SA.unicode());
    assert_eq!('🂢', Card::S2.unicode());

    assert_eq!('🂫', Card::SJ.unicode());
    assert_eq!('🂭', Card::SQ.unicode());
    assert_eq!('🂮', Card::SK.unicode());
}

impl std::fmt::Display for Card {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.unicode())
    }
}

/// The four suits
#[derive(Copy, Clone, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize, Hash)]
pub enum Suit {
    /// Clubs
    Clubs = 0,
    /// Diamonds
    Diamonds = 1,
    /// Hearts
    Hearts = 2,
    /// Spades
    Spades = 3,
}

impl Suit {
    /// The name of the suit
    pub fn name(self) -> &'static str {
        match self {
            Suit::Clubs => "clubs",
            Suit::Diamonds => "diamonds",
            Suit::Hearts => "hearts",
            Suit::Spades => "spades",
        }
    }
    /// The unicode character for this suit
    pub fn unicode(self) -> char {
        match self {
            Suit::Clubs => '♣',
            Suit::Diamonds => '♦',
            Suit::Hearts => '♥',
            Suit::Spades => '♠',
        }
    }
    /// The latin character for this suit
    pub fn latin(self) -> char {
        match self {
            Suit::Clubs => 'C',
            Suit::Diamonds => 'D',
            Suit::Hearts => 'H',
            Suit::Spades => 'S',
        }
    }
    /// All four suits from lowest to highest
    pub const ALL: [Self; 4] = [Suit::Clubs, Suit::Diamonds, Suit::Hearts, Suit::Spades];
}

/// A deck or hand of cards
///
/// This data structure assumes that each card can appear only once, as in the
/// game bridge.  If you want to allow more than one deck mixed together you
/// want a different crate.  Because each card can only appear once, `Cards` is
/// `Copy` and only takes 64 bits.  This makes it fast and memory efficient.
#[derive(Copy, Clone, PartialEq, Eq, Debug, Serialize, Deserialize, Hash)]
pub struct Cards {
    bits: u64,
}

/// A 1 in the lowest bit of each of the four 16-bit suit lanes.
const LANES: u64 = 0x0001_0001_0001_0001;

/// The sum of the four lanes, each of which holds a number below 2^14.
const fn sum_lanes(x: u64) -> usize {
    (x.wrapping_mul(LANES) >> 48) as usize
}

/// A 1 in the lowest bit of each lane of `x` that is at least `n`, for lanes
/// that hold at most 0x7fff.  Setting the top bit of each lane first means
/// that subtracting `n` never borrows from the next lane, and leaves that
/// top bit set exactly when the lane was at least `n`.
const fn lanes_at_least(x: u64, n: u64) -> u64 {
    (((x | (0x8000 * LANES)) - n * LANES) >> 15) & LANES
}

/// The lanes of `x` less `n`, or 0 where that would be negative, for lanes
/// that hold at most 0x7fff.
const fn excess_lanes(x: u64, n: u64) -> u64 {
    let t = (x | (0x8000 * LANES)) - n * LANES;
    t & (((t >> 15) & LANES) * 0x7fff)
}

/// `n` less the lanes of `x`, or 0 where that would be negative, for lanes
/// that hold at most 0x7fff.
const fn shortage_lanes(x: u64, n: u64) -> u64 {
    let t = ((n * LANES) | (0x8000 * LANES)) - x;
    t & (((t >> 15) & LANES) * 0x7fff)
}

impl Cards {
    /// How many cards are there?
    pub const fn len(&self) -> usize {
        self.bits.count_ones() as usize
    }
    /// Is it empty?
    pub const fn is_empty(&self) -> bool {
        self.bits == 0
    }
    /// Is it non-empty?
    pub const fn non_empty(&self) -> bool {
        self.bits != 0
    }

    /// insert a card to the deck or hand
    pub const fn insert(self, card: Card) -> Cards {
        Cards {
            bits: self.bits | (1 << card.offset),
        }
    }

    /// remove a card from the deck or hand
    pub const fn remove(self, card: Card) -> Cards {
        Cards {
            bits: self.bits & !(1 << card.offset),
        }
    }

    /// A deck with one card
    pub const fn singleton(card: Card) -> Cards {
        Cards {
            bits: 1 << card.offset,
        }
    }

    /// The cards of the suit of `card` that rank above it.
    pub const fn higher_than(card: Card) -> Cards {
        let suit_start = card.offset & !15;
        Cards {
            bits: (0x7fff << suit_start) & !((2 << card.offset) - 1),
        }
    }

    /// Check if we contain a card
    pub const fn contains(&self, card: Card) -> bool {
        self.bits & (1 << card.offset) != 0
    }

    /// Join two stacks of cards together
    pub const fn union(&self, cards: Cards) -> Cards {
        Cards {
            bits: self.bits | cards.bits,
        }
    }

    /// Remove some cards
    pub const fn difference(&self, cards: Cards) -> Cards {
        Cards {
            bits: self.bits & !cards.bits,
        }
    }

    /// Randomly pick `num` cards to remove from the deck.
    /// Returns `None` only if there aren't enough cards.
    pub fn pick(&mut self, num: usize) -> Option<Cards> {
        self.pick_rng(&mut rand::thread_rng(), num)
    }

    /// Randomly pick `num` cards to remove from the deck using specified RNG.
    /// Returns `None` only if there aren't enough cards.
    pub fn pick_rng<R: Rng>(&mut self, rng: &mut R, mut num: usize) -> Option<Cards> {
        let mut bits = self.bits;
        let mut n_left = self.len();
        if num > n_left {
            return None;
        }
        let mut kept = 0;
        let mut given = 0;
        while n_left > 0 {
            if num == 0 {
                kept |= bits;
                break;
            }
            let chosen = rng.gen::<u64>() & bits;
            if chosen != 0 {
                let num_chosen = chosen.count_ones() as usize;
                if num_chosen <= num {
                    bits &= !chosen;
                    given |= chosen;
                    n_left -= num_chosen;
                    num -= num_chosen;
                } else if num_chosen + num < n_left {
                    bits &= !chosen;
                    kept |= chosen;
                    n_left -= num_chosen;
                }
            }
        }
        self.bits = kept;
        Some(Cards { bits: given })
    }

    const fn intersection(self, rhs: Self) -> Self {
        Cards {
            bits: self.bits & rhs.bits,
        }
    }

    /// Every suit's length, counted at once.  Each suit is a 16-bit lane of
    /// the 64 bits, so one popcount that never carries from a lane into the
    /// next gives the four lengths side by side, each in the low byte of its
    /// lane.
    ///
    /// The point counts below are done in lanes like this, which is what
    /// SIMD does with a vector register.  A `u64` already holds four lanes
    /// of 16 bits, and an operation on the whole `u64` is one instruction
    /// whether or not the target has any vector instructions.
    const fn suit_lengths(self) -> u64 {
        let x = self.bits & Cards::ALL.bits;
        let x = x - ((x >> 1) & 0x5555_5555_5555_5555);
        let x = (x & 0x3333_3333_3333_3333) + ((x >> 2) & 0x3333_3333_3333_3333);
        let x = (x + (x >> 4)) & 0x0f0f_0f0f_0f0f_0f0f;
        (x + (x >> 8)) & 0x00ff_00ff_00ff_00ff
    }

    /// The high card points of every suit, in the lanes of a `u64`.  An ace
    /// is 4, a king 3, a queen 2 and a jack 1.
    const fn suit_high_card_points(self) -> u64 {
        let honors = (self.bits >> 11) & (0xf * LANES);
        (honors & LANES)
            + 2 * ((honors >> 1) & LANES)
            + 3 * ((honors >> 2) & LANES)
            + 4 * ((honors >> 3) & LANES)
    }

    /// All 52 cards.
    pub const ALL: Cards = Self::SPADES
        .union(Self::HEARTS)
        .union(Self::DIAMONDS)
        .union(Self::CLUBS);
    /// All club cards.
    pub const CLUBS: Cards = Cards { bits: 0x7ffc };
    /// Just the clubs from this hand
    pub const fn clubs(self) -> Cards {
        self.intersection(Cards::CLUBS)
    }
    /// All diamond cards.
    pub const DIAMONDS: Cards = Cards { bits: 0x7ffc << 16 };
    /// Just the diamonds from this hand
    pub const fn diamonds(self) -> Cards {
        self.intersection(Cards::DIAMONDS)
    }
    /// All heart cards.
    pub const HEARTS: Cards = Cards { bits: 0x7ffc << 32 };
    /// Just the hearts from this hand
    pub const fn hearts(self) -> Cards {
        self.intersection(Cards::HEARTS)
    }
    /// All spade cards.
    pub const SPADES: Cards = Cards { bits: 0x7ffc << 48 };
    /// Just the spades from this hand
    pub const fn spades(self) -> Cards {
        self.intersection(Cards::SPADES)
    }

    /// All the cards in specified suit
    pub fn in_suit(self, suit: Suit) -> Cards {
        let offset = suit as i32 * 16;
        Cards {
            bits: ((self.bits >> offset) & 0xFFFF) << offset,
        }
    }

    /// All the cards divided by suits
    pub fn in_suits(self) -> PerSuit<Cards> {
        PER_SUITS.map(|suit| {
            let offset = suit as i32 * 16;
            Cards {
                bits: ((self.bits >> offset) & 0xFFFF) << offset,
            }
        })
    }
    /// All the cards in specified suit, or all the cards if the suit is void
    pub fn following_suit(self, suit: Suit) -> Cards {
        let insuit = self.in_suit(suit);
        if insuit.bits == 0 {
            self
        } else {
            insuit
        }
    }
    /// The lowest card of each run of these cards that touch one another
    /// among `all` the cards that are left, which these cards should be
    /// among.  Whoever holds a run of touching cards can play any of them,
    /// since they win and lose the same tricks, so one stands for all.
    pub const fn lowest_of_sequences(self, all: Cards) -> Cards {
        // The cards of `all` just above each of these cards.  Adding 1 to a
        // run of bits makes the carry run up through it, and the bits that
        // are not in `all` (but not those that are not cards at all, which
        // would carry it into the next suit) are such a run.
        let not_left = !all.bits & (0x7fff * LANES);
        let above = (not_left + (self.bits << 1)) & all.bits;
        Cards {
            bits: self.bits & !above,
        }
    }

    /// These cards renumbered as if the cards that are not `left` had never
    /// been in the deck: in each suit, the lowest card of `left` becomes a
    /// 2, the next a 3, and so on.  These cards should be among `left`.
    ///
    /// Positions that differ only in the cards that are gone from the deck
    /// then become the same position.
    pub const fn renumbered_among(self, left: Cards) -> Cards {
        let mut bits = 0;
        let mut rest = self.bits;
        while rest != 0 {
            let card = rest.trailing_zeros();
            rest &= rest - 1;
            // How many of the cards left are below this one in its suit.
            let suit = card & !15;
            let below = left.bits & ((1 << card) - (1 << suit));
            bits |= 1 << (suit + 2 + below.count_ones());
        }
        Cards { bits }
    }

    /// These cards without `gone`, renumbered as if `gone` had never been in
    /// the deck: each card moves down a rank for each card of `gone` below it
    /// in its suit.  For cards that have been renumbered among `left` before,
    /// this is the same as renumbering them among `left - gone`, but the work
    /// is in the cards that are gone, not those that are kept.
    pub const fn renumbered_without(self, gone: Cards) -> Cards {
        let mut bits = self.bits & !gone.bits;
        let mut rest = gone.bits;
        // From the highest card down, so that the cards still to close up
        // have not moved.
        while rest != 0 {
            let card = 63 - rest.leading_zeros();
            rest &= !(1 << card);
            let below = (1 << card) - 1;
            let suit = 0xffff << (card & !15);
            let above_in_suit = bits & suit & !below;
            bits = (bits & !(suit & !below)) | (above_in_suit >> 1);
        }
        Cards { bits }
    }
    /// A deck or hand with no cards in it.
    pub const EMPTY: Cards = Cards { bits: 0 };

    /// The aces
    pub const ACES: Cards = Cards::EMPTY
        .insert(Card::CA)
        .insert(Card::DA)
        .insert(Card::HA)
        .insert(Card::SA);
    /// Just the aces from this hand
    pub const fn aces(self) -> Cards {
        self.intersection(Cards::ACES)
    }
    /// The kings
    pub const KINGS: Cards = Cards::EMPTY
        .insert(Card::CK)
        .insert(Card::DK)
        .insert(Card::HK)
        .insert(Card::SK);
    /// Just the kins from this hand
    pub const fn kings(self) -> Cards {
        self.intersection(Cards::KINGS)
    }
    /// The queens
    pub const QUEENS: Cards = Cards::EMPTY
        .insert(Card::CQ)
        .insert(Card::DQ)
        .insert(Card::HQ)
        .insert(Card::SQ);
    /// Just the queens from this hand
    pub const fn queens(self) -> Cards {
        self.intersection(Cards::QUEENS)
    }
    /// The jacks
    pub const JACKS: Cards = Cards::EMPTY
        .insert(Card::CJ)
        .insert(Card::DJ)
        .insert(Card::HJ)
        .insert(Card::SJ);
    /// Just the jacks from this hand
    pub const fn jacks(self) -> Cards {
        self.intersection(Cards::JACKS)
    }
    /// The tens
    pub const TENS: Cards = Cards::EMPTY
        .insert(Card::C10)
        .insert(Card::D10)
        .insert(Card::H10)
        .insert(Card::S10);
    /// Just the tens from this hand
    pub const fn tens(self) -> Cards {
        self.intersection(Cards::TENS)
    }

    /// High card points
    pub const fn high_card_points(self) -> usize {
        sum_lanes(self.suit_high_card_points())
    }

    /// The protected high card points of every suit, in the lanes of a
    /// `u64`, for suits of the given lengths: the aces count 4, and a king
    /// counts 1 and more with a card to protect it.
    const fn suit_protected_high_card_points(self, lengths: u64) -> u64 {
        let aces = (self.bits >> 14) & LANES;
        let kings = (self.bits >> 13) & LANES;
        let queens = (self.bits >> 12) & LANES;
        let jacks = (self.bits >> 11) & LANES;
        let with_two = lanes_at_least(lengths, 2) * 0xffff;
        let with_three = lanes_at_least(lengths, 3) * 0xffff;
        4 * aces + kings + ((kings + queens) & with_two) + ((kings + queens + jacks) & with_three)
    }

    /// Protected high card points, meant to be used sith scp
    pub const fn protected_high_card_points(self) -> usize {
        sum_lanes(self.suit_protected_high_card_points(self.suit_lengths()))
    }

    /// Long suits
    pub const fn long_suits(self, at_least: usize) -> Cards {
        // No suit has more than 13 cards, so any larger `at_least` is the
        // same as 14, which keeps the lane arithmetic from overflowing.
        let at_least = if at_least > 13 { 14 } else { at_least as u64 };
        let long = lanes_at_least(self.suit_lengths(), at_least) * 0xffff;
        Cards {
            bits: self.bits & Cards::ALL.bits & long,
        }
    }

    /// Long card points
    pub const fn long_card_points(self) -> usize {
        sum_lanes(excess_lanes(self.suit_lengths(), 4))
    }

    /// Short card points 3 2 1
    pub const fn short_card_points(self) -> usize {
        sum_lanes(shortage_lanes(self.suit_lengths(), 3))
    }

    /// Twice the NLTC, which is always a whole number.
    const fn new_losing_trick_count2(self, lengths: u64) -> usize {
        let aces = (self.bits >> 14) & LANES;
        let kings = (self.bits >> 13) & LANES;
        let queens = (self.bits >> 12) & LANES;
        // A missing ace is 1.5 losers in a suit with a card, a missing king
        // is 1 with two, and a missing queen is 0.5 with three.
        let no_ace = lanes_at_least(lengths, 1) & (aces ^ LANES);
        let no_king = lanes_at_least(lengths, 2) & (kings ^ LANES);
        let no_queen = lanes_at_least(lengths, 3) & (queens ^ LANES);
        sum_lanes(3 * no_ace + 2 * no_king + no_queen)
    }

    /// NLTC
    pub fn new_losing_trick_count(self) -> f64 {
        self.new_losing_trick_count2(self.suit_lengths()) as f64 * 0.5
    }

    /// Return the hand valuation
    pub fn values(self) -> HandValuation {
        let lengths = self.suit_lengths();
        let hcp_in_suit = self.suit_high_card_points();
        let hcp = sum_lanes(hcp_in_suit) as u8;
        // The high card points outside each suit: all of them, less that suit's.
        let hcp_outside_suit = hcp as u64 * LANES - hcp_in_suit;
        let per_suit = |lanes: u64| {
            PerSuit::new([
                lanes as u8,
                (lanes >> 16) as u8,
                (lanes >> 32) as u8,
                (lanes >> 48) as u8,
            ])
        };
        let protected = self.suit_protected_high_card_points(lengths);
        let (aces, kings, queens) = ((self.bits >> 14) & LANES, (self.bits >> 13) & LANES, (self.bits >> 12) & LANES);
        // A void is a suit with no card, a singleton a suit with a card but not two.
        let void = lanes_at_least(lengths, 1) ^ LANES;
        let singleton = lanes_at_least(lengths, 1) & (lanes_at_least(lengths, 2) ^ LANES);
        let first = aces | void;
        // The suit high card points in a suit: those of `shcp2` with no
        // short points in it and nothing off for its own honours, and each
        // other suit's short points 1 less for each card fewer than four in
        // it.
        let (base, short) = (hcp as usize + sum_lanes(protected), shortage_lanes(lengths, 3));
        let short_total = sum_lanes(short);
        let lane = |lanes: u64, k: usize| ((lanes >> (16 * k)) & 0xffff) as usize;
        let unprotected = hcp_in_suit - protected;
        let in_suit = |trumps: usize| {
            let fewer = 2 * 4usize.saturating_sub(lane(lengths, trumps));
            let side: usize = (0..4).filter(|&k| k != trumps).map(|k| (3 * lane(short, k)).saturating_sub(fewer)).sum();
            ((base + lane(unprotected, trumps) + side) / 2) as u8
        };
        HandValuation {
            hcp,
            shcp2: (base + 3 * short_total) as u8,
            shcp_in: PerSuit::new([in_suit(0), in_suit(1), in_suit(2), in_suit(3)]),
            nltc2: self.new_losing_trick_count2(lengths) as u8,
            aces: sum_lanes(aces) as u8,
            kings: sum_lanes(kings) as u8,
            lhcp: hcp + sum_lanes(excess_lanes(lengths, 4)) as u8,
            length: per_suit(lengths),
            hcp_in_suit: per_suit(hcp_in_suit),
            hcp_outside_suit: per_suit(hcp_outside_suit),
            unprotected_in_suit: per_suit(unprotected),
            ace_in_suit: per_suit(aces),
            king_in_suit: per_suit(kings),
            queen_in_suit: per_suit(queens),
            first_round_control: per_suit(first),
            second_round_control: per_suit(first | kings | singleton),
            keycards: per_suit(sum_lanes(aces) as u64 * LANES + kings),
        }
    }
}

/// What `Cards::values` and the point counts mean, worked out one suit and
/// one card at a time from the definitions, to check the lane arithmetic.
#[cfg(test)]
fn values_by_definition(cards: Cards) -> HandValuation {
    let mut v = HandValuation::MIN;
    let mut nltc2 = 0;
    let (mut protected, mut short, mut long) = (0, 0, 0);
    for suit in Suit::ALL {
        let has = |rank| cards.contains(Card::new(suit, rank));
        let len = (2..=14).filter(|&rank| has(rank)).count() as u8;
        let hcp: u8 = (11..=14).filter(|&rank| has(rank)).map(|r| r - 10).sum();
        v.length[suit] = len;
        v.hcp_in_suit[suit] = hcp;
        v.hcp += hcp;
        v.aces += has(14) as u8;
        v.kings += has(13) as u8;
        v.ace_in_suit[suit] = has(14) as u8;
        v.king_in_suit[suit] = has(13) as u8;
        v.queen_in_suit[suit] = has(12) as u8;
        v.first_round_control[suit] = (has(14) || len == 0) as u8;
        v.second_round_control[suit] = (has(14) || has(13) || len <= 1) as u8;
        long += len.saturating_sub(4);
        short += 3u8.saturating_sub(len);
        let mut in_suit = 4 * has(14) as u8 + has(13) as u8;
        if len >= 2 {
            in_suit += has(13) as u8 + has(12) as u8;
        }
        if len >= 3 {
            in_suit += has(13) as u8 + has(12) as u8 + has(11) as u8;
        }
        protected += in_suit;
        v.unprotected_in_suit[suit] = hcp - in_suit;
        if len >= 1 && !has(14) {
            nltc2 += 3;
        }
        if len >= 2 && !has(13) {
            nltc2 += 2;
        }
        if len >= 3 && !has(12) {
            nltc2 += 1;
        }
    }
    for suit in Suit::ALL {
        v.hcp_outside_suit[suit] = v.hcp - v.hcp_in_suit[suit];
        // Roman Key Card Blackwood with this suit as trumps: the four aces and its king.
        v.keycards[suit] = v.aces + v.king_in_suit[suit];
    }
    v.lhcp = v.hcp + long;
    v.shcp2 = v.hcp + protected + 3 * short;
    for trumps in Suit::ALL {
        let fewer = 2 * 4u8.saturating_sub(v.length[trumps]);
        let side: u8 = Suit::ALL
            .into_iter()
            .filter(|&suit| suit != trumps)
            .map(|suit| (3 * 3u8.saturating_sub(v.length[suit])).saturating_sub(fewer))
            .sum();
        v.shcp_in[trumps] = (v.hcp + protected + v.unprotected_in_suit[trumps] + side) / 2;
    }
    v.nltc2 = nltc2;
    v
}

#[cfg(test)]
fn check_point_counts(cards: Cards) {
    let want = values_by_definition(cards);
    assert_eq!(want, cards.values(), "{cards:?}");
    assert_eq!(want.hcp as usize, cards.high_card_points(), "{cards:?}");
    // In the longest suit of a hand, which has four or more, nothing is
    // taken off.
    if cards.len() == 13 {
        let longest = Suit::ALL.into_iter().max_by_key(|&suit| want.length[suit]).unwrap();
        assert_eq!(want.shcp2 / 2, want.shcp_in[longest], "{cards:?}");
    }
    assert_eq!(
        want.shcp2 as usize,
        cards.high_card_points() + cards.protected_high_card_points() + 3 * cards.short_card_points(),
        "{cards:?}"
    );
    assert_eq!(
        (want.lhcp - want.hcp) as usize,
        cards.long_card_points(),
        "{cards:?}"
    );
    assert_eq!(
        want.nltc2 as f64 / 2.0,
        cards.new_losing_trick_count(),
        "{cards:?}"
    );
    for at_least in [0, 1, 2, 3, 4, 5, 7, 13, 14, 15, usize::MAX] {
        let mut long = Cards::EMPTY;
        for suit in Suit::ALL {
            if want.length[suit] as usize >= at_least {
                long += cards.in_suit(suit);
            }
        }
        assert_eq!(long, cards.long_suits(at_least), "{at_least} in {cards:?}");
    }
}

#[test]
fn point_counts_match_their_definitions() {
    use rand::{rngs::StdRng, Rng, SeedableRng};
    let mut rng = StdRng::seed_from_u64(1);
    for _ in 0..20_000 {
        let mut deck = Cards::ALL;
        let n = rng.gen_range(0..=52);
        check_point_counts(deck.pick_rng(&mut rng, n).unwrap());
    }
    // Every holding in one suit, with the others at random, so that no suit
    // pattern is missed and the suits are known not to disturb one another.
    for suit in Suit::ALL {
        let mut deck = Cards::ALL;
        let others = deck.pick_rng(&mut rng, 13).unwrap();
        let others = others - others.in_suit(suit);
        for holding in 0..1u64 << 13 {
            let in_suit = Cards {
                bits: (holding << 2) << (16 * suit as u32),
            };
            check_point_counts(others + in_suit);
        }
    }
}

#[test]
fn higher_than_is_the_cards_of_the_suit_above() {
    for card in Cards::ALL {
        let want = Cards::ALL
            .filter(|other| other.suit() == card.suit() && other.rank() > card.rank())
            .fold(Cards::EMPTY, Cards::insert);
        assert_eq!(want, Cards::higher_than(card), "{card}");
    }
}

#[test]
fn lowest_of_sequences_keeps_the_lowest_card_of_each_run() {
    let cards = |s: &str| s.parse::<Cards>().unwrap();
    // Nothing is between the ace, the king and the queen, so the queen
    // stands for all three.
    assert_eq!(
        cards("S Q H 7"),
        cards("S AKQ H 7").lowest_of_sequences(cards("S AKQJ H 7"))
    );
    // The jack is between the queen and the ten, and the nine and the eight
    // touch.
    assert_eq!(
        cards("S QT D 8"),
        cards("S KQT D 98").lowest_of_sequences(cards("S KQJT D 98 H AKQ")) - cards("S K")
    );
    // The ace of one suit does not touch the 2 of the next.
    assert_eq!(
        cards("S 2 H A"),
        cards("S 2 H A").lowest_of_sequences(cards("S 2 H A"))
    );
}

/// Pairs of a deck of cards and some of its cards, for the tests of
/// functions that take cards that are among others.
#[cfg(test)]
fn random_cards_among_others(rng: &mut impl Rng) -> (Cards, Cards) {
    let mut deck = Cards::ALL;
    let n = rng.gen_range(0..=52);
    let all = deck.pick_rng(rng, n).unwrap();
    let mut rest = all;
    let n = rng.gen_range(0..=all.len());
    (all, rest.pick_rng(rng, n).unwrap())
}

#[test]
fn lowest_of_sequences_matches_its_definition() {
    use rand::{rngs::StdRng, SeedableRng};
    let mut rng = StdRng::seed_from_u64(2);
    for _ in 0..20_000 {
        let (all, mine) = random_cards_among_others(&mut rng);
        let mut want = Cards::EMPTY;
        for c in mine {
            let covered = mine.into_iter().any(|d| {
                d.suit() == c.suit()
                    && d.rank() < c.rank()
                    && !all
                        .into_iter()
                        .any(|e| e.suit() == c.suit() && d.rank() < e.rank() && e.rank() < c.rank())
            });
            if !covered {
                want = want.insert(c);
            }
        }
        assert_eq!(
            want,
            mine.lowest_of_sequences(all),
            "{mine:?} among {all:?}"
        );
    }
}

#[test]
fn renumbered_among_matches_its_definition() {
    use rand::{rngs::StdRng, SeedableRng};
    let mut rng = StdRng::seed_from_u64(3);
    for _ in 0..20_000 {
        let (left, mine) = random_cards_among_others(&mut rng);
        let mut want = Cards::EMPTY;
        for suit in Suit::ALL {
            for (n, c) in left.in_suit(suit).enumerate() {
                if mine.contains(c) {
                    want = want.insert(Card::new(suit, 2 + n as u8));
                }
            }
        }
        assert_eq!(want, mine.renumbered_among(left), "{mine:?} among {left:?}");
    }
}

#[test]
fn renumbered_without_closes_up_the_gaps() {
    use rand::{rngs::StdRng, SeedableRng};
    let mut rng = StdRng::seed_from_u64(4);
    for _ in 0..20_000 {
        let (all, mine) = random_cards_among_others(&mut rng);
        let (_, gone) = random_cards_among_others(&mut rng);
        let gone = gone & all;
        // Renumbered among all, and then without what is gone, is the same as
        // renumbered among what is left.
        assert_eq!(
            (mine - gone).renumbered_among(all - gone),
            mine.renumbered_among(all)
                .renumbered_without(gone.renumbered_among(all)),
            "{mine:?} without {gone:?} among {all:?}"
        );
    }
}

#[test]
fn test_hcp() {
    assert_eq!(40, Cards::ALL.high_card_points());
    assert_eq!(10, Cards::SPADES.high_card_points());
    assert_eq!(10, Cards::HEARTS.high_card_points());
    assert_eq!(10, Cards::DIAMONDS.high_card_points());
    assert_eq!(10, Cards::CLUBS.high_card_points());
    assert_eq!(16, Cards::ACES.high_card_points());
    assert_eq!(12, Cards::KINGS.high_card_points());
    assert_eq!(8, Cards::QUEENS.high_card_points());
    assert_eq!(4, Cards::JACKS.high_card_points());

    assert_eq!(4, Cards::JACKS.len());
    assert_eq!(4, Cards::QUEENS.len());
    assert_eq!(4, Cards::KINGS.len());
    assert_eq!(4, Cards::ACES.len());
}

impl std::ops::Add for Cards {
    type Output = Self;
    fn add(self, rhs: Self) -> Self {
        self.union(rhs)
    }
}

impl std::ops::AddAssign for Cards {
    fn add_assign(&mut self, rhs: Self) {
        *self = self.union(rhs)
    }
}

impl std::ops::Sub for Cards {
    type Output = Self;
    fn sub(self, rhs: Self) -> Self {
        self.difference(rhs)
    }
}

impl std::ops::SubAssign for Cards {
    fn sub_assign(&mut self, rhs: Self) {
        *self = self.difference(rhs)
    }
}

impl std::ops::BitAnd for Cards {
    type Output = Self;
    fn bitand(self, rhs: Self) -> Self {
        self.intersection(rhs)
    }
}

impl Iterator for Cards {
    type Item = Card;

    fn next(&mut self) -> Option<Self::Item> {
        if self.bits == 0 {
            None
        } else {
            let next = self.bits.trailing_zeros();
            self.bits &= !(1 << next);
            Some(Card { offset: next as u8 })
        }
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        (self.len(), Some(self.len()))
    }

    fn count(self) -> usize {
        self.len()
    }

    fn max(self) -> Option<Card> {
        if self.bits == 0 {
            None
        } else {
            let next = self.bits.leading_zeros();
            Some(Card {
                offset: (63 - next) as u8,
            })
        }
    }

    fn min(self) -> Option<Card> {
        self.clone().next()
    }
}

impl std::fmt::Display for Cards {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for suit in [Suit::Spades, Suit::Hearts, Suit::Diamonds, Suit::Clubs]
            .iter()
            .cloned()
        {
            let cards = self.in_suit(suit);
            if !cards.is_empty() {
                write!(f, "{}", suit.unicode())?;
                for c in cards.rev() {
                    write!(f, "{}", c.rankchar())?;
                }
            }
        }
        Ok(())
    }
}

impl std::str::FromStr for Cards {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let mut cards = Cards::EMPTY;
        let mut suit = Suit::Spades;
        for c in s.chars() {
            match c {
                '♣' | 'C' | 'c' => {
                    suit = Suit::Clubs;
                }
                '♦' | 'D' | 'd' => {
                    suit = Suit::Diamonds;
                }
                '♥' | 'H' | 'h' => {
                    suit = Suit::Hearts;
                }
                '♠' | 'S' | 's' => {
                    suit = Suit::Spades;
                }
                '2' => {
                    cards = cards.insert(Card::new(suit, 2));
                }
                '3' => {
                    cards = cards.insert(Card::new(suit, 3));
                }
                '4' => {
                    cards = cards.insert(Card::new(suit, 4));
                }
                '5' => {
                    cards = cards.insert(Card::new(suit, 5));
                }
                '6' => {
                    cards = cards.insert(Card::new(suit, 6));
                }
                '7' => {
                    cards = cards.insert(Card::new(suit, 7));
                }
                '8' => {
                    cards = cards.insert(Card::new(suit, 8));
                }
                '9' => {
                    cards = cards.insert(Card::new(suit, 9));
                }
                'T' | '1' => {
                    cards = cards.insert(Card::new(suit, 10));
                }
                'J' => {
                    cards = cards.insert(Card::new(suit, 11));
                }
                'Q' => {
                    cards = cards.insert(Card::new(suit, 12));
                }
                'K' => {
                    cards = cards.insert(Card::new(suit, 13));
                }
                'A' => {
                    cards = cards.insert(Card::new(suit, 14));
                }
                _ => (),
            }
        }
        Ok(cards)
    }
}

#[test]
fn card_display() {
    assert_eq!("", &format!("{}", Cards::EMPTY));
    assert_eq!("".parse(), Ok(Cards::EMPTY));

    assert_eq!("♠AKQJT98765432", &format!("{}", Cards::SPADES));
    assert_eq!("♠AKQJT98765432".parse(), Ok(Cards::SPADES));

    assert_eq!(
        "♠AKQJT98765432♥AKQJT98765432♦AKQJT98765432♣AKQJT98765432",
        &format!("{}", Cards::ALL)
    );
    assert_eq!(
        "♠AKQJT98765432♥AKQJT98765432♦AKQJT98765432♣AKQJT98765432".parse(),
        Ok(Cards::ALL)
    );
    assert_eq!(
        "sAKQJT98765432 hAKQJT98765432 dAKQJT98765432 cAKQJT98765432".parse(),
        Ok(Cards::ALL)
    );
    assert_eq!(
        "s: AKQJT98765432 h: AKQJT98765432 d: AKQJT98765432 c: AKQJT98765432".parse(),
        Ok(Cards::ALL)
    );
}

impl DoubleEndedIterator for Cards {
    fn next_back(&mut self) -> Option<Self::Item> {
        if self.bits == 0 {
            None
        } else {
            let next = 63 - self.bits.leading_zeros();
            self.bits &= !(1 << next);
            Some(Card { offset: next as u8 })
        }
    }
}

/// Whether `card`, played to a trick that `winning` is winning so far, beats
/// it, when `trump` is the trump suit: by being higher in its suit, or a
/// trump.
pub fn beats(card: Card, winning: Card, trump: Option<Suit>) -> bool {
    if card.suit() == winning.suit() {
        card.rank() > winning.rank()
    } else {
        Some(card.suit()) == trump
    }
}

/// Which of the `plays` made so far to a trick, counting from the leader, is
/// winning it.
pub fn winner_so_far(plays: &[Card], trump: Option<Suit>) -> usize {
    (1..plays.len()).fold(0, |winner, i| if beats(plays[i], plays[winner], trump) { i } else { winner })
}

#[cfg(feature = "display-as")]
mod display;

#[cfg(feature = "wording")]
mod markup;

#[cfg(feature = "benchmarks")]
mod benches;

mod tuples;

#[test]
fn all_cards() {
    for c in Cards::ALL {
        println!("c: {:?}", c);
    }
    assert_eq!(Cards::ALL.len(), 52);
}
#[test]
fn iterate() {
    let mut cards = Cards::EMPTY;
    assert_eq!(cards.next(), None);
    assert_eq!(cards.max(), None);
    assert_eq!(cards.min(), None);
    assert_eq!(cards.len(), 0);
    cards = cards.insert(Card::C2);
    assert_eq!(cards.min(), Some(Card::C2));
    assert_eq!(cards.max(), Some(Card::C2));
    assert_eq!(cards.len(), 1);
    cards = cards.insert(Card::C4);
    assert_eq!(cards.len(), 2);
    assert!(cards.contains(Card::C4));
    assert!(!cards.contains(Card::C3));
    assert!(cards.contains(Card::C2));
    assert_eq!(cards.next(), Some(Card::C2));
    assert_eq!(cards.next(), Some(Card::C4));
    assert_eq!(cards.next(), None);

    assert_eq!(cards.len(), 0);
    cards = cards.insert(Card::C2);
    assert_eq!(cards.len(), 1);
    cards = cards.insert(Card::C4);
    assert_eq!(cards.len(), 2);

    let two_cards = cards;

    let mut hand = cards.pick(2).unwrap();
    assert_eq!(cards.len(), 0);
    assert_eq!(hand.len(), 2);
    assert_eq!(hand, two_cards);

    let other = hand.pick(1).unwrap();
    assert_eq!(other.union(hand), two_cards);

    cards = Cards::SPADES;
    assert_eq!(Some(Card::SA), cards.next_back());
}

/// The counts associated with a given hand
#[derive(Copy, Clone, PartialEq, Eq, Debug)]
pub struct HandValuation {
    /// The high card points
    pub hcp: u8,
    /// The high card points + long card points
    pub lhcp: u8,
    /// Twice the suit high card points in the longest suit (`shcp_in`, with
    /// the half kept): the high card points, less half of those that are not
    /// protected (`unprotected_in_suit`), and 1½ for each card short of three
    /// in a suit (a doubleton 1½, a singleton 3, a void 4½).  A suit of four
    /// or more takes nothing off, so this is the same in any such suit.
    /// Doubled so that it is a whole number, as `nltc2` is; bounds compare
    /// it, and players count it, rounded down to whole points.
    pub shcp2: u8,
    /// The suit high card points (SHCP) in each suit, for playing with it as
    /// trumps, as dummy or declarer: the high card points, less half of those
    /// in other suits that are not protected (honours in trumps are never
    /// wasted), and for each other suit 1½ for each card short of three, less
    /// 1 for each card fewer than four in this suit, never below none
    /// (`shcp2` counts them all).  More than the usual dummy points
    /// for short suits, and half the usual discount for unprotected honours,
    /// as the points formula's own points of a hand count them.  In whole
    /// points, rounded down.
    pub shcp_in: PerSuit<u8>,
    /// Twice the New Losing Trick Count
    pub nltc2: u8,
    /// The number of aces
    pub aces: u8,
    /// The number of kings
    pub kings: u8,
    /// The suit length
    pub length: PerSuit<u8>,
    /// The number of HCP in the suit
    pub hcp_in_suit: PerSuit<u8>,
    /// The number of HCP outside the suit
    pub hcp_outside_suit: PerSuit<u8>,
    /// The HCP in the suit that are not protected, of which `shcp2` leaves
    /// out half:
    /// 2 of a singleton king or queen, 1 of a singleton jack or of a
    /// doubleton king, queen or jack
    pub unprotected_in_suit: PerSuit<u8>,
    /// Whether the hand has the ace of the suit (0 or 1)
    pub ace_in_suit: PerSuit<u8>,
    /// Whether the hand has the king of the suit (0 or 1)
    pub king_in_suit: PerSuit<u8>,
    /// Whether the hand has the queen of the suit (0 or 1)
    pub queen_in_suit: PerSuit<u8>,
    /// Whether the hand has first-round control of the suit: the ace, or a
    /// void (0 or 1).  Several of these in one number let a bound say "ace
    /// or void", as a cue bid does, with a minimum of 1.
    pub first_round_control: PerSuit<u8>,
    /// Whether the hand has second-round control of the suit: the king or a
    /// singleton, or first-round control (0 or 1)
    pub second_round_control: PerSuit<u8>,
    /// The key cards for Roman Key Card Blackwood with the suit as trumps
    /// (0 to 5): the four aces, and the king of the suit.  Unlike the other
    /// counts of a suit, it counts the whole hand's aces.
    pub keycards: PerSuit<u8>,
}

impl HandValuation {
    /// The highest possible valuation
    pub const MAX: HandValuation = HandValuation {
        hcp: 37,
        lhcp: 37,
        shcp2: 80,
        shcp_in: PerSuit { internal: [40; 4] },
        nltc2: 28,
        aces: 4,
        kings: 4,
        length: PerSuit { internal: [13; 4] },
        hcp_in_suit: PerSuit { internal: [10; 4] },
        hcp_outside_suit: PerSuit { internal: [30; 4] },
        unprotected_in_suit: PerSuit { internal: [2; 4] },
        ace_in_suit: PerSuit { internal: [1; 4] },
        king_in_suit: PerSuit { internal: [1; 4] },
        queen_in_suit: PerSuit { internal: [1; 4] },
        first_round_control: PerSuit { internal: [1; 4] },
        second_round_control: PerSuit { internal: [1; 4] },
        keycards: PerSuit { internal: [5; 4] },
    };
    /// The lowest possible valuation
    pub const MIN: HandValuation = HandValuation {
        hcp: 0,
        lhcp: 0,
        shcp2: 0,
        shcp_in: PerSuit { internal: [0; 4] },
        nltc2: 0,
        aces: 0,
        kings: 0,
        length: PerSuit { internal: [0; 4] },
        hcp_in_suit: PerSuit { internal: [0; 4] },
        hcp_outside_suit: PerSuit { internal: [0; 4] },
        unprotected_in_suit: PerSuit { internal: [0; 4] },
        ace_in_suit: PerSuit { internal: [0; 4] },
        king_in_suit: PerSuit { internal: [0; 4] },
        queen_in_suit: PerSuit { internal: [0; 4] },
        first_round_control: PerSuit { internal: [0; 4] },
        second_round_control: PerSuit { internal: [0; 4] },
        keycards: PerSuit { internal: [0; 4] },
    };
    /// Am I between `min` and `max`, exceeding `max` on no parameter and
    /// exceeded by `min` on none?
    #[inline]
    pub fn within(self, min: HandValuation, max: HandValuation) -> bool {
        !self.exceeds(max) && !min.exceeds(self)
    }
    /// Am I greater than or equal on any parameter?  The suit high card
    /// points in the longest suit compare as whole points, rounded down, so that a bound of 12 holds 12½.
    #[inline]
    pub fn exceeds(self, upper: HandValuation) -> bool {
        self.hcp > upper.hcp
            || self.lhcp > upper.lhcp
            || self.shcp2 / 2 > upper.shcp2 / 2
            || self.shcp_in.exceeds(upper.shcp_in)
            || self.nltc2 > upper.nltc2
            || self.aces > upper.aces
            || self.kings > upper.kings
            || self.length.exceeds(upper.length)
            || self.hcp_in_suit.exceeds(upper.hcp_in_suit)
            || self.hcp_outside_suit.exceeds(upper.hcp_outside_suit)
            || self.unprotected_in_suit.exceeds(upper.unprotected_in_suit)
            || self.ace_in_suit.exceeds(upper.ace_in_suit)
            || self.king_in_suit.exceeds(upper.king_in_suit)
            || self.queen_in_suit.exceeds(upper.queen_in_suit)
            || self.first_round_control.exceeds(upper.first_round_control)
            || self.second_round_control.exceeds(upper.second_round_control)
            || self.keycards.exceeds(upper.keycards)
    }
    /// Is any of the point counts (high card points in any form) above zero?
    #[inline]
    pub fn shows_points(self) -> bool {
        self.hcp > 0 || self.lhcp > 0 || self.shcp2 > 0 || Suit::ALL.iter().any(|&suit| self.shcp_in[suit] > 0)
    }
    /// Min of both
    #[inline]
    pub fn min(self, other: HandValuation) -> HandValuation {
        use std::cmp::min;
        HandValuation {
            hcp: min(self.hcp, other.hcp),
            lhcp: min(self.lhcp, other.lhcp),
            shcp2: min(self.shcp2, other.shcp2),
            shcp_in: self.shcp_in.min_with(other.shcp_in),
            nltc2: min(self.nltc2, other.nltc2),
            aces: min(self.aces, other.aces),
            kings: min(self.kings, other.kings),
            length: self.length.min_with(other.length),
            hcp_in_suit: self.hcp_in_suit.min_with(other.hcp_in_suit),
            hcp_outside_suit: self.hcp_outside_suit.min_with(other.hcp_outside_suit),
            unprotected_in_suit: self.unprotected_in_suit.min_with(other.unprotected_in_suit),
            ace_in_suit: self.ace_in_suit.min_with(other.ace_in_suit),
            king_in_suit: self.king_in_suit.min_with(other.king_in_suit),
            queen_in_suit: self.queen_in_suit.min_with(other.queen_in_suit),
            first_round_control: self.first_round_control.min_with(other.first_round_control),
            second_round_control: self.second_round_control.min_with(other.second_round_control),
            keycards: self.keycards.min_with(other.keycards),
        }
    }
    /// Max of both
    #[inline]
    pub fn max(self, other: HandValuation) -> HandValuation {
        use std::cmp::max;
        HandValuation {
            hcp: max(self.hcp, other.hcp),
            lhcp: max(self.lhcp, other.lhcp),
            shcp2: max(self.shcp2, other.shcp2),
            shcp_in: self.shcp_in.max_with(other.shcp_in),
            nltc2: max(self.nltc2, other.nltc2),
            aces: max(self.aces, other.aces),
            kings: max(self.kings, other.kings),
            length: self.length.max_with(other.length),
            hcp_in_suit: self.hcp_in_suit.max_with(other.hcp_in_suit),
            hcp_outside_suit: self.hcp_outside_suit.max_with(other.hcp_outside_suit),
            unprotected_in_suit: self.unprotected_in_suit.max_with(other.unprotected_in_suit),
            ace_in_suit: self.ace_in_suit.max_with(other.ace_in_suit),
            king_in_suit: self.king_in_suit.max_with(other.king_in_suit),
            queen_in_suit: self.queen_in_suit.max_with(other.queen_in_suit),
            first_round_control: self.first_round_control.max_with(other.first_round_control),
            second_round_control: self.second_round_control.max_with(other.second_round_control),
            keycards: self.keycards.max_with(other.keycards),
        }
    }
    /// Modify self to have hcp
    pub fn with_hcp(mut self, hcp: u8) -> Self {
        self.hcp = hcp;
        self
    }
    /// Modify self to have `shcp` suit high card points in the longest suit,
    /// a whole number of them (`shcp2` is twice that)
    pub fn with_shcp(mut self, shcp: u8) -> Self {
        self.shcp2 = 2 * shcp;
        self
    }

    /// Modify self to have `points` suit high card points in `trumps`
    pub fn with_shcp_in(mut self, trumps: Suit, points: u8) -> Self {
        self.shcp_in[trumps] = points;
        self
    }
    /// The suit high card points in the longest suit, which may end in a
    /// half: `shcp2` halved
    pub fn shcp(self) -> f64 {
        f64::from(self.shcp2) / 2.0
    }
    /// Modify self to have lhcp
    pub fn with_lhcp(mut self, lhcp: u8) -> Self {
        self.lhcp = lhcp;
        self
    }
    /// Modify self to have this many aces
    pub fn with_aces(mut self, aces: u8) -> Self {
        self.aces = aces;
        self
    }
    /// Modify self to have this many kings
    pub fn with_kings(mut self, kings: u8) -> Self {
        self.kings = kings;
        self
    }
}

/// A data type to hold an array of items, one per suit.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct PerSuit<T> {
    internal: [T; 4],
}

/// The suits arranged in a PerSuit data structure.
const PER_SUITS: PerSuit<Suit> = PerSuit {
    internal: [Suit::Clubs, Suit::Diamonds, Suit::Hearts, Suit::Spades],
};

impl<T> PerSuit<T> {
    fn map<U, F: Fn(T) -> U>(self, f: F) -> PerSuit<U> {
        let [c, d, h, s] = self.internal;
        PerSuit {
            internal: [f(c), f(d), f(h), f(s)],
        }
    }
}

impl<T> From<[T; 4]> for PerSuit<T> {
    fn from(internal: [T; 4]) -> Self {
        PerSuit { internal }
    }
}
impl<T> PerSuit<T> {
    /// Create a PerSuit from an array
    pub const fn new(internal: [T; 4]) -> Self {
        PerSuit { internal }
    }
    /// Iterate over each suit
    pub fn iter(&self) -> std::slice::Iter<'_, T> {
        self.internal.iter()
    }
}

impl<T> std::ops::Index<Suit> for PerSuit<T> {
    type Output = T;

    fn index(&self, index: Suit) -> &T {
        &self.internal[index as usize]
    }
}

impl<T> std::ops::IndexMut<Suit> for PerSuit<T> {
    fn index_mut(&mut self, index: Suit) -> &mut T {
        &mut self.internal[index as usize]
    }
}

impl PerSuit<usize> {
    /// add up elements
    pub fn sum(self) -> usize {
        self.internal[0] + self.internal[1] + self.internal[2] + self.internal[3]
    }
}

impl PerSuit<u8> {
    /// add up elements
    pub fn sum(self) -> u8 {
        self.internal[0] + self.internal[1] + self.internal[2] + self.internal[3]
    }
    fn exceeds(self, upper: Self) -> bool {
        self.internal[0] > upper.internal[0]
            || self.internal[1] > upper.internal[1]
            || self.internal[2] > upper.internal[2]
            || self.internal[3] > upper.internal[3]
    }
    fn min_with(self, other: Self) -> Self {
        use std::cmp::min;
        PerSuit {
            internal: [
                min(self.internal[0], other.internal[0]),
                min(self.internal[1], other.internal[1]),
                min(self.internal[2], other.internal[2]),
                min(self.internal[3], other.internal[3]),
            ],
        }
    }
    fn max_with(self, other: Self) -> Self {
        use std::cmp::max;
        PerSuit {
            internal: [
                max(self.internal[0], other.internal[0]),
                max(self.internal[1], other.internal[1]),
                max(self.internal[2], other.internal[2]),
                max(self.internal[3], other.internal[3]),
            ],
        }
    }
}

#[test]
fn exceeds_compares_each_field_with_itself() {
    let upper = HandValuation {
        shcp2: 40,
        lhcp: 10,
        ..HandValuation::MAX
    };
    let lhcp_only = HandValuation {
        shcp2: 30,
        lhcp: 5,
        ..HandValuation::MIN
    };
    assert!(!lhcp_only.exceeds(upper));
    // 20½ is 20 in whole points, so it is within 20.
    assert!(!HandValuation {
        shcp2: 41,
        ..lhcp_only
    }
    .exceeds(upper));
    assert!(HandValuation {
        shcp2: 42,
        ..lhcp_only
    }
    .exceeds(upper));
    assert!(HandValuation {
        lhcp: 11,
        ..lhcp_only
    }
    .exceeds(upper));
    // The lower bound check used by bidding is `min.exceeds(hand)`.
    let lower = HandValuation {
        shcp2: 26,
        ..HandValuation::MIN
    };
    let hand = HandValuation {
        shcp2: 28,
        lhcp: 8,
        ..HandValuation::MIN
    };
    assert!(!lower.exceeds(hand));
    assert!(HandValuation { shcp2: 30, ..lower }.exceeds(hand));
}

#[test]
fn short_suit_points_count_short_suits_at_one_and_a_half_and_half_of_unprotected_honours() {
    // A void 4½ and a singleton 3, with nothing unprotected: 9 + 7½.
    let hand: Cards = "S KQ432 H 5 D A9876 C -".parse().unwrap();
    assert_eq!(16.5, hand.values().shcp());
    // Bounds compare whole points, rounded down: 16½ is within 16.
    assert!(!hand.values().exceeds(HandValuation::MAX.with_shcp(16)));
    assert!(HandValuation::MIN.with_shcp(17).exceeds(hand.values()));
    // A singleton king (2 unprotected) and a doubleton jack (1): 10 - 1½,
    // and 3 for the singleton and 1½ for the doubleton.
    let hand: Cards = "S K H AQ432 D J2 C 98765".parse().unwrap();
    assert_eq!(13.0, hand.values().shcp());
    assert_eq!(26, hand.values().shcp2);
}

#[test]
fn suit_high_card_points_count_no_short_points_in_trumps_and_fewer_with_fewer_trumps() {
    // 17 high card points, all protected, with doubletons in spades and hearts.
    let hand: Cards = "S A2 H 32 D K32 C AKQJ32".parse().unwrap();
    let v = hand.values();
    assert_eq!(20.0, v.shcp());
    // In hearts, with two of them, the spade doubleton counts 1½ less 2.
    assert_eq!(17, v.shcp_in[Suit::Hearts]);
    // In clubs, the longest suit, both doubletons count.
    assert_eq!(20, v.shcp_in[Suit::Clubs]);
    // In diamonds, with three, each doubleton counts ½: 18.
    assert_eq!(18, v.shcp_in[Suit::Diamonds]);
    assert!(!v.exceeds(HandValuation::MAX.with_shcp_in(Suit::Hearts, 17)));
    assert!(v.exceeds(HandValuation::MAX.with_shcp_in(Suit::Hearts, 16)));
    // The king of a doubleton is not protected, so ½ of its 3 points comes
    // off in other suits, but not with its own suit as trumps.
    let hand: Cards = "S K2 H AQ32 D 5432 C 432".parse().unwrap();
    let v = hand.values();
    assert_eq!(1, v.unprotected_in_suit[Suit::Spades]);
    assert_eq!(10, v.shcp_in[Suit::Hearts]);
    assert_eq!(9, v.shcp_in[Suit::Spades]);
}

#[test]
fn controls_and_key_cards_are_counted_by_suit() {
    // Spades: the king and queen, hearts: a singleton, diamonds: the ace, clubs: a void.
    let hand: Cards = "S KQ432 H 5 D A9876 C -".parse().unwrap();
    let v = hand.values();
    assert_eq!(v.ace_in_suit, [0, 1, 0, 0].into());
    assert_eq!(v.king_in_suit, [0, 0, 0, 1].into());
    assert_eq!(v.queen_in_suit, [0, 0, 0, 1].into());
    assert_eq!(v.first_round_control, [1, 1, 0, 0].into());
    assert_eq!(v.second_round_control, [1, 1, 1, 1].into());
    // One ace, and the king of spades only counts with spades as trumps.
    assert_eq!(v.keycards, [1, 1, 1, 2].into());
    // A hand with no controls in a suit it has length in.
    let v = "S J432 H Q32 D 9876 C 5".parse::<Cards>().unwrap().values();
    assert_eq!(v.first_round_control, [0, 0, 0, 0].into());
    assert_eq!(v.second_round_control, [1, 0, 0, 0].into());
    assert_eq!(v.keycards, [0, 0, 0, 0].into());
    // The bounds hold them like any other count.
    let cue = HandValuation { first_round_control: [0, 0, 0, 1].into(), ..HandValuation::MIN };
    assert!(cue.exceeds(hand.values()) && !cue.exceeds("S A432 H 5 D K9876 C -".parse::<Cards>().unwrap().values()));
}
