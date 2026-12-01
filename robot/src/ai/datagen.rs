//! Data for a model of the tricks that any contract takes: deals bid by a
//! bidding table, with every contract they could be played in played out.
//!
//! A deal is bid once, by the table of its system, as the robots bid it.
//! Then each of the twenty contracts that it could end in, a strain and a
//! declarer, is played out by a play model, every seat choosing from what
//! it can see.  So a model can be shown what any seat knows at any point of
//! the auction (its own hand, and what the calls so far show of the others)
//! and asked about any contract, whether anyone bid it or not.
//!
//! The tricks hardly depend on the level, so each strain is played at its
//! game level (3N, four of a major, five of a minor) when it may be, which
//! the play model reads as the tricks that its side needs.  The players know
//! what the real auction showed up to its final contract bid, which the
//! contract's own bid takes the place of (see [`play_auction`]).

use super::*;
use crate::{Bid, GameState, Seat, Seated};
use rand::SeedableRng;

/// The strains in the order that the data lists them: clubs, diamonds,
/// hearts, spades and notrump.
pub const STRAINS: [Option<Suit>; 5] =
    [Some(Suit::Clubs), Some(Suit::Diamonds), Some(Suit::Hearts), Some(Suit::Spades), None];

/// The seats in the order that the data lists them.
pub const SEATS: [Seat; 4] = [Seat::South, Seat::West, Seat::North, Seat::East];

/// The contract that a strain is played in: its game.
pub fn game_in(strain: Option<Suit>) -> Bid {
    match strain {
        None => Bid::NT(3),
        Some(suit @ (Suit::Hearts | Suit::Spades)) => Bid::Suit(4, suit),
        Some(suit) => Bid::Suit(5, suit),
    }
}

/// Whether the auction `bids` is over: four passes, or three after a call.
fn over(bids: &[Bid]) -> bool {
    let passes = bids.iter().rev().take_while(|&&b| b == Bid::Pass).count();
    passes >= 4 || (passes == 3 && bids.len() > 3)
}

/// The auction that `declarer` plays `strain` after, when the table's
/// auction from `dealer` was `bids`: the longest start of `bids`, up to its
/// final contract bid, after which passes bring the turn round to the
/// declarer without ending the auction; then the declarer's bid of the strain
/// at its game level, or at the lowest level that is legal if that is
/// higher; then three passes.  It gives too how many calls the auction
/// starts with from `bids`, the only ones whose meanings the players read
/// (see [`GameState::known_calls`]).  So the players know what the real
/// auction showed, but for its final contract bid, which usually shows
/// little, and perhaps the calls just before it, and nothing from the calls
/// made up to end it.  `None` if no level of the strain can follow any start
/// of the auction.
pub fn play_auction(bids: &[Bid], dealer: Seat, declarer: Seat, strain: Option<Suit>) -> Option<(Vec<Bid>, usize)> {
    let last = bids.iter().rposition(|b| b.is_contract()).unwrap_or(0);
    let at = |level: usize| match strain {
        None => Bid::NT(level),
        Some(suit) => Bid::Suit(level, suit),
    };
    for n in (0..=last).rev() {
        let mut auction = bids[..n].to_vec();
        let passes = (declarer as usize + 4 - (dealer + n) as usize) % 4;
        auction.extend(std::iter::repeat_n(Bid::Pass, passes));
        if over(&auction) {
            continue;
        }
        let game = game_in(strain).level().unwrap();
        if let Some(bid) = (game..=7).map(at).find(|&bid| bid_follows(&auction, bid)) {
            auction.push(bid);
            auction.extend([Bid::Pass; 3]);
            return Some((auction, n));
        }
    }
    None
}

/// Something that plays a contract out the way the best play model plays at a
/// table, as the contest's referee has its players play.
pub struct Player {
    model: fitted_play::contest::Player,
    rng: rand::rngs::StdRng,
    /// A table that gives no call a meaning, for a play with no auction.
    nothing: Convention,
}

impl Player {
    /// A player that plays every seat with the model in the file `model`, which
    /// is a play model's weights in a file named for its shape, as the
    /// contest's players read.  Its hidden cards are scrambled with `seed`.
    pub fn new(model: &str, seed: u64) -> Self {
        Player {
            model: fitted_play::contest::Player::read(model, model, model),
            rng: rand::rngs::StdRng::seed_from_u64(seed),
            nothing: Convention::new(""),
        }
    }

    /// The tricks that `declarer`'s side takes in `strain` (`None` for
    /// notrump) when `hands` are played out after the table of `system` bid
    /// `bids` from `dealer`, as [`play_auction`] makes that auction end in
    /// the contract, or, if it cannot, with no auction but the declarer's bid
    /// of it, read by a table that gives it no meaning.  Before each choice the
    /// cards that the player cannot see are dealt again, so that it uses only
    /// what it may see.
    pub fn tricks(
        &mut self,
        hands: Seated<Cards>,
        system: BiddingSystem,
        dealer: Seat,
        bids: &[Bid],
        declarer: Seat,
        strain: Option<Suit>,
    ) -> usize {
        let table = system.convention();
        let mut game = GameState::<()>::new();
        game.set_system(system);
        let convention: &Convention = match play_auction(bids, dealer, declarer, strain) {
            Some((auction, known)) => {
                (game.dealer, game.bids, game.known_calls) = (dealer, auction, Some(known));
                &table
            }
            None => {
                (game.dealer, game.bids, game.known_calls) = (declarer, vec![game_in(strain), Bid::Pass, Bid::Pass, Bid::Pass], Some(0));
                &self.nothing
            }
        };
        game.hands = hands;
        game.original_hands = hands;
        game.lead = Some(declarer.next());
        while !game.hand_done {
            let mut legal = game.could_be_played();
            let card = if legal.len() == 1 {
                legal.next().unwrap()
            } else {
                let seen = fitted_play::contest::scramble(&game, &mut self.rng);
                let card = self.model.card_by(&seen, convention);
                if legal.contains(card) {
                    card
                } else {
                    legal.next().unwrap()
                }
            };
            game.play(card);
        }
        fitted_play::contest::declarer_tricks(&game)
    }
}

/// A hand written as "S AKQ H 32 D J1098 C -", with a letter for each suit
/// and "10" as "T".
pub fn hand_text(hand: Cards) -> String {
    let mut out = String::new();
    for suit in [Suit::Spades, Suit::Hearts, Suit::Diamonds, Suit::Clubs] {
        let cards = hand.in_suit(suit);
        out.push(suit.latin().to_ascii_uppercase());
        out.push(' ');
        if cards.is_empty() {
            out.push('-');
        }
        for c in cards.rev() {
            out.push(c.rankchar());
        }
        out.push(' ');
    }
    out.pop();
    out
}

/// The hands of the deal of `seed`, seated, and its dealer.
pub fn deal(seed: u64) -> (Seated<Cards>, Seat) {
    let mut rng = rand::rngs::StdRng::seed_from_u64(seed);
    let mut deck = Cards::ALL;
    let mut seated: Seated<Cards> = Seated::new([Cards::EMPTY; 4]);
    let dealer = Seat::from(seed as usize);
    for n in 0..4 {
        seated[dealer + n] = if n < 3 { deck.pick_rng(&mut rng, 13).unwrap() } else { deck };
    }
    (seated, dealer)
}

/// The auction that `table` bids with `hands` from `dealer`, cut short with
/// passes after 60 calls.
pub fn table_auction(table: &Convention, hands: Seated<Cards>, dealer: Seat) -> Vec<Bid> {
    let mut bids: Vec<Bid> = Vec::new();
    while bids.len() < 4 || bids[bids.len() - 3..] != [Bid::Pass, Bid::Pass, Bid::Pass] {
        let bid = if bids.len() >= 60 { Bid::Pass } else { table.bid_for(&bids, &hands[dealer + bids.len()].values()) };
        bids.push(bid);
    }
    bids
}

/// One deal of the data: its seed (which gives the hands and the dealer
/// back), its system, its hands, the auction that the system's table bids,
/// and for each declarer (by its seat's letter) the tricks its side takes in
/// each of [`STRAINS`].
pub fn deal_record(seed: u64, system: BiddingSystem, player: &mut Player) -> serde_json::Value {
    let (hands, dealer) = deal(seed);
    let bids = table_auction(&system.convention(), hands, dealer);
    let mut tricks = serde_json::Map::new();
    for declarer in SEATS {
        let taken: Vec<usize> =
            STRAINS.iter().map(|&strain| player.tricks(hands, system, dealer, &bids, declarer, strain)).collect();
        tricks.insert(declarer.name().to_string(), serde_json::json!(taken));
    }
    serde_json::json!({
        "seed": seed,
        "system": system.slug(),
        "dealer": dealer.name(),
        "hands": {
            "S": hand_text(hands[Seat::South]),
            "W": hand_text(hands[Seat::West]),
            "N": hand_text(hands[Seat::North]),
            "E": hand_text(hands[Seat::East]),
        },
        "auction": bids_string(&bids),
        "tricks": tricks,
    })
}

/// The call that a text such as "P", "X", "XX", "1C" or "3N" writes.
#[cfg(test)]
pub(crate) fn parse_call(text: &str) -> Option<Bid> {
    Some(match text {
        "P" => Bid::Pass,
        "X" => Bid::Double,
        "XX" => Bid::Redouble,
        _ => {
            let level = text.get(..1)?.parse::<usize>().ok()?;
            match text.get(1..)? {
                "N" => Bid::NT(level),
                s => Bid::Suit(level, Suit::ALL.into_iter().find(|suit| s.starts_with(suit.latin().to_ascii_uppercase()))?),
            }
        }
    })
}

/// The seat that a letter names: "S", "W", "N" or "E".
#[cfg(test)]
pub(crate) fn parse_seat(text: &str) -> Option<Seat> {
    SEATS.into_iter().find(|seat| seat.name() == text)
}

/// The system that a slug names (see [`BiddingSystem::slug`]).
#[cfg(test)]
pub(crate) fn parse_system(text: &str) -> Option<BiddingSystem> {
    [BiddingSystem::Sheets, BiddingSystem::Sayc, BiddingSystem::TwoOverOne].into_iter().find(|s| s.slug() == text)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn hands_are_written_with_a_letter_for_each_suit() {
        let hand: Cards = "S AJ82 H - D K C T9".parse().unwrap();
        assert_eq!("S AJ82 H - D K C T9", hand_text(hand));
    }

    #[test]
    fn calls_seats_and_systems_read_back() {
        let bids = [Bid::Pass, Bid::Suit(1, Suit::Hearts), Bid::Double, Bid::Redouble, Bid::NT(3)];
        let read: Vec<Bid> = bids_string(&bids).split(' ').map(|c| parse_call(c).unwrap()).collect();
        assert_eq!(bids.to_vec(), read);
        for seat in SEATS {
            assert_eq!(Some(seat), parse_seat(seat.name()));
        }
        for system in [BiddingSystem::Sheets, BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
            assert_eq!(Some(system), parse_system(system.slug()));
        }
    }

    #[test]
    fn a_contract_is_played_after_the_real_auction_but_its_last_bid() {
        let bids: Vec<Bid> = "1N P 2H P 2S P P P".split(' ').map(|c| parse_call(c).unwrap()).collect();
        let play = |declarer: Seat, strain: Option<Suit>| {
            bids_string(&play_auction(&bids, Seat::South, declarer, strain).unwrap().0)
        };
        // West needs one pass to reach its turn.  North would need two, after
        // which three passes would end the auction, so North bids in place of its 2H.
        assert_eq!("1N P 4H P P P", play(Seat::North, Some(Suit::Hearts)));
        assert_eq!("1N P 2H P P 4S P P P", play(Seat::West, Some(Suit::Spades)));
        assert_eq!("1N P 2H P 3N P P P", play(Seat::South, None));
        // East would need three passes, which would end it, so East bids in place of the last pass.
        assert_eq!("1N P 2H 5C P P P", play(Seat::East, Some(Suit::Clubs)));
        // After a slam, the strain is played at the lowest level that is legal, or not after the auction.
        let slam: Vec<Bid> = "1S P 3S P 4N P 5H P 7N P P P".split(' ').map(|c| parse_call(c).unwrap()).collect();
        assert_eq!("1S P 3S P 4N P 5H P 5S P P P", bids_string(&play_auction(&slam, Seat::South, Seat::South, Some(Suit::Spades)).unwrap().0));
        let passed = [Bid::Pass; 4];
        assert_eq!("P P 3N P P P", bids_string(&play_auction(&passed, Seat::South, Seat::North, None).unwrap().0));
        for auction in [&bids[..], &slam[..], &passed[..]] {
            for declarer in SEATS {
                for strain in STRAINS {
                    if let Some((played, known)) = play_auction(auction, Seat::South, declarer, strain) {
                        // The known calls are the real auction's, before its final contract bid.
                        let final_bid = auction.iter().rposition(|b| b.is_contract()).unwrap_or(0);
                        assert!(known <= final_bid && played[..known] == auction[..known]);
                        for n in 0..played.len() {
                            assert!(bid_follows(&played[..n], played[n]), "{}", bids_string(&played));
                        }
                        assert!(over(&played));
                        let last = played.iter().rposition(|b| b.is_contract()).unwrap();
                        assert_eq!(declarer, Seat::South + last);
                    }
                }
            }
        }
    }

    #[test]
    fn the_table_auction_ends_with_three_passes() {
        let table = BiddingSystem::Sayc.convention();
        for seed in 0..50 {
            let (hands, dealer) = deal(seed);
            let bids = table_auction(&table, hands, dealer);
            assert!(bids.len() >= 4 && bids[bids.len() - 3..] == [Bid::Pass; 3]);
        }
    }

    /// Plays a deal's contracts out with the play model in the file
    /// `BID_DATA_MODEL`.
    #[test]
    #[ignore]
    fn every_contract_is_played() {
        let mut player = Player::new(&std::env::var("BID_DATA_MODEL").unwrap(), 1);
        let record = deal_record(3, BiddingSystem::Sayc, &mut player);
        for seat in SEATS {
            let taken = record["tricks"][seat.name()].as_array().unwrap();
            assert_eq!(5, taken.len());
            // Both sides cannot take most of the tricks in the same strain.
            for (s, t) in taken.iter().enumerate() {
                let theirs = record["tricks"][(seat + 1).name()][s].as_u64().unwrap();
                assert!(t.as_u64().unwrap() + theirs <= 16, "{record}");
            }
        }
    }
}
