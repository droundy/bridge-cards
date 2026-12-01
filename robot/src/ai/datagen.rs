//! Data for teaching a model to bid naturally: one deal, bid and played out
//! with several different auctions.
//!
//! The bidding tables give nearly every call a meaning that partner relies
//! on: openings, responses, conventions.  The exception is the contract that
//! ends the auction, a natural bid that nobody answers.  `final_variants`
//! follows the table until its final contract bid and then changes only the
//! end of the auction: that bid becomes another natural contract bid that is
//! true of the hand by what the table says it shows and that partner may pass,
//! or a pass, perhaps with an overcall after it by the next opponent, or an
//! artificial bid and its answer, such as a Jacoby transfer, become a direct
//! bid of the suit, which changes which hand is dummy.  So one deal ends in
//! several contracts, with the same calls before them.  What a model is shown
//! about partner comes only from the calls before the final contract bid.  `Player` then plays a contract out as the best play
//! model does, so each auction gets the tricks that its declarer takes.
//! Contracts that differ only in level, or in who doubled, are played the
//! same, so a deal's play is done once for each declarer and strain.

use super::*;
use crate::{Bid, GameState, Seat, Seated};
use rand::{Rng, SeedableRng};

/// How the final contract bid of an auction is varied.
#[derive(Clone, Copy, Debug)]
pub struct Fudge {
    /// How many levels above the lowest that is legal a replacement of the
    /// final bid may be at.
    pub spread: usize,
}

impl ConventionalBid {
    /// The fewest cards in `suit` that the calls of the partner of whoever
    /// is to call after `history` promise, by what this table says they mean.
    fn partner_length(&self, history: &[Bid], suit: Suit) -> usize {
        let n = history.len();
        (0..n.saturating_sub(1))
            .rev()
            .step_by(2)
            .filter_map(|i| self.0.refine(&history[..=i]))
            .map(|c| c.bounds().0.length[suit] as usize)
            .max()
            .unwrap_or(0)
    }
}

/// Whether `bid` after `history` is a natural bid that partner may pass and
/// that is true of `hand`: the table has no meaning for it, or a meaning that
/// is not forcing, with bounds that the hand lies within.  A pass always is.
fn natural_and_true(table: &Convention, history: &[Bid], bid: Bid, hand: &HandValuation) -> bool {
    if bid == Bid::Pass {
        return true;
    }
    let mut bids = history.to_vec();
    bids.push(bid);
    table.refine(&bids).is_none_or(|c| {
        let (min, max) = c.bounds();
        c.is_forcing() == Forcing::Passable && !hand.exceeds(max) && !min.exceeds(*hand)
    })
}

/// Calls that follow `history` until the auction is over.
fn finished(mut bids: Vec<Bid>) -> Vec<Bid> {
    while bids.len() < 4 || bids[bids.len() - 3..] != [Bid::Pass, Bid::Pass, Bid::Pass] {
        bids.push(Bid::Pass);
    }
    bids
}

/// How an auction differs from what the table bids.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Kind {
    /// It is the table's own auction.
    Table,
    /// Only the final contract bid is another natural bid, or a pass.
    Final,
    /// The final contract bid, the table's or another, is followed by an
    /// overcall by the opponent on its left that ends the auction.
    Overcall,
    /// The last two calls of the table's auction by one side, an artificial
    /// bid such as a Jacoby transfer and the answer to it, are replaced by a
    /// direct bid of the suit that the answer names, so that the other hand
    /// is declarer.
    Direct,
}

impl Kind {
    /// A name for the data file.
    pub fn name(self) -> &'static str {
        match self {
            Kind::Table => "table",
            Kind::Final => "final",
            Kind::Overcall => "overcall",
            Kind::Direct => "direct",
        }
    }
}

/// The natural contract bids that follow `prefix` and that a hand may make
/// that partner may pass and that are true of the hand by what the table says
/// they show: notrump (except 4N and 5N, which are Blackwood or quantitative),
/// or a suit that the hand has five cards in, or eight with what partner's
/// calls promise.  They are at one of the lowest `spread + 1` legal levels.
fn natural_contracts(bidder: &ConventionalBid, prefix: &[Bid], hand: Cards, spread: usize) -> Vec<Bid> {
    let table: &Convention = &bidder.0;
    let values = hand.values();
    let mut options = Vec::new();
    for strain in std::iter::once(None).chain(Suit::ALL.into_iter().map(Some)) {
        let natural = match strain {
            None => true,
            Some(suit) => {
                hand.in_suit(suit).len() >= 5
                    || hand.in_suit(suit).len() + bidder.partner_length(prefix, suit) >= 8
            }
        };
        let bid_at = |level: usize| match strain {
            None => Bid::NT(level),
            Some(suit) => Bid::Suit(level, suit),
        };
        let Some(lowest) = (1..=7).find(|&level| bid_follows(prefix, bid_at(level))) else {
            continue;
        };
        if natural {
            for level in lowest..=(lowest + spread).min(7) {
                if (strain.is_some() || !matches!(level, 4 | 5))
                    && natural_and_true(table, prefix, bid_at(level), &values)
                {
                    options.push(bid_at(level));
                }
            }
        }
    }
    options
}

/// The auction that `hands` (dealer first) bid with `bidder` by the table, and
/// up to `count - 1` others that differ from it only at its end, in one of
/// three ways (see `Kind`): the final contract bid is another natural bid or a
/// pass, an overcall by the opponent on the left follows it, or an artificial
/// bid and its answer are replaced by a direct bid of the suit.  Every call
/// that is changed or added is natural, may be passed by partner, and is never
/// untrue of its hand by what the table says it shows.  The first auction is
/// the table's own; a deal that is passed out has no other.  Calls before the
/// final contract bid, but not those that are replaced, are the table's.
pub fn final_variants<R: Rng>(
    bidder: &ConventionalBid,
    hands: &[Cards; 4],
    count: usize,
    fudge: Fudge,
    rng: &mut R,
) -> Vec<(Vec<Bid>, Kind)> {
    let table: &Convention = &bidder.0;
    let mut base: Vec<Bid> = Vec::new();
    while base.len() < 4 || base[base.len() - 3..] != [Bid::Pass, Bid::Pass, Bid::Pass] {
        // An auction is cut short rather than go on forever.
        let bid = if base.len() >= 60 {
            Bid::Pass
        } else {
            table.bid_for(&base, &hands[base.len() % 4].values())
        };
        base.push(bid);
    }
    let Some(last) = base.iter().rposition(|b| b.is_contract()) else {
        return vec![(base, Kind::Table)];
    };
    let prefix = &base[..last];
    // What may end the auction after the prefix: the table's final bid, any other
    // natural contract, or a pass that leaves an earlier contract bid to be final.
    let mut enders: Vec<(Vec<Bid>, Bid, Kind)> = Vec::new();
    for bid in natural_contracts(bidder, prefix, hands[last % 4], fudge.spread) {
        enders.push((prefix.to_vec(), bid, if bid == base[last] { Kind::Table } else { Kind::Final }));
    }
    if enders.iter().all(|e| e.1 != base[last]) {
        enders.push((prefix.to_vec(), base[last], Kind::Table));
    }
    if prefix.iter().rposition(|b| b.is_contract()).is_some_and(|i| {
        table.refine(&prefix[..=i]).is_none_or(|c| c.is_forcing() == Forcing::Passable)
    }) {
        enders.push((prefix.to_vec(), Bid::Pass, Kind::Final));
    }
    // An artificial bid by partner and the answer that names the suit: the
    // partner may instead have bid the suit.
    if last >= 2 && base[last - 2].is_contract() {
        let (transfer, answer) = (base[last - 2], base[last]);
        let before = &base[..last - 2];
        let partner = hands[(last - 2) % 4];
        if let (Bid::Suit(level, suit), false) = (answer, transfer.same_suit(answer)) {
            let direct = Bid::Suit(level, suit);
            if partner.in_suit(suit).len() >= 5
                && bid_follows(before, direct)
                && natural_and_true(table, before, direct, &partner.values())
            {
                enders.push((before.to_vec(), direct, Kind::Direct));
            }
        }
    }
    let mut auctions = vec![(base.clone(), Kind::Table)];
    for _ in 0..8 * count {
        if auctions.len() >= count {
            break;
        }
        let (pfx, bid, mut kind) = enders[rng.gen_range(0..enders.len())].clone();
        let mut bids = pfx;
        bids.push(bid);
        // Sometimes the next hand overcalls.
        if bid != Bid::Pass && rng.gen::<f64>() < 0.4 {
            let seat_hand = hands[bids.len() % 4];
            let overcalls = natural_contracts(bidder, &bids, seat_hand, fudge.spread);
            if !overcalls.is_empty() {
                bids.push(overcalls[rng.gen_range(0..overcalls.len())]);
                if kind != Kind::Direct {
                    kind = Kind::Overcall;
                }
            }
        }
        let bids = finished(bids);
        if kind != Kind::Table && !auctions.iter().any(|(a, _)| *a == bids) {
            auctions.push((bids, kind));
        }
    }
    auctions
}

/// The contract that an auction ends in, if it is not passed out.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Contract {
    /// The last bid of a level and a strain.
    pub bid: Bid,
    /// The seat that declares it.
    pub declarer: Seat,
    /// 0 for undoubled, 1 for doubled, 2 for redoubled.
    pub doubled: u8,
}

impl Contract {
    /// Which strain this is, as a letter: S, H, D, C or N.
    pub fn strain(&self) -> char {
        match self.bid {
            Bid::Suit(_, suit) => suit.latin().to_ascii_uppercase(),
            _ => 'N',
        }
    }

    /// This contract written as "4S" or "3N".
    pub fn text(&self) -> String {
        format!("{}{}", self.bid.level().unwrap(), self.strain())
    }
}

/// Something that plays a contract out the way the best play model plays at a
/// table, as the contest's referee has its players play.
pub struct Player {
    game: GameState<()>,
    model: fitted_play::contest::Player,
    rng: rand::rngs::StdRng,
}

impl Player {
    /// A player that plays every seat with the model in the file `model`, which
    /// is a play model's weights in a file named for its shape, as the
    /// contest's players read.  Its hidden cards are scrambled with `seed`.
    pub fn new(system: BiddingSystem, model: &str, seed: u64) -> Self {
        let mut game = GameState::<()>::new();
        game.set_system(system);
        Player {
            game,
            model: fitted_play::contest::Player::read(model, model, model),
            rng: rand::rngs::StdRng::seed_from_u64(seed),
        }
    }

    /// The contract of `bids`, an auction by the dealer `dealer`, or `None`
    /// if everyone passed.
    pub fn contract(&mut self, dealer: Seat, bids: &[Bid]) -> Option<Contract> {
        let game = &mut self.game;
        game.dealer = dealer;
        game.bids = bids.to_vec();
        let declarer = game.find_declarer()?;
        let index = bids.iter().rposition(|b| b.is_contract())?;
        let doubled = if bids[index..].contains(&Bid::Redouble) {
            2
        } else {
            u8::from(bids[index..].contains(&Bid::Double))
        };
        Some(Contract {
            bid: bids[index],
            declarer,
            doubled,
        })
    }

    /// The tricks that the declarer's side takes when `bids`, an auction by
    /// the dealer `dealer`, is played out with `hands`, which are seated.
    /// Before each choice the cards that the player cannot see are dealt
    /// again, so that it uses only what it may see.  `None` if everyone
    /// passed.
    pub fn tricks(&mut self, dealer: Seat, hands: Seated<Cards>, bids: &[Bid]) -> Option<usize> {
        let game = &mut self.game;
        game.redeal();
        game.dealer = dealer;
        game.hands = hands;
        game.original_hands = hands;
        game.bids = bids.to_vec();
        let declarer = game.find_declarer()?;
        game.lead = Some(declarer.next());
        while !game.hand_done {
            let mut legal = game.could_be_played();
            let card = if legal.len() == 1 {
                legal.next().unwrap()
            } else {
                let seen = fitted_play::contest::scramble(game, &mut self.rng);
                let card = self.model.card(&seen);
                if legal.contains(card) {
                    card
                } else {
                    legal.next().unwrap()
                }
            };
            game.play(card);
        }
        Some(fitted_play::contest::declarer_tricks(game))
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

/// What is known about one deal and the several ways it was bid and played.
pub fn deal_record(
    seed: u64,
    system: BiddingSystem,
    auctions: usize,
    fudge: Fudge,
    player: &mut Player,
) -> serde_json::Value {
    use rand::rngs::StdRng;
    let mut rng = StdRng::seed_from_u64(seed);
    let mut deck = Cards::ALL;
    let mut seated: Seated<Cards> = Seated::new([Cards::EMPTY; 4]);
    let dealer = Seat::from(seed as usize);
    // The dealer's hand comes first, then clockwise.
    let mut order = [Cards::EMPTY; 4];
    for (n, hand) in order.iter_mut().enumerate() {
        *hand = if n < 3 {
            deck.pick_rng(&mut rng, 13).unwrap()
        } else {
            deck
        };
        seated[dealer + n] = *hand;
    }
    let bidder = ConventionalBid(system.convention());
    let mut played: std::collections::HashMap<(usize, char), Option<usize>> = Default::default();
    let mut records = Vec::new();
    for (bids, kind) in final_variants(&bidder, &order, auctions, fudge, &mut rng) {
        let contract = player.contract(dealer, &bids);
        let tricks = contract.and_then(|c| {
            *played
                .entry((c.declarer as usize, c.strain()))
                .or_insert_with(|| player.tricks(dealer, seated, &bids))
        });
        records.push(serde_json::json!({
            "auction": bids_string(&bids),
            "contract": contract.map(|c| c.text()),
            "declarer": contract.map(|c| c.declarer.name()),
            "doubled": contract.map(|c| c.doubled),
            "tricks": tricks,
            // The index of the final contract bid, and how the auction differs from the table's.
            "final": bids.iter().rposition(|b| b.is_contract()),
            "kind": kind.name(),
        }));
    }
    serde_json::json!({
        "seed": seed,
        "system": system.slug(),
        "dealer": dealer.name(),
        "hands": {
            "S": hand_text(seated[Seat::South]),
            "W": hand_text(seated[Seat::West]),
            "N": hand_text(seated[Seat::North]),
            "E": hand_text(seated[Seat::East]),
        },
        "auctions": records,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use rand::rngs::StdRng;

    /// The hands of a seeded deal, dealer first, as `seeded_deals` deals them.
    fn hands(seed: u64) -> [Cards; 4] {
        let mut rng = StdRng::seed_from_u64(seed);
        let mut deck = Cards::ALL;
        let mut hands = [Cards::EMPTY; 4];
        for hand in &mut hands[..3] {
            *hand = deck.pick_rng(&mut rng, 13).unwrap();
        }
        hands[3] = deck;
        hands
    }

    #[test]
    fn variants_change_only_the_end_of_the_tables_auction() {
        let table = BiddingSystem::Sayc.convention();
        let bidder = ConventionalBid(table.clone());
        let fudge = Fudge { spread: 3 };
        let mut rng = StdRng::seed_from_u64(7);
        let mut kinds = std::collections::HashMap::<&str, usize>::new();
        for (seed, _, bids) in seeded_deals(table.clone(), 400) {
            let order = hands(seed);
            let auctions = final_variants(&bidder, &order, 6, fudge, &mut rng);
            assert_eq!((bids.clone(), Kind::Table), auctions[0], "seed {seed}");
            let Some(final_bid) = bids.iter().rposition(|b| b.is_contract()) else {
                assert_eq!(1, auctions.len());
                continue;
            };
            for (other, kind) in &auctions[1..] {
                *kinds.entry(kind.name()).or_default() += 1;
                // Legal, and over after three passes.
                assert!(other.len() >= 4 && other[other.len() - 3..] == [Bid::Pass; 3]);
                for n in 0..other.len() {
                    assert!(bid_follows(&other[..n], other[n]), "{}", bids_string(other));
                }
                // The calls before the end are the table's.
                let same = if *kind == Kind::Direct { final_bid - 2 } else { final_bid };
                assert_eq!(bids[..same], other[..same], "{} {}", bids_string(&bids), bids_string(other));
                // And what replaces them is natural and true of the hand.
                let bid = other[same];
                assert!(natural_and_true(&table, &other[..same], bid, &order[same % 4].values()));
            }
        }
        for kind in ["final", "overcall", "direct"] {
            assert!(kinds.get(kind).copied().unwrap_or(0) > 10, "{kinds:?}");
        }
    }

    #[test]
    fn a_suit_with_an_eight_card_fit_is_natural_to_bid() {
        let bidder = ConventionalBid(BiddingSystem::Sayc.convention());
        let hand: Cards = "S 7432 H 982 D 543 C 982".parse().unwrap();
        let history = [Bid::Suit(1, Suit::Hearts), Bid::Pass];
        // Partner's 1H shows five hearts, and the hand has three.
        assert!(bidder.partner_length(&history, Suit::Hearts) >= 5);
        assert!(hand.in_suit(Suit::Hearts).len() + bidder.partner_length(&history, Suit::Hearts) >= 8);
        assert_eq!(0, bidder.partner_length(&[], Suit::Hearts));
    }

    #[test]
    fn rows_are_from_the_final_bidders_seat_and_the_next_opponents() {
        let order = hands(3);
        let record = serde_json::json!({
            "seed": 5,
            "dealer": "S",
            "hands": {
                "S": hand_text(order[0]), "W": hand_text(order[1]),
                "N": hand_text(order[2]), "E": hand_text(order[3]),
            },
            "auctions": [
                // South opens 1N, North transfers, South completes and declares.
                {"auction": "1N P 2H P 2S P P P", "declarer": "S", "tricks": 9, "doubled": 0},
                // North bids spades directly, and declares.
                {"auction": "1N P 2S P P P", "declarer": "N", "tricks": 8, "doubled": 0},
                // West opens and East bids 1H, and West bids spades.
                {"auction": "P 1C P 1H P 1S P P P", "declarer": "W", "tricks": 8, "doubled": 0},
            ],
        });
        let rows = tricks_rows(&BiddingSystem::Sayc.convention(), &record);
        assert_eq!(6, rows.len());
        let (first, defence) = (rows[0], rows[1]);
        // South made the last bid, and opened, with North's calls: 2H.
        assert_eq!((0, 9, 1, 0), (first.perspective, first.tricks, first.declares, first.opener));
        assert_eq!((1, 1, 0), (first.my_calls, first.partner_calls, first.position));
        // The defender to its left, West, sees the whole auction and takes the rest.
        assert_eq!((1, 4, 0), (defence.perspective, defence.tricks, defence.declares));
        assert_eq!(2, defence.opener);
        // The second auction ends with North's bid: North declares and knows only its own hand.
        assert_eq!((0, 1, 0, 1), (rows[2].perspective, rows[2].declares, rows[2].my_calls, rows[2].opener));
        assert_eq!(order[2].values().hcp, rows[2].hcp);
        // In the third, West made the last bid and opened.
        assert_eq!((1, 0, 1, 1), (rows[4].declares, rows[4].opener, rows[4].my_calls, rows[4].partner_calls));
        assert_eq!(order[1].values().hcp, rows[4].hcp);
    }

    #[test]
    fn hands_are_written_with_a_letter_for_each_suit() {
        let hand: Cards = "S AJ82 H - D K C T9".parse().unwrap();
        assert_eq!("S AJ82 H - D K C T9", hand_text(hand));
    }

    /// Plays a contract out with the play model in the file `BID_DATA_MODEL`.
    #[test]
    #[ignore]
    fn the_play_of_a_contract_takes_tricks() {
        let bids = [Bid::NT(1), Bid::Pass, Bid::Pass, Bid::Pass];
        let order = hands(3);
        let hands: Seated<Cards> = [order[0], order[1], order[2], order[3]].into();
        let mut player = Player::new(BiddingSystem::Sheets, &std::env::var("BID_DATA_MODEL").unwrap(), 1);
        let contract = player.contract(Seat::South, &bids).unwrap();
        assert_eq!((contract.declarer, contract.text()), (Seat::South, "1N".to_string()));
        assert!(player.tricks(Seat::South, hands, &bids).unwrap() <= 13);
        assert_eq!(None, player.tricks(Seat::South, hands, &[Bid::Pass; 4]));
    }
}

/// What a model that predicts a side's tricks may know at the moment a seat
/// makes a call: its own hand, and what the calls so far show of the other
/// three hands, as plain counts.  It does not see any hand but its own.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct TricksRow {
    /// 0 for the seat that made the final contract bid, who knows what that
    /// bid was and asks how many tricks its side will take in it, and 1 for
    /// the opponent to its left, who has heard the bid and asks how many
    /// tricks its own side, the defenders, will take.
    pub perspective: u8,
    /// The strain: 0 to 3 for clubs, diamonds, hearts and spades, and 4 for
    /// notrump.
    pub strain: u8,
    /// The tricks that the seat's side took.
    pub tricks: u8,
    /// The seat's high card points, with long-suit points and with dummy
    /// (short-suit) points.
    pub hcp: u8,
    pub lhcp: u8,
    pub shcp: u8,
    /// The seat's length in the trump suit, or in the longest suit at notrump.
    pub length: u8,
    /// The least and most that partner's calls show in high card points, long
    /// points and short points.
    pub p_hcp: (u8, u8),
    pub p_lhcp: (u8, u8),
    pub p_shcp: (u8, u8),
    /// The least and most that partner's calls show in the trump suit, which
    /// is 0 and 13 at notrump.
    pub p_length: (u8, u8),
    /// The level of the contract, and whether it was doubled.
    pub level: u8,
    pub doubled: u8,
    /// Who opened (0 the seat, 1 its partner, 2 an opponent, 3 nobody), and
    /// how many calls other than passes the seat and its partner have made (at
    /// most 3 each), and how many seats after the dealer the seat sits.
    pub opener: u8,
    pub my_calls: u8,
    pub partner_calls: u8,
    pub position: u8,
    /// Whether the seat is the declarer, which it is if it bid the strain first
    /// of its side (always 0 for the opponent).
    pub declares: u8,
    /// Short-suit points (3 for a void, 2 for a singleton, 1 for a doubleton)
    /// in the suits other than trumps: the seat's, and the least and most that
    /// partner's calls show.
    pub short: u8,
    pub p_short: (u8, u8),
    /// What the two opponents' calls show between them: the least high card
    /// points, the most (at most 40), the least cards in the trump suit (0
    /// at notrump), and the most cards that they are known to have in one
    /// suit other than trumps.
    pub opp_hcp: (u8, u8),
    pub opp_trumps: u8,
    pub opp_fit: u8,
    /// Which auction of the deal this was.
    pub auction: u8,
    /// The deal's seed.
    pub seed: u32,
}

impl TricksRow {
    /// How many bytes `to_bytes` writes.
    pub const BYTES: usize = 36;

    /// The row as bytes, in the order of its fields, with the auction number
    /// in the top byte of the last four, which hold the low 24 bits of the
    /// seed, little endian, and three bytes of nothing before them.
    pub fn to_bytes(&self) -> [u8; Self::BYTES] {
        let mut out = [0u8; Self::BYTES];
        out[..29].copy_from_slice(&[
            self.perspective,
            self.strain,
            self.tricks,
            self.hcp,
            self.lhcp,
            self.shcp,
            self.length,
            self.p_hcp.0,
            self.p_hcp.1,
            self.p_lhcp.0,
            self.p_lhcp.1,
            self.p_shcp.0,
            self.p_shcp.1,
            self.p_length.0,
            self.p_length.1,
            self.level,
            self.doubled,
            self.opener,
            self.my_calls,
            self.partner_calls,
            self.position,
            self.declares,
            self.short,
            self.p_short.0,
            self.p_short.1,
            self.opp_hcp.0,
            self.opp_hcp.1,
            self.opp_trumps,
            self.opp_fit,
        ]);
        let word = (self.seed & 0x00ff_ffff) | (u32::from(self.auction) << 24);
        out[32..].copy_from_slice(&word.to_le_bytes());
        out
    }
}

/// The call that a text such as "P", "X", "XX", "1C" or "3N" writes.
fn parse_call(text: &str) -> Option<Bid> {
    Some(match text {
        "P" => Bid::Pass,
        "X" => Bid::Double,
        "XX" => Bid::Redouble,
        _ => {
            let level = text.get(..1)?.parse::<usize>().ok()?;
            match text.get(1..)? {
                "N" => Bid::NT(level),
                s => Bid::Suit(
                    level,
                    Suit::ALL.into_iter().find(|suit| s.starts_with(suit.latin().to_ascii_uppercase()))?,
                ),
            }
        }
    })
}

/// The seat that a letter names: "S", "W", "N" or "E".
fn parse_seat(text: &str) -> Option<Seat> {
    [Seat::South, Seat::West, Seat::North, Seat::East]
        .into_iter()
        .find(|seat| seat.name() == text)
}

/// The row for `seat`, who has `hand` and sees the calls `history` by the
/// dealer `dealer`, when the final contract is `contract`, bid by the bidder
/// and declared by `declarer` and its side took `tricks` of the declaring
/// side's tricks.  `perspective` is 0 for the bidder and 1 for the opponent to
/// its left.
#[expect(clippy::too_many_arguments, reason = "each argument is a different piece of the row")]
fn row_for(
    table: &Convention,
    dealer: Seat,
    history: &[Bid],
    seat: Seat,
    hand: Cards,
    contract: Bid,
    declarer: Seat,
    tricks: u8,
    perspective: u8,
    doubled: u8,
) -> TricksRow {
    let value = hand.values();
    let trump = match contract {
        Bid::Suit(_, suit) => Some(suit),
        _ => None,
    };
    let partner = seat + 2;
    let shown = |who: Seat| {
        let first = (who as usize + 4 - dealer as usize) % 4;
        table.shown_bounds(history, (history.len() + 4 - first) % 4)
    };
    let (min, max) = shown(partner);
    let calls_by = |who: Seat| {
        history
            .iter()
            .enumerate()
            .filter(|&(i, &b)| dealer + i == who && b != Bid::Pass)
            .count()
            .min(3) as u8
    };
    let opener = match history.iter().position(|&b| b != Bid::Pass) {
        None => 3,
        Some(i) if dealer + i == seat => 0,
        Some(i) if dealer + i == partner => 1,
        Some(_) => 2,
    };
    // Short-suit points in the side suits, and what the calls show of partner's: the
    // points that its longest possible suits still leave (least), and that its
    // shortest possible suits give (most).
    let points = |length: u8| 3u8.saturating_sub(length).min(3);
    let side = |suit: Suit| Some(suit) != trump;
    let sides = || Suit::ALL.into_iter().filter(|&s| side(s));
    let short = sides().map(|s| points(value.length[s])).sum();
    let least = sides().map(|s| points(max.length[s])).sum();
    let most = sides().map(|s| points(min.length[s])).sum();
    let ((lmin, lmax), (rmin, rmax)) = (shown(seat + 1), shown(seat + 3));
    let own = match trump {
        Some(suit) => value.length[suit],
        None => Suit::ALL.into_iter().map(|s| value.length[s]).max().unwrap(),
    };
    TricksRow {
        perspective,
        strain: trump.map_or(4, |suit| suit as u8),
        tricks,
        hcp: value.hcp,
        lhcp: value.lhcp,
        shcp: value.shcp,
        length: own,
        p_hcp: (min.hcp, max.hcp),
        p_lhcp: (min.lhcp, max.lhcp),
        p_shcp: (min.shcp, max.shcp),
        p_length: trump.map_or((0, 13), |suit| (min.length[suit], max.length[suit])),
        level: contract.level().unwrap() as u8,
        doubled,
        opener,
        my_calls: calls_by(seat),
        partner_calls: calls_by(partner),
        position: ((seat as usize + 4 - dealer as usize) % 4) as u8,
        declares: u8::from(perspective == 0 && seat == declarer),
        short,
        p_short: (least, most),
        opp_hcp: (lmin.hcp.saturating_add(rmin.hcp).min(40), lmax.hcp.saturating_add(rmax.hcp).min(40)),
        opp_trumps: trump.map_or(0, |suit| (lmin.length[suit] + rmin.length[suit]).min(13)),
        opp_fit: sides().map(|suit| (lmin.length[suit] + rmin.length[suit]).min(13)).max().unwrap_or(0),
        auction: 0,
        seed: 0,
    }
}

/// Two rows for each auction of `record`, a deal as `deal_record` writes it,
/// that was played, by what `table` says that the calls show.  The first is
/// the seat that made the final contract bid, who has only the calls before
/// it to go by; the second is the opponent to its left, who has heard it, and
/// whose side's tricks are the declaring side's from 13.  The seeds of
/// records must be below 2^24.
pub fn tricks_rows(table: &Convention, record: &serde_json::Value) -> Vec<TricksRow> {
    let Some(dealer) = record["dealer"].as_str().and_then(parse_seat) else {
        return Vec::new();
    };
    let seed = record["seed"].as_u64().unwrap_or(0) as u32;
    let mut rows = Vec::new();
    for (index, auction) in record["auctions"].as_array().into_iter().flatten().enumerate() {
        let (Some(text), Some(declarer), Some(tricks)) = (
            auction["auction"].as_str(),
            auction["declarer"].as_str().and_then(parse_seat),
            auction["tricks"].as_u64(),
        ) else {
            continue;
        };
        let bids: Option<Vec<Bid>> = text.split(' ').map(parse_call).collect();
        let Some(bids) = bids else { continue };
        let Some(last) = bids.iter().rposition(|b| b.is_contract()) else {
            continue;
        };
        let bidder = dealer + last;
        // The side that bid last declares it.
        if declarer != bidder && declarer != bidder + 2 {
            continue;
        }
        let hand = |seat: Seat| record["hands"][seat.name()].as_str().and_then(|h| h.parse::<Cards>().ok());
        let (Some(mine), Some(next)) = (hand(bidder), hand(bidder + 1)) else {
            continue;
        };
        let doubled = auction["doubled"].as_u64().unwrap_or(0) as u8;
        let tricks = tricks as u8;
        let mut one = row_for(table, dealer, &bids[..last], bidder, mine, bids[last], declarer, tricks, 0, doubled);
        let mut two = row_for(table, dealer, &bids[..=last], bidder + 1, next, bids[last], declarer, 13 - tricks, 1, doubled);
        for row in [&mut one, &mut two] {
            row.auction = index as u8;
            row.seed = seed;
        }
        rows.push(one);
        rows.push(two);
    }
    rows
}
