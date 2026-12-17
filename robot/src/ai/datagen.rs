//! Data for the points formula ([`super::points_formula`]) to be fitted to
//! and scored on: deals bid by a bidding table, with every contract they
//! could be played in played out.
//!
//! A deal is bid once, by the table of its system, as the robots bid it.
//! Then each of the twenty contracts that it could end in, a strain and a
//! declarer, is played out by a play model, every seat choosing from what
//! it can see.  So a formula can be shown what any seat knows at any point of
//! the auction (its own hand, and what the calls so far show of the others)
//! and asked about any contract, whether anyone bid it or not.
//!
//! Each strain is played at its game level (3N, four of a major, five of a
//! minor) when it may be.  The play model learned to take the most tricks,
//! whatever the contract, and reads the level only as one of its inputs; a
//! contract played at the lowest level that is legal takes 0.005 tricks
//! fewer (see `play_at_game_and_at_the_lowest_level`).  The players know
//! what the real auction showed up to its final contract bid, which the
//! contract's own bid takes the place of (see [`play_auction`]).
//!
//! Or, with [`Player::after_the_lead`], only the opening lead is chosen by
//! the play model, and the tricks are those of best play by everyone after
//! it, double dummy.  Experts' play falls short of that by much the same in
//! every strain (0.20 tricks at notrump and 0.15 in suits, in Richard
//! Pavlicek's study of 77,406 contracts from championship matches,
//! rpbridge.net/8j45.htm), and the play model's opening leads cost about
//! what experts' do, while its play after the lead favours the declarer at
//! notrump and the defence in suits more than experts' does.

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
pub(crate) fn game_in(strain: Option<Suit>) -> Bid {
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
    /// Whether only the opening lead is played, and the rest is best play
    /// double dummy.
    double_dummy: bool,
}

impl Player {
    /// A player that plays every seat with the model in the file `model`, which
    /// is a play model's weights in a file named for its shape, as the
    /// contest's players read.  Its hidden cards are scrambled with `seed`,
    /// or, in [`deal_record`], with the deal's own seed.
    pub fn new(model: &str, seed: u64) -> Self {
        Player {
            model: fitted_play::contest::Player::read(model, model, model),
            rng: rand::rngs::StdRng::seed_from_u64(seed),
            nothing: Convention::new(""),
            double_dummy: false,
        }
    }

    /// This player, but one that plays only the opening lead and gives the
    /// tricks of best play by everyone after it, double dummy.
    pub fn after_the_lead(self) -> Self {
        Player { double_dummy: true, ..self }
    }

    /// The tricks that `declarer`'s side takes in `strain` (`None` for
    /// notrump) when `hands` are played out after the table of `system` bid
    /// `bids` from `dealer`, as [`play_auction`] makes that auction end in
    /// the contract, or, if it cannot, with no auction but the declarer's bid
    /// of it, read by a table that gives it no meaning.  Before each choice the
    /// cards that the player cannot see are dealt again, so that it uses only
    /// what it may see.  Or, [`Player::after_the_lead`], only the opening
    /// lead is chosen so, and the rest is best play double dummy.
    pub fn tricks(
        &mut self,
        hands: Seated<Cards>,
        system: BiddingSystem,
        dealer: Seat,
        bids: &[Bid],
        declarer: Seat,
        strain: Option<Suit>,
    ) -> usize {
        if self.double_dummy {
            let lead = self.opening_lead(hands, system, dealer, bids, declarer, strain);
            after_the_lead(hands, declarer, lead, &mut bridge_solver::DoubleDummy::new(strain))
        } else {
            let (mut game, by_the_table) = Self::game(hands, system, dealer, bids, declarer, strain);
            let table = system.convention();
            let convention = if by_the_table { &table } else { &self.nothing };
            Self::play_out(&self.model, &mut self.rng, &mut game, convention)
        }
    }

    /// The opening lead that the player chooses against `declarer`'s contract
    /// in `strain`, as [`Player::tricks`] sets it up.
    fn opening_lead(
        &mut self,
        hands: Seated<Cards>,
        system: BiddingSystem,
        dealer: Seat,
        bids: &[Bid],
        declarer: Seat,
        strain: Option<Suit>,
    ) -> Card {
        let (game, by_the_table) = Self::game(hands, system, dealer, bids, declarer, strain);
        let table = system.convention();
        let convention = if by_the_table { &table } else { &self.nothing };
        Self::choose(&self.model, &mut self.rng, &game, convention)
    }

    /// The game of [`Player::tricks`] at its opening lead, and whether its
    /// calls are read by the table of `system` (or else by one that gives
    /// them no meaning).
    fn game(
        hands: Seated<Cards>,
        system: BiddingSystem,
        dealer: Seat,
        bids: &[Bid],
        declarer: Seat,
        strain: Option<Suit>,
    ) -> (GameState<()>, bool) {
        let mut game = GameState::<()>::new();
        game.set_system(system);
        let by_the_table = match play_auction(bids, dealer, declarer, strain) {
            Some((auction, known)) => {
                (game.dealer, game.bids, game.known_calls) = (dealer, auction, Some(known));
                true
            }
            None => {
                (game.dealer, game.bids, game.known_calls) = (declarer, vec![game_in(strain), Bid::Pass, Bid::Pass, Bid::Pass], Some(0));
                false
            }
        };
        game.hands = hands;
        game.original_hands = hands;
        game.lead = Some(declarer.next());
        (game, by_the_table)
    }

    /// The card that `model` plays next in `game`, the calls read by
    /// `convention` and the hidden cards scrambled with `rng`.
    fn choose(
        model: &fitted_play::contest::Player,
        rng: &mut rand::rngs::StdRng,
        game: &GameState<()>,
        convention: &Convention,
    ) -> Card {
        let mut legal = game.could_be_played();
        if legal.len() == 1 {
            legal.next().unwrap()
        } else {
            let seen = fitted_play::contest::scramble(game, rng);
            let card = model.card_by(&seen, convention);
            if legal.contains(card) {
                card
            } else {
                legal.next().unwrap()
            }
        }
    }

    /// Plays `game` out from its opening lead with `model` in every seat, the
    /// calls read by `convention` and the hidden cards scrambled with `rng`,
    /// and gives the tricks that the declarer's side took.
    fn play_out(
        model: &fitted_play::contest::Player,
        rng: &mut rand::rngs::StdRng,
        game: &mut GameState<()>,
        convention: &Convention,
    ) -> usize {
        while !game.hand_done {
            let card = Self::choose(model, rng, game, convention);
            game.play(card);
        }
        game.declarer_tricks().expect("a contract to play")
    }
}

/// The tricks that `declarer`'s side takes with best play by everyone after
/// the opening lead `lead`, by a `solver` of the contract's strain.
fn after_the_lead(hands: Seated<Cards>, declarer: Seat, lead: Card, solver: &mut bridge_solver::DoubleDummy) -> usize {
    let leader = declarer.next();
    13 - solver.tricks_after(std::array::from_fn(|n| hands[leader + n]), &[lead])
}

/// `record`, a deal of the data, with its tricks solved again by best play of
/// everyone from before the opening lead, which defence that is meant to be
/// good, as against a slam, needs: no opening lead is chosen.  The seats
/// solved are those that the record has tricks for.
pub fn resolve_record(mut record: serde_json::Value) -> serde_json::Value {
    let hands: [Cards; 4] = SEATS.map(|seat| {
        let hand = record["hands"][seat.name()].as_str().expect("a hand for each seat");
        hand.parse().unwrap_or_else(|_| panic!("no hand {hand}"))
    });
    let hands = Seated::new(hands);
    let declarers: Vec<Seat> = SEATS.into_iter().filter(|seat| record["tricks"].get(seat.name()).is_some()).collect();
    let mut taken = vec![[0; STRAINS.len()]; declarers.len()];
    // One strain at a time, as in `record`, for the solver's memory's sake.
    for (s, &strain) in STRAINS.iter().enumerate() {
        let mut solver = bridge_solver::DoubleDummy::new(strain);
        for (d, &declarer) in declarers.iter().enumerate() {
            // The tricks that the record has are usually close.
            let guess = record["tricks"][declarer.name()][s].as_u64().expect("tricks in each strain") as usize;
            taken[d][s] = before_the_lead(hands, declarer, guess, &mut solver);
        }
    }
    for (declarer, taken) in declarers.iter().zip(taken) {
        record["tricks"][declarer.name()] = serde_json::json!(taken);
    }
    record["scored"] = serde_json::json!("double dummy");
    record
}

/// The tricks that `declarer`'s side takes with best play by everyone, the
/// opening lead too, by a `solver` of the contract's strain, which is quicker
/// the closer `guess` is to them.
fn before_the_lead(hands: Seated<Cards>, declarer: Seat, guess: usize, solver: &mut bridge_solver::DoubleDummy) -> usize {
    let leader = declarer.next();
    13 - solver.tricks_near(std::array::from_fn(|n| hands[leader + n]), 13 - guess.min(13))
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

/// How strong two hands are for a slam, the yardstick by which slam data
/// ([`slam_range`]) choose deals: their high-card points, and one more when
/// they have a fit (eight cards or more in a suit), two more when one hand
/// also has a singleton in another suit, or five more when it has a void.
/// In the published data, the tricks of best play after the robot's opening
/// lead make a small slam about half the time at a strength of 29, whatever
/// the shape, and a grand slam at about 33.
pub fn slam_strength(a: Cards, b: Cards) -> usize {
    let fits = Suit::ALL.into_iter().filter(|&trumps| (a + b).in_suit(trumps).len() >= 8);
    let shortest = fits
        .flat_map(|trumps| Suit::ALL.into_iter().filter(move |&s| s != trumps))
        .map(|s| a.in_suit(s).len().min(b.in_suit(s).len()))
        .min();
    let shape = match shortest {
        None => 0,
        Some(0) => 5,
        Some(1) => 2,
        Some(_) => 1,
    };
    a.high_card_points() + b.high_card_points() + shape
}

/// The weakest side ([`slam_strength`]) that slam data choose.
pub const SLAM_WEAKEST: usize = 26;

/// The weakest side ([`slam_strength`]) that slam data always choose.
pub const SLAM_ALWAYS: usize = 33;

/// The chance that slam data choose a deal whose strong side has `strength`
/// ([`slam_strength`]): none below [`SLAM_WEAKEST`], always from
/// [`SLAM_ALWAYS`], and in between 1.45 to the power of the strength less
/// [`SLAM_ALWAYS`].  Each point of strength is about 1.45 times as common as
/// the next, so this chooses about as many deals of each strength from 26
/// to 33, where the published data have most of the weaker ones and few of
/// the stronger, and about one seed in ten.
pub fn slam_chance(strength: usize) -> f64 {
    if strength < SLAM_WEAKEST {
        0.0
    } else {
        1.45f64.powi(strength.min(SLAM_ALWAYS) as i32 - SLAM_ALWAYS as i32)
    }
}

/// The side of `hands` that is in slam range, as its two seats, with the
/// chance that slam data choose it ([`slam_chance`]): the stronger side by
/// [`slam_strength`], if it is at least [`SLAM_WEAKEST`].  It looks at the
/// hands alone, never at the tricks they take, so that data chosen by it give
/// the chance of the tricks given the hands without bias.
pub fn slam_range(hands: Seated<Cards>) -> Option<([Seat; 2], f64)> {
    let strength = |[a, b]: [Seat; 2]| slam_strength(hands[a], hands[b]);
    let side = [[Seat::South, Seat::North], [Seat::West, Seat::East]].into_iter().max_by_key(|&side| strength(side))?;
    let chance = slam_chance(strength(side));
    (chance > 0.0).then_some((side, chance))
}

/// The auction that `table` bids with `hands` from `dealer`, cut short with
/// passes after 60 calls.
pub fn table_auction(table: &Convention, hands: Seated<Cards>, dealer: Seat) -> Vec<Bid> {
    let mut bids: Vec<Bid> = Vec::new();
    while bids.len() < 4 || bids[bids.len() - 3..] != [Bid::Pass, Bid::Pass, Bid::Pass] {
        let bid = if bids.len() >= 60 { Bid::Pass } else { table.bid_for(&bids, &hands[dealer + bids.len()].into()) };
        bids.push(bid);
    }
    bids
}

/// One deal of the data: its seed (which gives the hands and the dealer
/// back), its system, its hands, the auction that the system's table bids,
/// and for each declarer (by its seat's letter) the tricks its side takes in
/// each of [`STRAINS`], and how they were scored: `"played"` out by the
/// play model, or `"double dummy after the lead"`.
pub fn deal_record(seed: u64, system: BiddingSystem, player: &mut Player) -> serde_json::Value {
    record(seed, system, player, &SEATS)
}

/// The record of the deal of `seed` as [`deal_record`] writes it, if slam
/// data choose the deal ([`slam_range`], by a number drawn from the seed),
/// with the tricks of only the strong side's two declarers, `"selected":
/// "slam range"` to say that the deal was chosen, and the `"chance"` that it
/// was.  Such data are not a sample of all deals, but the tricks that each
/// deal's hands take are as unbiased as in any other, and weighing each deal
/// by one over its chance gives back the mix of all deals.
pub fn slam_record(seed: u64, system: BiddingSystem, player: &mut Player) -> Option<serde_json::Value> {
    use rand::Rng;
    let (side, chance) = slam_range(deal(seed).0)?;
    // A stream of its own, so that the draw is not the deal's.
    if rand::rngs::StdRng::seed_from_u64(seed ^ 0x51a3_c0de_51a3_c0de).gen::<f64>() >= chance {
        return None;
    }
    let mut record = record(seed, system, player, &side);
    record["selected"] = serde_json::json!("slam range");
    record["chance"] = serde_json::json!(chance);
    Some(record)
}

/// The record of [`deal_record`], with the tricks of `declarers` only.
fn record(seed: u64, system: BiddingSystem, player: &mut Player, declarers: &[Seat]) -> serde_json::Value {
    // The same seed gives the same record, whichever thread makes it.
    player.rng = rand::rngs::StdRng::seed_from_u64(seed);
    let (hands, dealer) = deal(seed);
    let bids = table_auction(&system.convention(), hands, dealer);
    let mut tricks = serde_json::Map::new();
    if player.double_dummy {
        // All the leads are chosen first, in the same order as the contracts
        // are played out, so that the random numbers are drawn as they are
        // there.  Then one strain is solved at a time, for all four of its
        // declarers, so that only one solver's table of the deal's positions
        // is kept at once.  Some deals' tables take hundreds of megabytes.
        let leads: Vec<Vec<Card>> = declarers
            .iter()
            .map(|&declarer| STRAINS.iter().map(|&strain| player.opening_lead(hands, system, dealer, &bids, declarer, strain)).collect())
            .collect();
        let mut taken = vec![vec![0; STRAINS.len()]; declarers.len()];
        for (s, &strain) in STRAINS.iter().enumerate() {
            let mut solver = bridge_solver::DoubleDummy::new(strain);
            for (d, &declarer) in declarers.iter().enumerate() {
                taken[d][s] = after_the_lead(hands, declarer, leads[d][s], &mut solver);
            }
        }
        for (declarer, taken) in declarers.iter().zip(taken) {
            tricks.insert(declarer.name().to_string(), serde_json::json!(taken));
        }
    } else {
        for &declarer in declarers {
            let taken: Vec<usize> =
                STRAINS.iter().map(|&strain| player.tricks(hands, system, dealer, &bids, declarer, strain)).collect();
            tricks.insert(declarer.name().to_string(), serde_json::json!(taken));
        }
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
        "scored": if player.double_dummy { "double dummy after the lead" } else { "played" },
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

/// A deal of the data, as the tests read it: its seed, system and dealer,
/// the auction its system's table bid, the four hands, and the tricks that
/// each seat takes as declarer, by [`STRAINS`].
#[cfg(test)]
#[derive(serde::Deserialize)]
pub(crate) struct Record {
    pub seed: u64,
    #[serde(deserialize_with = "read::system")]
    pub system: BiddingSystem,
    #[serde(deserialize_with = "read::seat")]
    pub dealer: Seat,
    #[serde(deserialize_with = "read::calls")]
    pub auction: Vec<Bid>,
    #[serde(deserialize_with = "read::hands")]
    pub hands: Seated<Cards>,
    /// The tricks that each seat takes as declarer, by [`STRAINS`], for the
    /// seats that were solved: all four, or the strong side's two in a deal
    /// of slam data.
    #[serde(rename = "tricks", deserialize_with = "read::solved")]
    pub declared: Seated<Option<[u8; 5]>>,
    /// The chance that slam data chose the deal ([`slam_record`]), if it
    /// was chosen so.
    #[serde(default)]
    pub chance: Option<f64>,
}

#[cfg(test)]
impl Record {
    /// The tricks that `seat` takes as declarer in each of [`STRAINS`], if
    /// it was solved.
    pub fn solved(&self, seat: Seat) -> Option<&[u8; 5]> {
        self.declared[seat].as_ref()
    }

    /// [`Record::solved`], for the code that reads data of all four seats.
    pub fn tricks(&self, seat: Seat) -> &[u8; 5] {
        self.solved(seat).expect("this deal has only some seats' tricks (slam data)")
    }

    /// How much the deal counts for the mix of all deals: one over the
    /// chance that slam data chose it, or 1 for a deal that was not chosen.
    pub fn weight(&self) -> f64 {
        self.chance.map_or(1.0, |chance| 1.0 / chance)
    }

    /// Whether the deal is one of the test deals, those that nothing is
    /// fitted to: seed 0 mod 5.
    pub fn is_test(&self) -> bool {
        self.seed.is_multiple_of(5)
    }

    /// Whether the deal is one of the training deals, seed 2 to 4 mod 5;
    /// 1 mod 5 is kept for validation.
    pub fn is_training(&self) -> bool {
        self.seed % 5 >= 2
    }
}

/// Every deal of the files that `TRICKS_DATA` names, separated by commas,
/// in order (a file whose name ends in `.gz` is gzipped), or when it is not
/// set, of the published data ([`published_records`]).
#[cfg(test)]
pub(crate) fn records() -> Vec<Record> {
    let Ok(paths) = std::env::var("TRICKS_DATA") else {
        println!("TRICKS_DATA is not set, so reading the published data");
        return published_records();
    };
    records_in(&paths)
}

/// Every deal of the files that `paths` names, separated by commas, in order.
/// A file name may have one `*` in its last part, standing for any text, as
/// in `target/slam-data/full-*.jsonl`, for all the files of that directory
/// that match, in the order of their names.  It panics if a name matches no
/// file, or if there are no names, so that a mistyped one is not taken for
/// data with no deals.
#[cfg(test)]
pub(crate) fn records_in(paths: &str) -> Vec<Record> {
    let mut files = Vec::new();
    for path in paths.split(',').map(str::trim).filter(|path| !path.is_empty()) {
        let (dir, name) = path.rsplit_once('/').unwrap_or((".", path));
        match name.split_once('*') {
            None => files.push(path.to_string()),
            Some((prefix, suffix)) => {
                let mut found: Vec<String> = std::fs::read_dir(dir)
                    .unwrap_or_else(|e| panic!("{dir}: {e}"))
                    .filter_map(|entry| entry.ok()?.file_name().into_string().ok())
                    .filter(|file| file.len() >= prefix.len() + suffix.len() && file.starts_with(prefix) && file.ends_with(suffix))
                    .map(|file| format!("{dir}/{file}"))
                    .collect();
                assert!(!found.is_empty(), "no file matches {path}");
                found.sort();
                files.extend(found);
            }
        }
    }
    assert!(!files.is_empty(), "no data files in {paths:?}");
    let texts: Vec<String> = files
        .iter()
        .map(|path| {
            let bytes = std::fs::read(path).unwrap_or_else(|e| panic!("{path}: {e}"));
            if path.ends_with(".gz") { gunzip(&bytes) } else { String::from_utf8(bytes).unwrap() }
        })
        .collect();
    records_of(&texts.join("\n"))
}

/// The deals of `text`, each a deal's JSON on a line, in order.
#[cfg(test)]
fn records_of(text: &str) -> Vec<Record> {
    use rayon::prelude::*;
    let lines: Vec<&str> = text.lines().filter(|line| !line.trim().is_empty()).collect();
    lines.par_iter().map(|line| serde_json::from_str(line).unwrap()).collect()
}

/// The text of the gzipped `bytes`.
#[cfg(test)]
fn gunzip(bytes: &[u8]) -> String {
    use std::io::Read;
    let mut text = String::new();
    flate2::read::GzDecoder::new(bytes).read_to_string(&mut text).unwrap();
    text
}

/// Where the published data is: 100,000 deals (seeds 0 to 99,999) bid by
/// their systems' tables, with the tricks of every contract double dummy
/// after the robot's opening lead, as `bid-data --double-dummy` writes them.
#[cfg(test)]
const PUBLISHED: &str = "https://github.com/droundy/bridge-cards/releases/download/tricks-data/dd-lead-100k.jsonl.gz";

/// The SHA-256 of the file at [`PUBLISHED`].
#[cfg(test)]
const PUBLISHED_SHA256: &str = "f9e6f25a24e8a70ea0304184cd757f91876c306dfb94893644d3865670f4c0ab";

/// Where 5,000 of the deals of [`PUBLISHED`] (seeds 0 to 99,999 but those 1
/// mod 5, the first 5,000 of them) are with their tricks solved again from
/// before the opening lead, as `bid-data --resolve` writes them: best play by
/// everyone, with no lead chosen.  The count for slams is fitted to them.
#[cfg(test)]
const PUBLISHED_BEST_LEAD: &str = "https://github.com/droundy/bridge-cards/releases/download/tricks-data/dd-best-lead-5k.jsonl.gz";

/// The SHA-256 of the file at [`PUBLISHED_BEST_LEAD`].
#[cfg(test)]
const PUBLISHED_BEST_LEAD_SHA256: &str = "14bfe2e5d8691e66ac6decf64c99743becc20f1fb9193ad743b59ee32be13c3e";

/// The deals of the published data ([`PUBLISHED`]).
#[cfg(test)]
pub(crate) fn published_records() -> Vec<Record> {
    downloaded_records(PUBLISHED, PUBLISHED_SHA256)
}

/// The deals of [`PUBLISHED_BEST_LEAD`].
#[cfg(test)]
pub(crate) fn best_lead_records() -> Vec<Record> {
    downloaded_records(PUBLISHED_BEST_LEAD, PUBLISHED_BEST_LEAD_SHA256)
}

/// The deals of the gzipped file at `url`, downloaded the first time into
/// `tricks-data` in the target directory (`CARGO_TARGET_DIR`, or `target`)
/// and read from there after, checked by their `sha256` either way, so that
/// a file written halfway is downloaded again.
#[cfg(test)]
fn downloaded_records(url: &str, sha256: &str) -> Vec<Record> {
    use sha2::{Digest, Sha256};
    let target = std::env::var_os("CARGO_TARGET_DIR").map_or_else(|| std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../target"), Into::into);
    let dir = target.join("tricks-data");
    let path = dir.join(url.rsplit('/').next().unwrap());
    let checked = |bytes: &[u8]| format!("{:x}", Sha256::digest(bytes)) == sha256;
    let bytes = match std::fs::read(&path) {
        Ok(bytes) if checked(&bytes) => bytes,
        _ => {
            let bytes = download(url);
            assert!(checked(&bytes), "{url} is not the data that was published");
            std::fs::create_dir_all(&dir).unwrap();
            std::fs::write(&path, &bytes).unwrap();
            bytes
        }
    };
    records_of(&gunzip(&bytes))
}

/// The bytes at `url`, over HTTPS with the `ring` provider.
#[cfg(test)]
#[expect(
    deprecated,
    reason = "ring has no post-quantum key exchange, which a public download does not need; aws-lc, which has, needs cmake to build"
)]
fn download(url: &str) -> Vec<u8> {
    let tls = ureq::tls::TlsConfig::builder().unversioned_rustls_crypto_provider(std::sync::Arc::new(rustls::crypto::ring::default_provider())).build();
    let agent = ureq::Agent::config_builder().tls_config(tls).build().new_agent();
    agent
        .get(url)
        .call()
        .and_then(|mut response| response.body_mut().with_config().limit(1 << 30).read_to_vec())
        .unwrap_or_else(|e| panic!("downloading {url}: {e}"))
}

/// How a [`Record`]'s fields are read from the text that the data writes.
#[cfg(test)]
mod read {
    use super::*;
    use serde::de::{Deserialize, Deserializer, Error};
    use std::collections::HashMap;

    /// A system by its slug.
    pub fn system<'de, D: Deserializer<'de>>(d: D) -> Result<BiddingSystem, D::Error> {
        let text = <&str>::deserialize(d)?;
        parse_system(text).ok_or_else(|| D::Error::custom(format!("no system {text}")))
    }

    /// A seat by its letter.
    pub fn seat<'de, D: Deserializer<'de>>(d: D) -> Result<Seat, D::Error> {
        let text = <&str>::deserialize(d)?;
        parse_seat(text).ok_or_else(|| D::Error::custom(format!("no seat {text}")))
    }

    /// The tricks of the seats that have them, by the seats' letters.
    pub fn solved<'de, D: Deserializer<'de>>(d: D) -> Result<Seated<Option<[u8; 5]>>, D::Error> {
        let mut by_letter = HashMap::<&str, [u8; 5]>::deserialize(d)?;
        let mut take = |seat: Seat| by_letter.remove(seat.name());
        Ok(Seated::new([take(SEATS[0]), take(SEATS[1]), take(SEATS[2]), take(SEATS[3])]))
    }

    /// Calls separated by spaces.
    pub fn calls<'de, D: Deserializer<'de>>(d: D) -> Result<Vec<Bid>, D::Error> {
        <&str>::deserialize(d)?.split(' ').map(|c| parse_call(c).ok_or_else(|| D::Error::custom(format!("no call {c}")))).collect()
    }

    /// Something for each seat, by the seats' letters.
    pub fn by_seat<'de, D: Deserializer<'de>, T: Deserialize<'de>>(d: D) -> Result<Seated<T>, D::Error> {
        let mut by_letter = HashMap::<&str, T>::deserialize(d)?;
        let mut take = |seat: Seat| by_letter.remove(seat.name()).ok_or_else(|| D::Error::custom(format!("nothing for {}", seat.name())));
        Ok(Seated::new([take(SEATS[0])?, take(SEATS[1])?, take(SEATS[2])?, take(SEATS[3])?]))
    }

    /// The four hands, each as cards are written.
    pub fn hands<'de, D: Deserializer<'de>>(d: D) -> Result<Seated<Cards>, D::Error> {
        let texts: Seated<&str> = by_seat(d)?;
        let hand = |seat: Seat| texts[seat].parse::<Cards>().map_err(|_| D::Error::custom(format!("no hand {}", texts[seat])));
        Ok(Seated::new([hand(SEATS[0])?, hand(SEATS[1])?, hand(SEATS[2])?, hand(SEATS[3])?]))
    }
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
    fn a_record_is_solved_again_from_before_the_lead() {
        // Each hand holds a suit, so whoever's suit is trumps takes every
        // trick, and at notrump the leader does.
        let record = serde_json::json!({
            "hands": {"S": "S AKQJT98765432 H - D - C -", "W": "S - H AKQJT98765432 D - C -",
                      "N": "S - H - D AKQJT98765432 C -", "E": "S - H - D - C AKQJT98765432"},
            "tricks": {"S": [1, 1, 1, 1, 1], "N": [1, 1, 1, 1, 1]},
            "scored": "double dummy after the lead",
        });
        let solved = resolve_record(record);
        // Clubs, diamonds, hearts, spades and notrump.
        assert_eq!(serde_json::json!([0, 13, 0, 13, 0]), solved["tricks"]["S"]);
        assert_eq!(serde_json::json!([0, 13, 0, 13, 0]), solved["tricks"]["N"]);
        assert_eq!(None, solved["tricks"].get("W"));
        assert_eq!("double dummy", solved["scored"]);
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
    fn slam_strength_counts_points_and_shortness_beside_a_fit() {
        let hand = |text: &str| -> Cards { text.parse().unwrap() };
        // 29 points, no fit.
        let (a, b) = (hand("S AK2 H KQ2 D A32 C 5432"), hand("S QJ3 H A43 D KQ4 C J76"));
        assert_eq!(29, slam_strength(a, b));
        // 24 points and eight spades: one more.
        let (a, b) = (hand("S AK432 H KQ2 D A3 C 543"), hand("S Q65 H A43 D Q54 C 8762"));
        assert_eq!(25, slam_strength(a, b));
        // A singleton beside the fit: two more.
        let (a, b) = (hand("S AK432 H KQ2 D A32 C 5"), hand("S Q65 H A43 D Q54 C 8762"));
        assert_eq!(26, slam_strength(a, b));
        // A void beside the fit: five more.
        let (a, b) = (hand("S AK432 H KQ32 D A532 C -"), hand("S Q65 H A43 D Q54 C 8762"));
        assert_eq!(29, slam_strength(a, b));
        // A singleton in the trump suit itself counts only as the fit.
        let (a, b) = (hand("S 2 H KQ32 D A532 C AK32"), hand("S AKQ6543 H A4 D Q4 C 87"));
        assert_eq!(32, slam_strength(a, b));
        assert_eq!(0.0, slam_chance(SLAM_WEAKEST - 1));
        assert_eq!(1.0, slam_chance(SLAM_ALWAYS));
        assert_eq!(1.0, slam_chance(37));
        assert!(slam_chance(SLAM_WEAKEST) > 0.07 && slam_chance(SLAM_WEAKEST) < 0.08);
    }

    #[test]
    fn slam_data_choose_about_one_seed_in_ten() {
        let chosen: f64 = (0..20_000).filter_map(|seed| slam_range(deal(seed).0)).map(|(_, chance)| chance).sum();
        let fraction = chosen / 20_000.0;
        assert!(fraction > 0.09 && fraction < 0.12, "{fraction}");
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

    /// Plays every contract of `LEVEL_DEALS` (2000) deals from seed
    /// `LEVEL_FIRST` (0) twice with the play model in `BID_DATA_MODEL`, with
    /// the same luck: at its game level, as the data does, and at the lowest
    /// level that is legal after the same calls; and, unless `LEVEL_DD` is
    /// 0, solves it double dummy when the declaring side has 18 to 30 points.
    /// Writes a line of JSON for each contract to `LEVEL_DATA`, on
    /// `LEVEL_THREADS` (12) threads.  It says how much the play depends on
    /// the level, which the play model reads, and how far its play is from
    /// best play by everyone.
    #[test]
    #[ignore]
    fn play_at_game_and_at_the_lowest_level() {
        use bridge_solver::DoubleDummy;
        use std::io::Write;
        let var = |name: &str, default: u64| std::env::var(name).map_or(default, |v| v.parse().unwrap());
        let model = std::env::var("BID_DATA_MODEL").unwrap();
        let (deals, first, threads) = (var("LEVEL_DEALS", 2000), var("LEVEL_FIRST", 0), var("LEVEL_THREADS", 12));
        let solve = var("LEVEL_DD", 1) == 1;
        let out = std::sync::Mutex::new(std::fs::File::create(std::env::var("LEVEL_DATA").unwrap()).unwrap());
        let next = std::sync::atomic::AtomicU64::new(first);
        let systems = [BiddingSystem::Sheets, BiddingSystem::Sayc, BiddingSystem::TwoOverOne];
        std::thread::scope(|scope| {
            for thread in 0..threads {
                let (model, out, next) = (&model, &out, &next);
                scope.spawn(move || {
                    let player = Player::new(model, thread);
                    let nothing = Convention::new("");
                    loop {
                        let seed = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                        if seed >= first + deals {
                            break;
                        }
                        let system = systems[(seed % 3) as usize];
                        let table = system.convention();
                        let (hands, dealer) = deal(seed);
                        let bids = table_auction(&table, hands, dealer);
                        let real = bids.iter().rev().find(|b| b.is_contract()).map_or("P".to_string(), |&b| bids_string(&[b]));
                        let mut lines = String::new();
                        for declarer in SEATS {
                            for (s, strain) in STRAINS.into_iter().enumerate() {
                                let (auction, known, convention, first_call) = match play_auction(&bids, dealer, declarer, strain) {
                                    Some((auction, known)) => (auction, known, &*table, dealer),
                                    None => (vec![game_in(strain), Bid::Pass, Bid::Pass, Bid::Pass], 0, &nothing, declarer),
                                };
                                let at = |level: usize| match strain {
                                    None => Bid::NT(level),
                                    Some(suit) => Bid::Suit(level, suit),
                                };
                                let last = auction.len() - 4;
                                let lowest = (1..=7).find(|&level| bid_follows(&auction[..last], at(level))).unwrap();
                                let mut taken = [0; 2];
                                for (i, level) in [auction[last].level().unwrap(), lowest].into_iter().enumerate() {
                                    let mut game = GameState::<()>::new();
                                    game.set_system(system);
                                    let mut calls = auction.clone();
                                    calls[last] = at(level);
                                    (game.dealer, game.bids, game.known_calls) = (first_call, calls, Some(known));
                                    game.hands = hands;
                                    game.original_hands = hands;
                                    game.lead = Some(declarer.next());
                                    let mut rng = rand::rngs::StdRng::seed_from_u64(seed * 20 + 5 * declarer as u64 + s as u64);
                                    taken[i] = Player::play_out(&player.model, &mut rng, &mut game, convention);
                                }
                                let leader = declarer.next();
                                let hcp = hands[declarer].values().hcp + hands[declarer + 2].values().hcp;
                                let dd = (solve && (18..=30).contains(&hcp))
                                    .then(|| 13 - DoubleDummy::new(strain).tricks(std::array::from_fn(|n| hands[leader + n])));
                                lines += &format!(
                                    "{}\n",
                                    serde_json::json!({"seed": seed, "system": system.slug(), "real": real, "declarer": declarer.name(),
                                        "strain": s, "hcp": hcp, "lowest": lowest, "game": taken[0], "low": taken[1], "dd": dd})
                                );
                            }
                        }
                        out.lock().unwrap().write_all(lines.as_bytes()).unwrap();
                    }
                });
            }
        });
    }

    /// Plays contracts of `LOSS_DEALS` (300) deals from seed `LOSS_FIRST`
    /// (3000000) with the play model in `BID_DATA_MODEL`, at their game level
    /// as the data does, and solves each double dummy after every card, so
    /// that each change in the declaring side's tricks with best play from
    /// then on is charged to the player of the card: a card of the declaring
    /// side can only lose it tricks, and a defender's can only give them.
    /// The contracts are those whose declaring side has 20 to 28 points, in
    /// notrump or in a suit in which it has eight cards or more.  Writes a
    /// line of JSON for each contract to `LOSS_DATA`, on `LOSS_THREADS` (12)
    /// threads: the tricks double dummy before the lead, the tricks taken,
    /// and each loss as the trick, the place in it, who played (`D`eclarer,
    /// `d`ummy, `L`eft or `R`ight of the declarer) and how many tricks.
    #[test]
    #[ignore]
    fn losses_by_double_dummy() {
        use bridge_solver::DoubleDummy;
        use std::io::Write;
        let var = |name: &str, default: u64| std::env::var(name).map_or(default, |v| v.parse().unwrap());
        let model = std::env::var("BID_DATA_MODEL").unwrap();
        let (deals, first, threads) = (var("LOSS_DEALS", 300), var("LOSS_FIRST", 3_000_000), var("LOSS_THREADS", 12));
        let out = std::sync::Mutex::new(std::fs::File::create(std::env::var("LOSS_DATA").unwrap()).unwrap());
        let next = std::sync::atomic::AtomicU64::new(first);
        let systems = [BiddingSystem::Sheets, BiddingSystem::Sayc, BiddingSystem::TwoOverOne];
        std::thread::scope(|scope| {
            for thread in 0..threads {
                let (model, out, next) = (&model, &out, &next);
                scope.spawn(move || {
                    let player = Player::new(model, thread);
                    loop {
                        let seed = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                        if seed >= first + deals {
                            break;
                        }
                        let system = systems[(seed % 3) as usize];
                        let (hands, _) = deal(seed);
                        for (declarer, s, strain, hcp, game, taken) in contracts_at_game(&player, seed, system) {
                        // The declaring side's tricks, those won and those to come with best play.
                        let mut solver = DoubleDummy::new(strain);
                        let mut left = hands;
                        let (mut won, mut initial, mut ended) = (0, None, None);
                        let mut losses = Vec::new();
                        for (t, &(leader, cards)) in game.tricks.iter().enumerate() {
                            let ordered: [Cards; 4] = std::array::from_fn(|n| left[leader + n]);
                            let leaders = (leader as usize + declarer as usize).is_multiple_of(2);
                            let ours = |v: usize| won + if leaders { v } else { 13 - t - v };
                            let start = ours(solver.tricks(ordered));
                            // Best play from the end of a trick is best play from the start of the next.
                            assert_eq!(start, ended.unwrap_or(start));
                            initial.get_or_insert(start);
                            let mut last = start;
                            for k in 1..=4 {
                                let now = ours(solver.tricks_after(ordered, &cards[..k]));
                                if now != last {
                                    let seat = leader + (k - 1);
                                    let who = ["D", "L", "d", "R"][(seat as usize + 4 - declarer as usize) % 4];
                                    losses.push(serde_json::json!([t, k - 1, who, last.abs_diff(now)]));
                                }
                                last = now;
                            }
                            for n in 0..4 {
                                left[leader + n] -= Cards::singleton(cards[n]);
                            }
                            let mut winner = 0;
                            for i in 1..4 {
                                let (a, b) = (cards[i], cards[winner]);
                                if (a.suit() == b.suit() && a > b) || (Some(a.suit()) == strain && Some(b.suit()) != strain) {
                                    winner = i;
                                }
                            }
                            if (leader as usize + winner + declarer as usize).is_multiple_of(2) {
                                won += 1;
                            }
                            ended = Some(last);
                        }
                        assert_eq!(won, taken);
                        let line = serde_json::json!({"seed": seed, "system": system.slug(), "declarer": declarer.name(), "strain": s,
                            "hcp": hcp, "dd": initial, "taken": taken, "losses": losses});
                        writeln!(out.lock().unwrap(), "{line}").unwrap();
                        }
                    }
                });
            }
        });
    }

    /// A contract played out: the declarer, the strain's index and the
    /// strain, the declaring side's points, the game played and the
    /// declaring side's tricks.
    type Played = (Seat, usize, Option<Suit>, u8, GameState<()>, usize);

    /// The contracts of a deal whose declaring side has 20 to 28 points, in
    /// notrump or in a suit in which it has eight cards or more, each played
    /// out at its game level by `player` as the data plays it.
    fn contracts_at_game(player: &Player, seed: u64, system: BiddingSystem) -> Vec<Played> {
        let table = system.convention();
        let nothing = Convention::new("");
        let (hands, dealer) = deal(seed);
        let bids = table_auction(&table, hands, dealer);
        let mut contracts = Vec::new();
        for declarer in SEATS {
            let ours = hands[declarer] + hands[declarer + 2];
            let hcp = hands[declarer].values().hcp + hands[declarer + 2].values().hcp;
            for (s, strain) in STRAINS.into_iter().enumerate() {
                if !(20..=28).contains(&hcp) || strain.is_some_and(|suit| ours.in_suit(suit).len() < 8) {
                    continue;
                }
                let mut game = GameState::<()>::new();
                game.set_system(system);
                let convention: &Convention = match play_auction(&bids, dealer, declarer, strain) {
                    Some((auction, known)) => {
                        (game.dealer, game.bids, game.known_calls) = (dealer, auction, Some(known));
                        &table
                    }
                    None => {
                        (game.dealer, game.bids, game.known_calls) =
                            (declarer, vec![game_in(strain), Bid::Pass, Bid::Pass, Bid::Pass], Some(0));
                        &nothing
                    }
                };
                game.hands = hands;
                game.original_hands = hands;
                game.lead = Some(declarer.next());
                let mut rng = rand::rngs::StdRng::seed_from_u64(seed * 20 + 5 * declarer as u64 + s as u64);
                let taken = Player::play_out(&player.model, &mut rng, &mut game, convention);
                contracts.push((declarer, s, strain, hcp, game, taken));
            }
        }
        contracts
    }

    /// For the contracts of `losses_by_double_dummy`, played the same way,
    /// writes a line of JSON to `LEADS_DATA` for each trick that a defender
    /// leads: the trick, who leads (`L` or `R` of the declarer), the suit of
    /// the opening lead, the cards each hand holds then (by who holds them,
    /// `D`, `L`, `d` and `R`, and by suit from clubs to spades, as ranks
    /// from 2 to 14), the card led, and the defenders' tricks from then on
    /// with best play after each card that could be led, the calls the play
    /// model may read (each as who made it, numbered as `D`, `L`, `d`, `R`
    /// from 0, and the call) and the tricks before (each as who led it, by
    /// the same numbers, and its cards in the order played).  It is for seeing
    /// which suits the defence leads, against those it should.  The deals
    /// are `LEADS_DEALS` (600) from seed `LEADS_FIRST` (3000000), on
    /// `LEADS_THREADS` (12) threads.
    #[test]
    #[ignore]
    fn defenders_leads() {
        use bridge_solver::DoubleDummy;
        use std::io::Write;
        let var = |name: &str, default: u64| std::env::var(name).map_or(default, |v| v.parse().unwrap());
        let model = std::env::var("BID_DATA_MODEL").unwrap();
        let (deals, first, threads) = (var("LEADS_DEALS", 600), var("LEADS_FIRST", 3_000_000), var("LEADS_THREADS", 12));
        let out = std::sync::Mutex::new(std::fs::File::create(std::env::var("LEADS_DATA").unwrap()).unwrap());
        let next = std::sync::atomic::AtomicU64::new(first);
        let systems = [BiddingSystem::Sheets, BiddingSystem::Sayc, BiddingSystem::TwoOverOne];
        let ranks = |cards: Cards| -> Vec<Vec<u8>> { Suit::ALL.map(|suit| cards.in_suit(suit).map(|c| c.rank()).collect()).to_vec() };
        std::thread::scope(|scope| {
            for thread in 0..threads {
                let (model, out, next, ranks) = (&model, &out, &next, &ranks);
                scope.spawn(move || {
                    let player = Player::new(model, thread);
                    loop {
                        let seed = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                        if seed >= first + deals {
                            break;
                        }
                        let system = systems[(seed % 3) as usize];
                        let (hands, _) = deal(seed);
                        let mut lines = String::new();
                        for (declarer, s, strain, hcp, game, _) in contracts_at_game(&player, seed, system) {
                            let mut solver = DoubleDummy::new(strain);
                            let mut left = hands;
                            let opening = game.tricks[0].1[0].suit() as usize;
                            let role = |seat: Seat| (seat as usize + 4 - declarer as usize) % 4;
                            let auction: Vec<_> = game
                                .known_bids()
                                .iter()
                                .enumerate()
                                .map(|(i, &bid)| serde_json::json!([role(game.dealer + i), bids_string(&[bid])]))
                                .collect();
                            let mut earlier = Vec::new();
                            for (t, &(leader, cards)) in game.tricks.iter().enumerate() {
                                let who = (leader as usize + 4 - declarer as usize) % 4;
                                if who % 2 == 1 {
                                    let ordered: [Cards; 4] = std::array::from_fn(|n| left[leader + n]);
                                    let values: Vec<_> = solver
                                        .tricks_after_each(ordered, &[])
                                        .into_iter()
                                        .map(|(card, tricks)| [card.suit() as usize, card.rank() as usize, tricks])
                                        .collect();
                                    let held: Vec<_> = (0..4).map(|n| ranks(left[declarer + n])).collect();
                                    lines += &format!(
                                        "{}\n",
                                        serde_json::json!({"seed": seed, "strain": s, "hcp": hcp, "trick": t, "who": if who == 1 { "L" } else { "R" },
                                            "opening": opening, "hands": held, "led": [cards[0].suit() as usize, cards[0].rank()], "values": values,
                                            "auction": auction, "earlier": earlier})
                                    );
                                }
                                earlier.push(serde_json::json!([role(leader), cards.map(|c| [c.suit() as usize, c.rank() as usize])]));
                                for n in 0..4 {
                                    left[leader + n] -= Cards::singleton(cards[n]);
                                }
                            }
                        }
                        out.lock().unwrap().write_all(lines.as_bytes()).unwrap();
                    }
                });
            }
        });
    }
}
