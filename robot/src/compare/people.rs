//! The other tables, where personas sit: robots with names, who each count
//! their hand for a little more or less than it is worth and play the cards
//! a little loosely, and like some bidding systems better than others, so
//! that different tables come to different contracts, and take different
//! tricks in the same one, as they do at a club.
use super::{deal_of, play_out, Comparison, Row};
use crate::ai::fitted_play::LoosePlay;
use crate::ai::{Aggression, Convention, PlayAI};
use crate::datagen::auction_by;
use crate::{Action, BiddingSystem, GameState, Seat, Seated};
use rand::{rngs::StdRng, seq::SliceRandom, SeedableRng};
use std::hash::{Hash, Hasher};
use wasm_bindgen::prelude::*;

/// How many tables of people a hand is compared with: the personas make as
/// many pairs, and each pair sits North–South at one table and East–West at
/// another.
pub(super) const TABLES: usize = PERSONAS.len() / 2;

/// How loosely people play the cards ([`LoosePlay`]).  At 0.05 it costs a
/// side about a tenth of a trick a deal, and about half of the deals come
/// out a trick or more different; at 0.02, almost nothing and a third, and at
/// 0.1, a quarter of a trick or so.
pub(super) const TEMPERATURE: f64 = 0.05;

/// Somebody with a name and a way of bidding.
#[derive(Debug)]
pub struct Persona {
    name: &'static str,
    /// How they bid, in a few words.
    style: &'static str,
    /// How many points too many they count their hand for.
    aggression: Aggression,
    /// How much they like each system, from 0 to 1, in the order of
    /// [`BiddingSystem::ALL`].
    likes: [f64; BiddingSystem::ALL.len()],
}

/// Everyone, all of whom sit at two of the tables.  Their numbers were drawn
/// at random, once, about what each style says and a favourite system, so
/// that nobody is quite regular but everybody is always the same.  Only
/// Stella bids as the system says.
static PERSONAS: [Persona; 12] = [
    Persona { name: "Dana", style: "bold", aggression: Aggression { suits: 1.0, notrump: 0.9 }, likes: [0.1, 0.8, 0.4] },
    Persona { name: "Hank", style: "a little bold", aggression: Aggression { suits: 0.6, notrump: 0.7 }, likes: [0.1, 0.9, 0.1] },
    Persona { name: "Clara", style: "a little careful", aggression: Aggression { suits: -0.8, notrump: -0.2 }, likes: [0.1, 0.8, 0.2] },
    Persona { name: "Wanda", style: "shy of notrump", aggression: Aggression { suits: 0.1, notrump: -1.3 }, likes: [0.4, 1.0, 0.6] },
    Persona { name: "Rex", style: "very bold", aggression: Aggression { suits: 1.3, notrump: 1.5 }, likes: [0.4, 0.3, 1.0] },
    Persona { name: "Nate", style: "bold in notrump", aggression: Aggression { suits: 0.1, notrump: 1.0 }, likes: [0.3, 0.1, 0.7] },
    Persona { name: "Stella", style: "by the book", aggression: Aggression { suits: 0.0, notrump: 0.0 }, likes: [0.5, 0.0, 0.9] },
    Persona { name: "Fred", style: "a little careful", aggression: Aggression { suits: -0.6, notrump: -0.2 }, likes: [0.2, 0.1, 0.7] },
    Persona { name: "Trudy", style: "bold in the suits", aggression: Aggression { suits: 1.2, notrump: 0.0 }, likes: [0.7, 0.3, 0.1] },
    Persona { name: "Bea", style: "a little bold", aggression: Aggression { suits: 0.4, notrump: 0.3 }, likes: [1.0, 0.2, 0.3] },
    Persona { name: "Sid", style: "shy of the suits", aggression: Aggression { suits: -1.2, notrump: 0.3 }, likes: [0.9, 0.3, 0.4] },
    Persona { name: "Tim", style: "careful", aggression: Aggression { suits: -0.9, notrump: -1.0 }, likes: [0.9, 0.4, 0.5] },
];

impl Persona {
    /// How loosely every persona plays the cards.
    pub const TEMPERATURE: f64 = TEMPERATURE;

    /// Everyone.
    pub fn all() -> &'static [Persona] {
        &PERSONAS
    }

    /// The persona called `name`, in capitals or not.
    pub fn named(name: &str) -> Option<&'static Persona> {
        PERSONAS.iter().find(|persona| persona.name.eq_ignore_ascii_case(name))
    }

    pub fn name(&self) -> &'static str {
        self.name
    }

    /// How they bid, in a few words.
    pub fn style(&self) -> &'static str {
        self.style
    }
}

/// A persona who calls and plays in a game of any kind, in as many seats as
/// it is asked to, as [`BridgeAi`](crate::BridgeAi) does for the robots.
pub struct PersonaPlayer {
    bidder: Convention,
    cards: LoosePlay,
}

impl PersonaPlayer {
    /// `persona` bidding `system`, whatever they like best, and playing the
    /// cards at `temperature`, drawn by the luck of `seed`: the same seed
    /// plays the same way.
    pub fn new(persona: &Persona, system: BiddingSystem, temperature: f64, seed: u64) -> Self {
        PersonaPlayer {
            bidder: system.convention().with_aggression(persona.aggression),
            cards: LoosePlay { temperature, rng: StdRng::seed_from_u64(seed) },
        }
    }

    /// The call or the card for the seat whose turn it is.
    pub fn play<C>(&mut self, game: &GameState<C>) -> Action {
        match game.bidder() {
            Some(seat) => Action::Bid(seat, self.bidder.bid_for(&game.bids, &game.hands[seat].into())),
            None => Action::Play(game.hand_playing().expect("a hand in play"), self.cards.play(game)),
        }
    }
}

/// The system that a table of `players` bids: the one that the four of them
/// together like best.  They all bid the same one, since a bidder reads
/// everyone's bids by its own system.
fn vote(players: &Seated<&'static Persona>) -> BiddingSystem {
    let liked = |system: usize| Seat::ALL.map(|seat| players[seat].likes[system]).iter().sum::<f64>();
    let best = (0..BiddingSystem::ALL.len()).max_by(|&a, &b| liked(a).total_cmp(&liked(b)));
    BiddingSystem::ALL[best.expect("some system")]
}

/// Chance for the deal of `game`, from a seed of the deal and `of`, so that
/// everyone who asks is shown the same.
fn luck(game: &GameState<()>, of: usize) -> StdRng {
    let mut hasher = std::hash::DefaultHasher::new();
    for seat in Seat::ALL {
        game.original_hands[seat].hash(&mut hasher);
    }
    (of as u64).hash(&mut hasher);
    StdRng::seed_from_u64(hasher.finish())
}

/// Who sits where at table number `table` of the deal of `game`.  Partners
/// are drawn anew for each deal.
fn seated(game: &GameState<()>, table: usize) -> Seated<&'static Persona> {
    let mut personas: Vec<&'static Persona> = PERSONAS.iter().collect();
    personas.shuffle(&mut luck(game, TABLES));
    let pair = |n: usize| &personas[2 * (n % TABLES)..][..2];
    let (north_south, east_west) = (pair(table), pair(table + 1));
    Seat::ALL.map(|seat| if seat.is_north_south() { north_south[seat as usize / 2] } else { east_west[seat as usize / 2] }).into()
}

/// The names of the `players` who sit North–South, and of those who sit
/// East–West.
pub(super) fn pairs(players: &Seated<&'static Persona>) -> [String; 2] {
    [[Seat::North, Seat::South], [Seat::East, Seat::West]].map(|[one, other]| format!("{} & {}", players[one].name, players[other].name))
}

/// All the `players`, with how they bid.
pub(super) fn introduced(players: &Seated<&'static Persona>) -> String {
    let [north, east, south, west] = [Seat::North, Seat::East, Seat::South, Seat::West].map(|seat| {
        let who = players[seat];
        format!("{seat:?} {} ({})", who.name, who.style)
    });
    format!("{north}, {east}, {south} and {west}.")
}

#[wasm_bindgen]
impl Comparison {
    /// Adds one more table of people to the results, if there are more to
    /// come, and says whether there were.  Each takes a while, so the page
    /// shows them as they come.
    pub fn another_table(&mut self) -> bool {
        // The first row is the player's own table.
        let table = self.rows.len() - 1;
        if table == TABLES {
            return false;
        }
        let game = &self.rows[0].end;
        let players = seated(game, table);
        let system = vote(&players);
        let bidders: Seated<Convention> = Seat::ALL.map(|seat| system.convention().with_aggression(players[seat].aggression)).into();
        let bids = auction_by(|seat| &bidders[seat], game.original_hands, game.dealer);
        let mut cards = LoosePlay { temperature: TEMPERATURE, rng: luck(game, table) };
        let end = play_out(deal_of(game, system, &bids), &mut cards);
        self.rows.push(Row { players: Some(players), end });
        true
    }
}

impl Comparison {
    /// How the player's table did against the tables of people, in words, if
    /// there are any yet.
    pub(super) fn standing(&self) -> Option<String> {
        let mine = self.my_score(&self.rows[0]);
        let others: Vec<i32> = self.rows[1..].iter().map(|row| self.my_score(row)).collect();
        let (beaten, tied) = (others.iter().filter(|&&score| score < mine).count(), others.iter().filter(|&&score| score == mine).count());
        let tied = match tied {
            0 => String::new(),
            _ => format!(" and tied {tied}"),
        };
        match others.len() {
            0 => None,
            1 => Some(format!("You beat {beaten}{tied} of 1 other table")),
            tables => Some(format!("You beat {beaten}{tied} of {tables} other tables")),
        }
    }
}
