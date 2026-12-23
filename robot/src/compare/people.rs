//! The other tables, where personas sit: robots with names, who each count
//! their hand for a little more or less than it is worth and play the cards
//! a little loosely, and like some bidding systems better than others, so
//! that different tables come to different contracts, and take different
//! tricks in the same one, as they do at a club.
use super::{deal_of, play_out, Comparison, Row, Who};
use crate::ai::fitted_play::LoosePlay;
use crate::ai::{Aggression, Convention};
use crate::datagen::auction_by;
use crate::{BiddingSystem, GameState, Seat, Seated};
use rand::{rngs::StdRng, seq::SliceRandom, SeedableRng};
use std::hash::{Hash, Hasher};
use std::sync::OnceLock;

/// How many tables of people a hand is compared with: the personas make as
/// many pairs, and each pair sits North–South at one table and East–West at
/// another.
pub(super) const TABLES: usize = PERSONAS.len() / 2;

/// How loosely people play the cards ([`LoosePlay`]).  At 0.05 it costs a
/// side about a tenth of a trick a deal, and about half of the deals come
/// out a trick or more different; at 0.02, almost nothing and a third, and at
/// 0.1, a quarter of a trick or so.
const TEMPERATURE: f64 = 0.05;

/// Somebody with a name and a way of bidding.
#[derive(Debug, PartialEq)]
pub(super) struct Persona {
    name: &'static str,
    /// How they bid, in a few words.
    style: &'static str,
    /// The points too many that they count their hand for, for suits and for
    /// notrump.
    points: (f64, f64),
    /// How much they like each system, from 0 to 1, in the order of
    /// [`BiddingSystem::ALL`].
    likes: [f64; BiddingSystem::ALL.len()],
}

/// Everyone who may sit at a table.  Their numbers were drawn at random, once,
/// about what each style says and a favourite system, so that nobody is quite regular but
/// everybody is always the same.  Only Stella bids as the system says.
static PERSONAS: [Persona; 12] = [
    Persona { name: "Dana", style: "bold", points: (1.0, 0.9), likes: [0.1, 0.8, 0.4] },
    Persona { name: "Hank", style: "a little bold", points: (0.6, 0.7), likes: [0.1, 0.9, 0.1] },
    Persona { name: "Clara", style: "a little careful", points: (-0.8, -0.2), likes: [0.1, 0.8, 0.2] },
    Persona { name: "Wanda", style: "shy of notrump", points: (0.1, -1.3), likes: [0.4, 1.0, 0.6] },
    Persona { name: "Rex", style: "very bold", points: (1.3, 1.5), likes: [0.4, 0.3, 1.0] },
    Persona { name: "Nate", style: "bold in notrump", points: (0.1, 1.0), likes: [0.3, 0.1, 0.7] },
    Persona { name: "Stella", style: "by the book", points: (0.0, 0.0), likes: [0.5, 0.0, 0.9] },
    Persona { name: "Fred", style: "a little careful", points: (-0.6, -0.2), likes: [0.2, 0.1, 0.7] },
    Persona { name: "Trudy", style: "bold in the suits", points: (1.2, 0.0), likes: [0.7, 0.3, 0.1] },
    Persona { name: "Bea", style: "a little bold", points: (0.4, 0.3), likes: [1.0, 0.2, 0.3] },
    Persona { name: "Sid", style: "shy of the suits", points: (-1.2, 0.3), likes: [0.9, 0.3, 0.4] },
    Persona { name: "Tim", style: "careful", points: (-0.9, -1.0), likes: [0.9, 0.4, 0.5] },
];

impl Persona {
    /// The table that this persona bids `system` by, made once.
    fn table(&'static self, system: BiddingSystem) -> &'static Convention {
        static TABLES: [[OnceLock<Convention>; PERSONAS.len()]; BiddingSystem::ALL.len()] =
            [const { [const { OnceLock::new() }; PERSONAS.len()] }; BiddingSystem::ALL.len()];
        let system_number = BiddingSystem::ALL.iter().position(|&s| s == system).unwrap();
        let number = PERSONAS.iter().position(|p| p == self).unwrap();
        TABLES[system_number][number].get_or_init(|| {
            let (suits, notrump) = self.points;
            system.convention().with_aggression(Aggression { suits, notrump })
        })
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

impl Comparison {
    /// How many tables of people have been added.
    pub(super) fn tables(&self) -> usize {
        self.rows.iter().filter(|row| matches!(row.who, Who::People(_))).count()
    }

    /// Adds the next table of people.
    pub(super) fn add_people(&mut self) {
        let game = &self.rows[0].end;
        let table = self.tables();
        let players = seated(game, table);
        let system = vote(&players);
        let bids = auction_by(|seat| players[seat].table(system), game.original_hands, game.dealer);
        let mut cards = LoosePlay { temperature: TEMPERATURE, rng: luck(game, table) };
        let end = play_out(deal_of(game, system, &bids), &mut cards);
        self.rows.push(Row { who: Who::People(players), end });
    }

    /// How the player's table did against the tables of people, in words, if
    /// there are any yet.
    pub(super) fn standing(&self) -> Option<String> {
        let mine = self.my_score(&self.rows[0]);
        let scores = || self.rows.iter().filter(|row| matches!(row.who, Who::People(_))).map(|row| self.my_score(row));
        let (beaten, tied) = (scores().filter(|&score| score < mine).count(), scores().filter(|&score| score == mine).count());
        let tied = match tied {
            0 => String::new(),
            _ => format!(" and tied {tied}"),
        };
        match self.tables() {
            0 => None,
            1 => Some(format!("You beat {beaten}{tied} of 1 other table")),
            tables => Some(format!("You beat {beaten}{tied} of {tables} other tables")),
        }
    }
}
