//! The other tables, where personas sit: robots with names, who each count
//! their hand for a little more or less than it is worth and play the cards
//! a little loosely, and like some bidding systems better than others, so
//! that different tables come to different contracts, and take different
//! tricks in the same one, as they do at a club.
use super::{deal_of, play_out, Comparison, Row};
use crate::ai::fitted_play::LoosePlay;
use crate::ai::{Aggression, Convention};
use crate::datagen::auction_by;
use crate::{BiddingSystem, BridgeAi, GameState, Seat, Seated};
use rand::{rngs::StdRng, seq::SliceRandom, SeedableRng};
use std::hash::{Hash, Hasher};
use wasm_bindgen::prelude::*;

/// How many tables of people a hand is compared with: the personas make as
/// many pairs, and each pair sits North–South at one table and East–West at
/// another.
pub(super) const TABLES: usize = PERSONAS.len() / 2;

/// Somebody with a name and a way of bidding, which the name says.
#[derive(Debug)]
pub struct Persona {
    name: &'static str,
    /// How many points too many they count their hand for.
    aggression: Aggression,
    /// How loosely they play the cards ([`LoosePlay`]).
    temperature: f64,
    /// How much they like each system, from 0 to 1, in the order of
    /// [`BiddingSystem::ALL`].
    likes: [f64; BiddingSystem::ALL.len()],
}

/// Everyone at the other tables, all of whom sit at two of them.  Their
/// numbers were drawn at random, once, about what each name says and a
/// favourite system, so that nobody is quite regular but everybody is always
/// the same.  Only Stella bids as the system says.
static PERSONAS: [Persona; 12] = [
    Persona { name: "Daring Dana", aggression: Aggression { suits: 1.0, notrump: 0.9 }, temperature: Persona::TEMPERATURE, likes: [0.1, 0.8, 0.4] },
    Persona { name: "Hopeful Hank", aggression: Aggression { suits: 0.6, notrump: 0.7 }, temperature: Persona::TEMPERATURE, likes: [0.1, 0.9, 0.1] },
    Persona { name: "Careful Clara", aggression: Aggression { suits: -0.8, notrump: -0.2 }, temperature: Persona::TEMPERATURE, likes: [0.1, 0.8, 0.2] },
    Persona { name: "Wary Wanda", aggression: Aggression { suits: 0.1, notrump: -1.3 }, temperature: Persona::TEMPERATURE, likes: [0.4, 1.0, 0.6] },
    Persona { name: "Reckless Rex", aggression: Aggression { suits: 1.3, notrump: 1.5 }, temperature: Persona::TEMPERATURE, likes: [0.4, 0.3, 1.0] },
    Persona { name: "Notrump Nate", aggression: Aggression { suits: 0.1, notrump: 1.0 }, temperature: Persona::TEMPERATURE, likes: [0.3, 0.1, 0.7] },
    Persona { name: "Steady Stella", aggression: Aggression { suits: 0.0, notrump: 0.0 }, temperature: Persona::TEMPERATURE, likes: [0.5, 0.0, 0.9] },
    Persona { name: "Frugal Fred", aggression: Aggression { suits: -0.6, notrump: -0.2 }, temperature: Persona::TEMPERATURE, likes: [0.2, 0.1, 0.7] },
    Persona { name: "Trumpeting Trudy", aggression: Aggression { suits: 1.2, notrump: 0.0 }, temperature: Persona::TEMPERATURE, likes: [0.7, 0.3, 0.1] },
    Persona { name: "Breezy Bea", aggression: Aggression { suits: 0.4, notrump: 0.3 }, temperature: Persona::TEMPERATURE, likes: [1.0, 0.2, 0.3] },
    Persona { name: "Suit-shy Sid", aggression: Aggression { suits: -1.2, notrump: 0.3 }, temperature: Persona::TEMPERATURE, likes: [0.9, 0.3, 0.4] },
    Persona { name: "Timid Tim", aggression: Aggression { suits: -0.9, notrump: -1.0 }, temperature: Persona::TEMPERATURE, likes: [0.9, 0.4, 0.5] },
];

/// The robot itself, which bids as the system says and plays the cards by
/// the play model alone.  It sits only at the player's own table.
static PERCY: Persona = Persona { name: "Perfect Percy", aggression: Aggression { suits: 0.0, notrump: 0.0 }, temperature: 0.0, likes: [1.0; 3] };

impl Persona {
    /// How loosely every persona but Percy plays the cards ([`LoosePlay`]).
    /// At 0.05 it costs a side about a tenth of a trick a deal, and about
    /// half of the deals come out a trick or more different; at 0.02, almost
    /// nothing and a third, and at 0.1, a quarter of a trick or so.
    pub const TEMPERATURE: f64 = 0.05;

    /// Everyone who can sit at the player's own table: the personas of the
    /// other tables, and Percy.
    pub fn everyone() -> impl Iterator<Item = &'static Persona> {
        PERSONAS.iter().chain([&PERCY])
    }

    /// The persona called `name`, or by the last word of it ("Dana" for
    /// Daring Dana), in capitals or not, or who there is.
    pub fn named(name: &str) -> Result<&'static Persona, String> {
        Persona::everyone()
            .find(|persona| persona.name.eq_ignore_ascii_case(name) || persona.first_name().eq_ignore_ascii_case(name))
            .ok_or_else(|| {
                let names: Vec<&str> = Persona::everyone().map(|persona| persona.name).collect();
                format!("no persona {name}: {}", names.join(", "))
            })
    }

    /// The whole name, such as "Daring Dana".
    pub fn name(&self) -> &'static str {
        self.name
    }

    /// The name as a file's is written, such as "daring_dana" or
    /// "suit_shy_sid", as for a picture of them.
    pub fn file_name(&self) -> String {
        self.name.to_lowercase().replace([' ', '-'], "_")
    }

    /// The name without the word that says how they bid, such as "Dana".
    pub fn first_name(&self) -> &'static str {
        self.name.rsplit(' ').next().unwrap_or(self.name)
    }

    /// The four who sit in the robots' seats at a table whose robots were
    /// started with `cast`: anyone, Percy too, and nobody twice.  A seat
    /// keeps its persona as long as the cast lasts.
    pub fn cast(cast: u64) -> Seated<&'static Persona> {
        Persona::cast_choosing(cast, Seated::default())
    }

    /// The cast `cast`, but with the personas that were `chosen` for their
    /// seats.  A seat whose persona in the cast was chosen for another seat
    /// gets the next of the cast who is neither chosen nor seated, so that
    /// the four are still different, unless the same one was chosen twice.
    pub fn cast_choosing(cast: u64, chosen: Seated<Option<&'static Persona>>) -> Seated<&'static Persona> {
        let mut everyone: Vec<&'static Persona> = Persona::everyone().collect();
        everyone.shuffle(&mut StdRng::seed_from_u64(cast));
        let is_chosen = |persona: &Persona| Seat::ALL.iter().any(|&seat| chosen[seat].is_some_and(|c| std::ptr::eq(c, persona)));
        let mut spare = everyone[Seat::ALL.len()..].iter().copied().filter(|&persona| !is_chosen(persona));
        Seat::ALL
            .map(|seat| {
                let drawn = everyone[seat as usize];
                chosen[seat].unwrap_or_else(|| if is_chosen(drawn) { spare.next().expect("13 personas are more than 4 seats") } else { drawn })
            })
            .into()
    }

    /// This persona as the robot that makes the next call or play of `game`
    /// in its system, playing the cards at `temperature`, or else at the
    /// persona's own, with the luck of the deal, the place in it and
    /// `replay`.  Every persona has the same luck there, so that they differ
    /// by how they bid and play, and everyone who asks is shown the same.
    pub fn robot_for(&self, game: &GameState<()>, temperature: Option<f64>, replay: u64) -> BridgeAi {
        let mut hasher = deal_hasher(game);
        (game.turn().map(|seat| seat as usize), game.played.len(), game.bids.len(), replay).hash(&mut hasher);
        BridgeAi::loose(game.system, self.aggression, temperature.unwrap_or(self.temperature), hasher.finish())
    }

    /// The robot for the seat whose turn it is in `game`: the persona that
    /// its name says ([`Persona::robot_for`]), or the plain robot if the name
    /// is no persona's.
    pub(crate) fn robot_to_act(game: &GameState<()>) -> BridgeAi {
        let persona = game.turn().and_then(|seat| match &game.names[seat] {
            crate::PlayerName::Robot(name) => Persona::named(name).ok(),
            _ => None,
        });
        persona.map_or_else(|| BridgeAi::with_system(game.system), |persona| persona.robot_for(game, None, 0))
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

/// A hasher that has hashed the deal of `game`, which tells deals apart.
pub(super) fn deal_hasher(game: &GameState<()>) -> std::hash::DefaultHasher {
    let mut hasher = std::hash::DefaultHasher::new();
    for seat in Seat::ALL {
        game.original_hands[seat].hash(&mut hasher);
    }
    hasher
}

/// Chance for the deal of `game`, from a seed of the deal and `of`, so that
/// everyone who asks is shown the same.
fn luck(game: &GameState<()>, of: usize) -> StdRng {
    let mut hasher = deal_hasher(game);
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
    [[Seat::North, Seat::South], [Seat::East, Seat::West]].map(|[one, other]| format!("{} & {}", players[one].first_name(), players[other].first_name()))
}

/// All the `players`, by their whole names, which say how they bid.
pub(super) fn introduced(players: &Seated<&'static Persona>) -> String {
    let [north, east, south, west] = [Seat::North, Seat::East, Seat::South, Seat::West].map(|seat| format!("{seat:?} {}", players[seat].name));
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
        let bidders: Seated<Convention> = Seat::ALL.map(|seat| system.table_at(game.vulnerable()).with_aggression(players[seat].aggression)).into();
        let bids = auction_by(|seat| &bidders[seat], game.original_hands, game.dealer);
        let mut cards = LoosePlay { temperature: Persona::TEMPERATURE, rng: luck(game, table) };
        let end = play_out(deal_of(game, system, &bids), &mut cards);
        self.rows.push(Row { players: Some(players), end });
        true
    }
}

impl Comparison {
    /// How the player's table did against the tables of people, if there are
    /// any yet.
    pub(super) fn standing(&self) -> Option<Standing> {
        let mine = self.my_score(&self.rows[0]);
        let others: Vec<i32> = self.rows[1..].iter().map(|row| self.my_score(row)).collect();
        Standing::of(mine, &others)
    }

    /// Whether every table of people has played the hand.
    pub(super) fn all_played(&self) -> bool {
        self.rows.len() == 1 + TABLES
    }
}

/// The IMPs won against the other tables' average, `imps`, or lost if it is
/// less than zero, in words: "win 6 IMPs", "lose 1 IMP" or "break even".
pub(super) fn win_or_lose(imps: i32) -> String {
    let count = |n: i32| if n == 1 { "1 IMP".to_string() } else { format!("{n} IMPs") };
    match imps.signum() {
        1 => format!("win {}", count(imps)),
        -1 => format!("lose {}", count(-imps)),
        _ => "break even".to_string(),
    }
}

/// `matchpoints` out of `top`, as a whole percentage.
pub(super) fn percent(matchpoints: usize, top: usize) -> f64 {
    (100.0 * matchpoints as f64 / top as f64).round()
}

/// How a table did against others, as a club scores it: the tables it beat
/// and tied, which give it two matchpoints for each table beaten and one for
/// each tie, out of two for each table, and the IMPs it wins or loses
/// against the others' average score.
#[derive(Debug, PartialEq)]
pub(super) struct Standing {
    beaten: usize,
    tied: usize,
    tables: usize,
    /// The IMPs won against the others' average, less than zero if they are
    /// lost.
    pub(super) imps: i32,
}

impl Standing {
    /// How a table that scored `mine` did against tables that scored
    /// `others`, if there are any.
    pub(super) fn of(mine: i32, others: &[i32]) -> Option<Standing> {
        if others.is_empty() {
            return None;
        }
        let average = others.iter().map(|&score| score as f64).sum::<f64>() / others.len() as f64;
        Some(Standing {
            beaten: others.iter().filter(|&&score| score < mine).count(),
            tied: others.iter().filter(|&&score| score == mine).count(),
            tables: others.len(),
            imps: crate::ai::knowledge::imps((mine as f64 - average).round() as i32),
        })
    }

    /// Two for each table beaten and one for each tie.
    pub(super) fn matchpoints(&self) -> usize {
        2 * self.beaten + self.tied
    }

    /// The most matchpoints there could be: two for each table.
    pub(super) fn top(&self) -> usize {
        2 * self.tables
    }

    /// The standing in words.
    pub(super) fn text(&self) -> String {
        let Standing { beaten, tied, tables, imps } = *self;
        let tied = match tied {
            0 => String::new(),
            _ => format!(" and tied {tied}"),
        };
        let tables = match tables {
            1 => "1 other table".to_string(),
            n => format!("{n} other tables"),
        };
        let percent = percent(self.matchpoints(), self.top());
        let imps = win_or_lose(imps);
        format!("You beat {beaten}{tied} of {tables}, for {percent}% of the matchpoints, and {imps} against their average.")
    }
}
