//! Other tables, where people sit instead of the usual robots: robots that
//! bid the table's system, but each count their hand for a little more or
//! less than it is worth and play the cards a little loosely, so that
//! different tables come to different contracts, and take different tricks
//! in the same one, as they do at a club.
use super::{deal_of, play_out, Comparison, Row, Who};
use crate::ai::fitted_play::LoosePlay;
use crate::ai::{Aggression, Convention};
use crate::datagen::auction_by;
use crate::{BiddingSystem, GameState, Seat, Seated};
use rand::{rngs::StdRng, seq::SliceRandom, SeedableRng};
use std::hash::{Hash, Hasher};
use std::sync::OnceLock;

/// How many tables of people a hand is compared with.
pub(super) const TABLES: usize = 20;

/// How loosely people play the cards ([`LoosePlay`]).  At 0.05 it costs a
/// side about a tenth of a trick a deal, and about half of the deals come
/// out a trick or more different; at 0.02, almost nothing and a third, and at
/// 0.1, a quarter of a trick or so.
const TEMPERATURE: f64 = 0.05;

/// Somebody with a name and a way of bidding.
#[derive(Debug, PartialEq)]
pub(super) struct Persona {
    pub(super) name: &'static str,
    /// How they bid, in a few words.
    pub(super) style: &'static str,
    /// The points too many that they count their hand for, for suits and for
    /// notrump.
    points: (f64, f64),
}

/// Everyone who may sit at a table.  Their points were drawn at random, once,
/// about what each name suggests, so that nobody is quite regular but
/// everybody is always the same.  Only Stella bids as the system says.
static PERSONAS: [Persona; 12] = [
    Persona { name: "Reckless Rex", style: "very bold", points: (1.3, 1.5) },
    Persona { name: "Daring Dana", style: "bold", points: (1.0, 0.9) },
    Persona { name: "Breezy Bea", style: "a little bold", points: (0.4, 0.3) },
    Persona { name: "Hopeful Hank", style: "a little bold", points: (0.6, 0.7) },
    Persona { name: "Trumpeting Trudy", style: "bold in the suits", points: (1.2, 0.0) },
    Persona { name: "Notrump Nate", style: "bold in notrump", points: (0.1, 1.0) },
    Persona { name: "Steady Stella", style: "by the book", points: (0.0, 0.0) },
    Persona { name: "Careful Clara", style: "a little careful", points: (-0.8, -0.2) },
    Persona { name: "Frugal Fred", style: "a little careful", points: (-0.6, -0.2) },
    Persona { name: "Wary Wanda", style: "shy of notrump", points: (0.1, -1.3) },
    Persona { name: "Suit-shy Sid", style: "shy of the suits", points: (-1.2, 0.3) },
    Persona { name: "Timid Tim", style: "careful", points: (-0.9, -1.0) },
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

/// The luck of table number `table` of the deal of `game`, from a seed of the
/// two, so that everyone who asks is shown the same.
fn luck(game: &GameState<()>, table: usize) -> StdRng {
    let mut hasher = std::hash::DefaultHasher::new();
    for seat in Seat::ALL {
        game.original_hands[seat].hash(&mut hasher);
    }
    (table as u64).hash(&mut hasher);
    StdRng::seed_from_u64(hasher.finish())
}

/// Who sits where at a table: four of the personas.
fn seated(rng: &mut StdRng) -> Seated<&'static Persona> {
    let mut drawn = PERSONAS.choose_multiple(rng, 4);
    [(); 4].map(|()| drawn.next().expect("more than four personas")).into()
}

/// One of the tables of people.
pub(super) struct People {
    pub(super) players: Seated<&'static Persona>,
    /// The number of the row with their result.
    pub(super) row: usize,
}

impl Comparison {
    /// Adds the next table of people, to the row of those that came to the
    /// same contract and tricks if there is one.  Rows never move, since the
    /// page names them by their number.
    pub(super) fn add_people(&mut self) {
        let game = &self.rows[0].end;
        let mut rng = luck(game, self.people.len());
        let players = seated(&mut rng);
        let bids = auction_by(|seat| players[seat].table(game.system), game.original_hands, game.dealer);
        let end = play_out(deal_of(game, game.system, &bids), &mut LoosePlay { temperature: TEMPERATURE, rng });
        let same = |row: &Row| row.who == Who::People && row.contract() == end.contract();
        let row = self.rows.iter().position(same).unwrap_or_else(|| {
            self.rows.push(Row { who: Who::People, end });
            self.rows.len() - 1
        });
        self.people.push(People { players, row });
    }

    /// The tables of people whose result is the row numbered `row`.
    pub(super) fn tables_of(&self, row: usize) -> impl Iterator<Item = &People> {
        self.people.iter().filter(move |people| people.row == row)
    }

    /// The numbers of the rows of people, the best score for the side that is
    /// shown them first, as on a club's traveller, and then the commonest.
    pub(super) fn people_rows(&self) -> Vec<usize> {
        let mut rows: Vec<usize> = (0..self.rows.len()).filter(|&i| self.rows[i].who == Who::People).collect();
        rows.sort_by_key(|&i| std::cmp::Reverse((self.my_score(&self.rows[i]), self.tables_of(i).count())));
        rows
    }

    /// How the player's table did against the tables of people, in words.
    pub(super) fn standing(&self) -> String {
        let mine = self.my_score(&self.rows[0]);
        let scores = || self.people.iter().map(|people| self.my_score(&self.rows[people.row]));
        let (beaten, tied) = (scores().filter(|&score| score < mine).count(), scores().filter(|&score| score == mine).count());
        let same = match tied {
            0 => String::new(),
            _ => format!(", and the same as {tied}"),
        };
        format!("You did better than {beaten} of these {} tables{same}.", self.people.len())
    }
}
