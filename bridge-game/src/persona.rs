//! The robots' personas: robots with names, who each count their hand for a
//! little more or less than it is worth, play the cards a little loosely
//! and like some bidding systems better than others.  Who they are is here,
//! for the server, which names the robots' seats for them; how they bid and
//! play is the robot's.
use crate::{BiddingSystem, Seat, Seated};
use bridge_deck::Suit;
use rand::{rngs::StdRng, seq::SliceRandom, SeedableRng};

/// How many points too many a bidder counts for its hand, or for a negative
/// number too few: apart for contracts in a suit and in notrump, since a
/// player may be bold in one and careful in the other.  With none it bids
/// the system as it is.
///
/// The numbers need not be whole.  The robot's judgement adds them to
/// its count of our contracts as they are, so that the chances that it sees
/// move smoothly.  The entries of a table compare whole points, so for them
/// half a point is a whole one with half of all hands: the hand says which,
/// so the same bidder always counts a hand the same.
///
/// A bidder with an aggression reads everyone's bids as the system has them,
/// its own too: an opening that shows 13 points may be made with 12, and
/// partner is misled a little, as people are.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct Aggression {
    pub suits: f64,
    pub notrump: f64,
}

impl Aggression {
    /// The same number of points for suits and notrump.
    pub fn both(points: f64) -> Self {
        Aggression { suits: points, notrump: points }
    }

    /// The aggression to the nearest eighths of a point, in which the
    /// judgement counts.
    pub fn in_eighths(self) -> Self {
        let round = |points: f64| (8.0 * points).round() / 8.0;
        Aggression { suits: round(self.suits), notrump: round(self.notrump) }
    }

    /// What is added to the count of our contract in `strain`.
    pub fn points(self, strain: Option<Suit>) -> f64 {
        if strain.is_some() { self.suits } else { self.notrump }
    }

    /// Whether a high card count may be taken for one of `least` to `most`
    /// in `strain`, as it is or as this bidder counts it.
    pub fn may_count(self, hcp: u8, strain: Option<Suit>, least: u8, most: u8) -> bool {
        let points = self.points(strain);
        let whole = if points > 0.0 { points.ceil() } else { points.floor() };
        (least..=most).contains(&hcp) || (least..=most).contains(&hcp.saturating_add_signed(whole as i8))
    }
}


/// Somebody with a name and a way of bidding, which the name says.
#[derive(Debug)]
pub struct Persona {
    pub name: &'static str,
    /// How many points too many they count their hand for.
    pub aggression: Aggression,
    /// How loosely they play the cards (the robot's `LoosePlay`).
    pub temperature: f64,
    /// How much they like each system, from 0 to 1, in the order of
    /// [`BiddingSystem::ALL`].
    pub likes: [f64; BiddingSystem::ALL.len()],
}

/// Everyone at the other tables, all of whom sit at two of them.  Their
/// numbers were drawn at random, once, about what each name says and a
/// favourite system, so that nobody is quite regular but everybody is always
/// the same.  Only Stella bids as the system says.
pub static PERSONAS: [Persona; 12] = [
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
    /// How loosely every persona but Percy plays the cards (the robot's `LoosePlay`).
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
        let mut everyone: Vec<&'static Persona> = Persona::everyone().collect();
        everyone.shuffle(&mut StdRng::seed_from_u64(cast));
        Seat::ALL.map(|seat| everyone[seat as usize]).into()
    }
}

/// Personas are the same when their names are, as there is one of each.
impl PartialEq for Persona {
    fn eq(&self, other: &Persona) -> bool {
        self.name == other.name
    }
}

impl Eq for Persona {}

