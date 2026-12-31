#[cfg(any(test, feature = "benchmarks"))]
pub use ai::{EnsemblePlay, PlayAI, PlayoutPlay};
pub use ai::{booklet, choose_play, has_play_model, legal_bids, Booklet, BridgeAi, Convention, Tables};
pub use bridge_game::*;
use bridge_deck::Cards;
#[cfg(test)]
use bridge_deck::Card;
use display_as::{with_template, DisplayAs, HTML, UTF8};

mod ai;
pub use ai::{datagen, knowledge, points_formula};
mod compare;
pub use compare::{Comparison, PersonaRobot};
pub mod page;
#[cfg(feature = "benchmarks")]
pub mod benches;
#[cfg(any(test, feature = "benchmarks"))]
mod situations;
mod utils;

/// What the robot makes of a game: the table its system bids by, what the
/// calls mean, the advice on the next call, and what the solver may know of
/// the hands in the play.  This is the work that is kept off the server.
pub trait Robot {
    /// The table that this game's system bids by on this board, whose
    /// judgement scores contracts by its vulnerability.
    fn table(&self) -> &'static std::sync::Arc<Convention>;
    /// The suit high card points of `cards`, the hand of `seat`, as "14 SHCP
    /// in ♥", in the suit its side most likely plays in: the trumps once its
    /// side has the contract in a suit, and otherwise its longest suit (a
    /// major, or the higher, of two as long).
    fn shcp_text(&self, seat: Seat, cards: Cards) -> display_as::FormattedString<HTML>;
    /// The position of the play for the solver: the hands of the player
    /// whose turn it is and the dummy, and what the play has shown of the
    /// others.
    fn starting(&self) -> Option<bridge_solver::Starting>;
    /// What the last of `bids` means.
    fn bid_convention(&self, bids: &[Bid]) -> Option<impl DisplayAs<HTML>>;
    /// What `bid` would mean after `oldbids`.
    fn bid_convention2(&self, bid: Bid, oldbids: &[Bid]) -> Option<impl DisplayAs<HTML>>;
    /// Advice for `seat` on its next bid, when it is that seat's turn to bid.
    fn bidding_advice(&self, seat: Seat) -> Option<impl DisplayAs<HTML>>;
}

impl<C> Robot for GameState<C> {
    fn table(&self) -> &'static std::sync::Arc<Convention> {
        self.system.table_at(self.vulnerable())
    }

    fn shcp_text(&self, seat: Seat, cards: Cards) -> display_as::FormattedString<HTML> {
        let values = cards.values();
        let ours = self.find_declarer().is_some_and(|declarer| declarer == seat || declarer == seat.next().next());
        let suit = self.trump().filter(|_| ours).unwrap_or_else(|| {
            bridge_deck::Suit::ALL.into_iter().max_by_key(|&suit| (values.length[suit], suit as u8)).unwrap()
        });
        display_as::format_as!(HTML, values.shcp_in[suit] " SHCP in " suit)
    }

    fn starting(&self) -> Option<bridge_solver::Starting> {
        let lead = self.lead?;
        let playing = self.turn()?;
        let mut unknown = self.hands[Seat::South]
            + self.hands[Seat::North]
            + self.hands[Seat::East]
            + self.hands[Seat::West];
        let mut hands = [Cards::EMPTY, Cards::EMPTY, Cards::EMPTY, Cards::EMPTY];
        // The solver's hands start with the leader of the trick.
        let place = |seat: Seat| seat - lead;
        unknown -= self.hands[playing];
        hands[place(playing)] = self.hands[playing];
        if self.played.len() < 4 {
            for (i, c) in self.played.iter().cloned().enumerate() {
                hands[i] += Cards::singleton(c);
                unknown -= Cards::singleton(c);
            }
        }
        bridge_solver::Starting { hands, unknown }.check();
        if let Some(dummy) = self.dummy() {
            hands[place(dummy)] += self.hands[dummy];
            unknown -= self.hands[dummy];
            // Two hands are hidden.  What is left of a suit that one of them
            // has shown out of is all in the other.
            let hidden: Vec<Seat> = (1..4)
                .map(|n| dummy + n)
                .filter(|&seat| seat != playing)
                .collect();
            for (void, other) in [(hidden[0], hidden[1]), (hidden[1], hidden[0])] {
                let rest = unknown & self.shown_out[void];
                hands[place(other)] += rest;
                unknown -= rest;
            }
            // What a robot's opening lead shows places the higher cards of
            // its suit (see `lead_facts`); a person may not keep the
            // conventions, so their lead places nothing.
            let lead = crate::ai::opening_lead::lead_facts(self).filter(|lead| self.names[lead.leader].not_human());
            if let Some(lead) = lead {
                if let Some(i) = hidden.iter().position(|&seat| seat == lead.leader) {
                    use crate::ai::opening_lead::LeadShows;
                    let (leader, other) = (place(lead.leader), place(hidden[1 - i]));
                    let above = unknown & Cards::higher_than(lead.card);
                    let gone = self.original_hands[lead.leader] - self.hands[lead.leader];
                    let need = match lead.shows {
                        LeadShows::Highest => 0,
                        LeadShows::FourthBest => 3usize.saturating_sub((gone & Cards::higher_than(lead.card)).len()),
                    };
                    let to = if need == 0 {
                        Some(other)
                    } else if need >= above.len() {
                        Some(leader)
                    } else {
                        None
                    };
                    // A robot's lead need not keep the conventions either
                    // (its leads are not made by them), and when what it
                    // would show is more than the hand holds, it shows
                    // nothing.
                    let holds = bridge_solver::Starting { hands, unknown }.tricks_remaining();
                    if let Some(to) = to.filter(|&to| hands[to].len() + above.len() <= holds) {
                        hands[to] += above;
                        unknown -= above;
                    }
                }
            }
            Some(bridge_solver::Starting { hands, unknown })
        } else {
            Some(bridge_solver::Starting { hands, unknown })
        }
    }
    fn bid_convention(&self, bids: &[Bid]) -> Option<impl DisplayAs<HTML>> {
        self.table().refine(bids).map(|c| c.description())
    }
    fn bid_convention2(&self, bid: Bid, oldbids: &[Bid]) -> Option<impl DisplayAs<HTML>> {
        self.table().refine2(bid, oldbids).map(|c| c.description())
    }
    fn bidding_advice(&self, seat: Seat) -> Option<impl DisplayAs<HTML>> {
        if self.bidder() != Some(seat) {
            return None;
        }
        Some(self.table().advice(&self.bids, self.hands[seat]))
    }
}

/// The auction of a game as a table, with what each call means.
pub struct AuctionTable<'a, C>(pub &'a GameState<C>);

#[with_template("[%" "%]" "auction.html")]
impl<'a, C> DisplayAs<HTML> for AuctionTable<'a, C> {}

/// A game's auction as seen from a seat: a column for each seat, starting
/// from the seat's left and ending with the seat itself, so that each
/// player's calls stay in the same column whoever deals.
pub struct AuctionFrom<'a, C>(pub &'a GameState<C>, pub Seat);

#[with_template("[%" "%]" "auction-from.html")]
impl<'a, C> DisplayAs<HTML> for AuctionFrom<'a, C> {}

/// The cards of a game's current trick, each in front of its player, to go
/// in an element of class `table`, as seen by the seat that is drawn at the
/// bottom, the second field.
pub struct TrickCards<'a, C>(pub &'a GameState<C>, pub Seat);

#[with_template("[%" "%]" "trick-cards.html")]
impl<'a, C> DisplayAs<HTML> for TrickCards<'a, C> {}

/// A hand as a player's page shows it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ShownHand(pub PlayableHand);

impl std::ops::Deref for ShownHand {
    type Target = PlayableHand;
    fn deref(&self) -> &PlayableHand {
        &self.0
    }
}

#[with_template("[%" "%]" "hand.html")]
impl DisplayAs<HTML> for ShownHand {}

#[test]
fn test_bidding_system_survives_redeal_and_serialization() {
    use display_as::format_as;
    let mut game = GameState::<()>::new();
    assert_eq!(BiddingSystem::Sayc, game.system);
    game.set_system(BiddingSystem::Sheets);
    game.redeal();
    assert_eq!(BiddingSystem::Sheets, game.system);
    // The convention that explains bids is the one chosen.
    assert_eq!(
        "Sheets",
        format_as!(HTML, game.table().name()).into_string()
    );

    let mut json: serde_json::Value = serde_json::to_value(&game).unwrap();
    assert_eq!(serde_json::json!("Sheets"), json["system"]);
    // A table serialized before systems existed gets the default system.
    json.as_object_mut().unwrap().remove("system");
    let old: GameState<()> = serde_json::from_value(json).unwrap();
    assert_eq!(BiddingSystem::default(), old.system);
}

/// Once declarer claims, every hand is shown, and the robot plays as best it
/// can with all of them known.  West leads to the last two tricks of 1NT,
/// and only the ♠A takes one, since a heart lets North in to win the last.
#[test]
fn after_a_claim_the_robot_plays_double_dummy() {
    let mut game = GameState::<()>::on_board(3);
    game.bids = vec![Bid::NT(1), Bid::Pass, Bid::Pass, Bid::Pass];
    game.hands = ["D A4", "S A H 2", "H A D 2", "H K D 3"].map(|hand| hand.parse().unwrap()).into();
    game.lead = Some(Seat::West);
    game.claimed = true;
    let action = ai::choose_play(&serde_json::to_string(&game).unwrap()).unwrap();
    assert_eq!(Action::Play(Seat::West, Card::SA), serde_json::from_str(&action).unwrap());
}

/// South declares 1NT with four tricks left and leads a spade.  West shows
/// out, and dummy wins the trick.
#[cfg(test)]
fn west_shows_out() -> GameState<()> {
    let mut game = GameState::<()>::on_board(3);
    game.bids = vec![Bid::NT(1), Bid::Pass, Bid::Pass, Bid::Pass];
    game.lead = Some(Seat::South);
    game.hands = ["S AJ82", "D 5432", "S K963", "S Q754"]
        .map(|hand| hand.parse().unwrap())
        .into();
    for card in [Card::S8, Card::D5, Card::S9, Card::S7] {
        game.play(card);
    }
    game
}

#[test]
fn test_starting_gives_a_suit_to_the_other_hidden_hand() {
    let hand = |cards: &str| cards.parse::<Cards>().unwrap();
    let mut game = west_shows_out();
    // Declarer leads from dummy, and knows that East has every missing spade.
    let east_has_the_spades = bridge_solver::Starting {
        hands: [hand("S K63"), hand("S Q54"), hand("S AJ2"), Cards::EMPTY],
        unknown: hand("D 432"),
    };
    assert_eq!(Some(Seat::South), game.turn());
    assert_eq!(Some(east_has_the_spades), game.starting());

    // East, a defender, knows that declarer has the spades East cannot see.
    game.play(Card::S3);
    assert_eq!(Some(Seat::East), game.turn());
    assert_eq!(Some(east_has_the_spades), game.starting());

    // West has seen nobody else show out, so learns nothing.
    game.play(Card::S4);
    game.play(Card::SJ);
    assert_eq!(Some(Seat::West), game.turn());
    assert_eq!(
        Some(bridge_solver::Starting {
            hands: [hand("S K63"), hand("S 4"), hand("S J"), hand("D 432")],
            unknown: hand("S AQ52"),
        }),
        game.starting()
    );
}

#[test]
fn test_robot_finesses_a_hand_known_to_hold_the_queen() {
    use ai::PlayAI;
    let mut game = west_shows_out();
    game.play(Card::S3);
    game.play(Card::S4);
    // East has the queen, so the jack wins, and then the ace and king.
    assert_eq!(Card::SJ, ai::RandomPlay.play(&game));
}

/// The tricks declarer takes when the robot bids and plays `hands` in every
/// seat, or `None` when the deal is passed out.  Declarer uses what has been
/// shown out only if `declarer_remembers`, and likewise the defenders.
#[cfg(test)]
fn declarer_tricks(
    game: &mut GameState<()>,
    ai: &mut BridgeAi,
    hands: Seated<Cards>,
    declarer_remembers: bool,
    defenders_remember: bool,
) -> Option<usize> {
    game.redeal();
    // On board 1, where nobody is vulnerable, whatever board came before.
    game.board = 1;
    game.dealer = Seat::South;
    game.hands = hands;
    game.original_hands = hands;
    while game.bidder().is_some() {
        let Action::Bid(_, bid) = ai.play(game) else {
            unreachable!()
        };
        game.bids.push(bid);
    }
    let declarer = game.find_declarer()?;
    game.lead = Some(declarer.next());
    while let Some(turn) = game.turn() {
        let remembers = if turn == declarer {
            declarer_remembers
        } else {
            defenders_remember
        };
        let shown_out = game.shown_out;
        let tricks = std::mem::take(&mut game.tricks);
        if !remembers {
            game.shown_out = Seated::new([Cards::EMPTY; 4]);
        } else {
            game.tricks = tricks.clone();
        }
        let Action::Play(_, card) = ai.play(game) else {
            unreachable!()
        };
        game.shown_out = shown_out;
        game.tricks = tricks;
        game.play(card);
    }
    Some(match declarer {
        Seat::North | Seat::South => game.ns_tricks,
        Seat::East | Seat::West => game.ew_tricks,
    })
}

/// Measure what remembering shown-out suits is worth, over the seeded deals
/// `VOID_FIRST..VOID_FIRST + VOID_DEALS`.  Each deal is played four times, and
/// the tricks declarer took are written to the file named by `VOID_REPORT`:
/// twice with nobody remembering, to show the noise, once with only declarer
/// remembering, and once with only the defenders.
#[test]
#[ignore]
fn measure_remembering_voids() {
    use rand::SeedableRng;
    let var =
        |name: &str, default: u64| std::env::var(name).map_or(default, |n| n.parse().unwrap());
    let first = var("VOID_FIRST", 0);
    let mut ai = BridgeAi::new();
    let mut game = GameState::<()>::new();
    let mut out = String::new();
    for seed in first..first + var("VOID_DEALS", 100) {
        let mut rng = rand::rngs::StdRng::seed_from_u64(seed);
        let mut deck = Cards::ALL;
        let mut deal = || deck.pick_rng(&mut rng, 13).unwrap();
        let hands: Seated<Cards> = [deal(), deal(), deal(), deal()].into();
        let mut tricks =
            |declarer, defenders| declarer_tricks(&mut game, &mut ai, hands, declarer, defenders);
        if let Some(nobody) = tricks(false, false) {
            out.push_str(&format!(
                "{seed} {nobody} {} {} {}\n",
                tricks(false, false).unwrap(),
                tricks(true, false).unwrap(),
                tricks(false, true).unwrap(),
            ));
        }
    }
    std::fs::write(std::env::var("VOID_REPORT").unwrap(), out).unwrap();
}
