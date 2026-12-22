//! What the robots make of a hand that has been played, beside what the table
//! made of it, as a club shows its results after a session.
//!
//! It runs in the player's browser, so that the server does none of the work:
//! the server puts the finished game into the player's page, and a worker
//! there asks [`Comparison`] for the HTML to show.  With its play model the
//! robot always bids and plays the same way with the same cards, so everyone
//! at the table is shown the same results.

use crate::datagen::table_auction;
use crate::knowledge::imps;
use crate::{
    Action, AuctionTable, Bid, BiddingSystem, BridgeAi, Contract, GameState, PlayableHand, Seat, TrickCards,
};
use bridge_deck::{Card, Cards};
use display_as::{format_as, with_template, DisplayAs, HTML};
use wasm_bindgen::prelude::*;

/// Whose result a row is.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Who {
    /// The people at the table.
    Table,
    /// Robots bidding and playing by these systems, which all bid the same
    /// auction and took the same tricks.
    Robots(Vec<BiddingSystem>),
    /// Robots playing the table's auction, which tells the table's bidding
    /// from its card play.
    TableAuction,
}

impl Who {
    fn label(&self) -> String {
        match self {
            Who::Table => "Your table".into(),
            Who::Robots(systems) => {
                let names: Vec<&str> = systems.iter().map(|s| s.name()).collect();
                format!("Robots: {}", names.join(", "))
            }
            Who::TableAuction => "Robots play your auction".into(),
        }
    }
}

/// One way that the deal went.
struct Row {
    who: Who,
    /// The game as it ended.
    end: GameState<()>,
}

impl Row {
    /// The contract and tricks, or `None` if it was passed out.
    fn contract(&self) -> Option<Contract> {
        self.end.contract()
    }

    /// The cards in the order they were played, none for a passed out deal.
    fn plays(&self) -> Vec<Card> {
        self.end
            .tricks
            .iter()
            .flat_map(|(_, cards)| *cards)
            .collect()
    }

    /// The position after `step` of those cards.
    fn position(&self, step: usize) -> GameState<()> {
        let mut deal = self.end.without_connections();
        deal.rewind_play();
        for card in self.plays().into_iter().take(step) {
            deal.play(card);
        }
        deal
    }
}

/// The deal of `game` after the auction `bids`, before any card is played.
fn deal_of(game: &GameState<()>, system: BiddingSystem, bids: &[Bid]) -> GameState<()> {
    // A copy of `game`, since `GameState::new` reads the clock, which panics
    // in the browser.
    let mut deal = game.without_connections();
    deal.system = system;
    deal.bids = bids.to_vec();
    deal.rewind_play();
    deal
}

/// The deal as robots bidding by `system` play it out after the auction
/// `bids`, choosing the cards that a robot tab would.
fn robots_play(game: &GameState<()>, system: BiddingSystem, bids: &[Bid]) -> GameState<()> {
    let mut deal = deal_of(game, system, bids);
    let mut robot = BridgeAi::with_system(system);
    while !deal.hand_done {
        let mut legal = deal.could_be_played();
        let card = match robot.play(&deal) {
            Action::Play(_, card) if legal.contains(card) => card,
            _ => legal.next().expect("a hand to play has a card"),
        };
        deal.play(card);
    }
    deal
}

/// The results that a finished hand is compared by, for one player.
#[wasm_bindgen]
pub struct Comparison {
    /// The player they are shown to.
    seat: Seat,
    /// The table's own result first.
    rows: Vec<Row>,
}

impl Comparison {
    /// The comparison of `game` as `seat` is shown it, or `None` if its hand
    /// is not over.
    pub fn new(game: GameState<()>, seat: Seat) -> Option<Comparison> {
        if !game.hand_done {
            return None;
        }
        let mut comparison = Comparison {
            seat,
            rows: vec![Row {
                who: Who::Table,
                end: game.without_connections(),
            }],
        };
        // The table's own system first, which a row that it shares with
        // others is played and explained by.
        let own = game.system;
        let mut systems = BiddingSystem::ALL;
        systems.sort_by_key(|&system| system != own);
        for system in systems {
            comparison.add_robots(&game, system);
        }
        if comparison.rows[0].contract().is_some() {
            comparison.rows.push(Row {
                who: Who::TableAuction,
                end: robots_play(&game, own, &game.bids),
            });
        }
        Some(comparison)
    }

    /// Adds what robots make of the deal of `game` with `system`, to the row
    /// of another system if that one came to the same.
    fn add_robots(&mut self, game: &GameState<()>, system: BiddingSystem) {
        let bids = table_auction(&system.convention(), game.original_hands, game.dealer);
        let row = Row {
            who: Who::Robots(vec![system]),
            end: robots_play(game, system, &bids),
        };
        let same = self.rows.iter_mut().find(|other| {
            matches!(other.who, Who::Robots(_))
                && other.end.bids == row.end.bids
                && other.contract() == row.contract()
        });
        match same {
            Some(Row {
                who: Who::Robots(systems),
                ..
            }) => systems.push(system),
            _ => self.rows.push(row),
        }
    }

    /// The score of `row` for the side of the player this is shown to.
    fn my_score(&self, row: &Row) -> i32 {
        row.contract()
            .map_or(0, |contract| contract.score_for(self.seat))
    }

    /// The IMPs that the player's table won against `row`.
    fn my_imps(&self, row: &Row) -> i32 {
        imps(self.my_score(&self.rows[0]) - self.my_score(row))
    }
}

#[wasm_bindgen]
impl Comparison {
    /// [`Comparison::new`] from the JSON that the player's page holds.
    pub fn of(serialized_game: &str, serialized_seat: &str) -> Option<Comparison> {
        crate::utils::set_panic_hook();
        let game = serde_json::from_str(serialized_game).ok()?;
        let seat = serde_json::from_str(serialized_seat).ok()?;
        Comparison::new(game, seat)
    }

    /// The table of results, with the auction of the row `selected` (the
    /// first row of robots if none is) and, when `step` is given, the hands
    /// after that many of its cards have been played.  Clicking in it calls
    /// the page's `show_robots` with a row and a step.
    pub fn html(&self, selected: Option<usize>, step: Option<usize>) -> String {
        let selected = selected.unwrap_or(1).min(self.rows.len() - 1);
        let cards = self.rows[selected].plays().len();
        let panel = Panel {
            comparison: self,
            selected,
            step: step.map(|step| step.min(cards)),
        };
        format_as!(HTML, "" panel).into_string()
    }
}

/// What [`Comparison::html`] shows.
struct Panel<'a> {
    comparison: &'a Comparison,
    selected: usize,
    step: Option<usize>,
}

impl<'a> Panel<'a> {
    fn row(&self) -> &'a Row {
        &self.comparison.rows[self.selected]
    }
}

/// One of the four hands as the play is stepped through.
struct ReplayHand<'a> {
    position: &'a GameState<()>,
    seat: Seat,
}

impl ReplayHand<'_> {
    /// The cards, with those already played shown faintly.
    fn cards(&self) -> PlayableHand {
        let hand = self.position.hands[self.seat];
        PlayableHand {
            seat: self.seat,
            hand,
            playable: Cards::EMPTY,
            played_already: self.position.original_hands[self.seat] - hand,
        }
    }
}

#[with_template("[%" "%]" "compare-hand.html")]
impl<'a> DisplayAs<HTML> for ReplayHand<'a> {}

#[with_template("[%" "%]" "compare.html")]
impl<'a> DisplayAs<HTML> for Panel<'a> {}

#[cfg(test)]
mod tests;
