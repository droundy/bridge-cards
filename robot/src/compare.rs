//! What other tables make of a hand that has been played, beside what the
//! player's own table made of it, as a club shows its results after a
//! session.  Robots with names sit at the other tables ([`people`]).
//!
//! It runs in the player's browser, so that the server does none of the work:
//! the server puts the finished game into the player's page, and a worker
//! there asks [`Comparison`] for the HTML to show.  With their play model the
//! others always bid and play the same way with the same cards, so everyone
//! at the table is shown the same results.

use crate::ai::PlayAI;
use crate::knowledge::imps;
use crate::{
    AuctionTable, Bid, BiddingSystem, Contract, GameState, PlayableHand, Seat, Seated, TrickCards,
};
use bridge_deck::{Card, Cards};
use display_as::{format_as, with_template, DisplayAs, HTML};
use std::cmp::Ordering;
use wasm_bindgen::prelude::*;

/// Whose result a row is.
#[derive(Debug, Clone, PartialEq)]
enum Who {
    /// The people at the table.
    Table,
    /// A table of these people ([`people`]).
    People(Seated<&'static people::Persona>),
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

/// The `deal` as `player` plays all four hands out.
fn play_out(mut deal: GameState<()>, player: &mut impl PlayAI) -> GameState<()> {
    while !deal.hand_done {
        let mut legal = deal.could_be_played();
        let card = player.play(&deal);
        deal.play(if legal.contains(card) { card } else { legal.next().expect("a hand to play has a card") });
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
        Some(Comparison {
            seat,
            rows: vec![Row {
                who: Who::Table,
                end: game.without_connections(),
            }],
        })
    }

    /// The rows by their numbers, the best score for the player's side first,
    /// as on a club's traveller, with the player's own table before others of
    /// the same score.
    fn by_score(&self) -> Vec<usize> {
        let mut rows: Vec<usize> = (0..self.rows.len()).collect();
        rows.sort_by_key(|&i| std::cmp::Reverse(self.my_score(&self.rows[i])));
        rows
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

    /// Adds one more table of people after the other rows, if there are
    /// more to come, and says whether there were.  Each takes a while, so
    /// the page shows them as they come.
    pub fn another_table(&mut self) -> bool {
        let more = self.tables() < people::TABLES;
        if more {
            self.add_people();
        }
        more
    }

    /// The table of results, with the auction of the row `selected` (the
    /// player's own table if none is) and, when `step` is given, the hands
    /// after that many of its cards have been played.  Clicking in it calls
    /// the page's `show_robots` with a row and a step.
    pub fn html(&self, selected: Option<usize>, step: Option<usize>) -> String {
        let selected = selected.unwrap_or(0).min(self.rows.len() - 1);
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

    /// The line of the table of results for row `i`.
    fn line(&'a self, i: usize) -> ResultRow<'a> {
        ResultRow { panel: self, i }
    }

    /// Who sat at the table whose auction is shown, if they were people.
    fn players(&self) -> Option<String> {
        match &self.row().who {
            Who::People(players) => Some(people::introduced(players)),
            _ => None,
        }
    }
}

/// A line of the table of results: the row numbered `i`.
struct ResultRow<'a> {
    panel: &'a Panel<'a>,
    i: usize,
}

impl ResultRow<'_> {
    /// The classes of the line, by which it is styled.
    fn class(&self) -> &'static str {
        match (self.i == self.panel.selected, self.i == 0) {
            (true, true) => "pick mine selected",
            (true, false) => "pick selected",
            (false, true) => "pick mine",
            (false, false) => "pick",
        }
    }
}

/// How `contract` came out, as players write it: "=" when it just made, and
/// otherwise the tricks over or under.
fn made(contract: &Contract) -> String {
    let needed = 6 + contract.bid.level().expect("a contract has a level");
    match contract.tricks.cmp(&needed) {
        Ordering::Equal => "=".into(),
        Ordering::Greater => format!("+{}", contract.tricks - needed),
        Ordering::Less => format!("−{}", needed - contract.tricks),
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

#[with_template("[%" "%]" "compare-row.html")]
impl<'a> DisplayAs<HTML> for ResultRow<'a> {}

#[with_template("[%" "%]" "compare.html")]
impl<'a> DisplayAs<HTML> for Panel<'a> {}

mod people;

#[cfg(test)]
mod tests;
