//! What the robots make of a hand that has been played, beside what the table
//! made of it, as a club shows its results after a session.
//!
//! It runs in the player's browser, so that the server does none of the work:
//! the server puts the finished game into the player's page, and a worker
//! there asks [`Comparison`] for the HTML to show.  The robot always bids and
//! plays the same way with the same cards, so everyone at the table is shown
//! the same results.

use crate::datagen::table_auction;
use crate::knowledge::{imps, score};
use crate::{Action, Bid, BiddingSystem, BridgeAi, GameState, PlayableHand, Seat};
use bridge_deck::{Card, Cards, Suit};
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
#[derive(Debug, Clone)]
struct Row {
    who: Who,
    /// The system whose table says what the calls mean.
    system: BiddingSystem,
    bids: Vec<Bid>,
    /// The cards in the order they were played, none for a passed out deal.
    plays: Vec<Card>,
}

/// The contract that an auction ends in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Contract {
    bid: Bid,
    /// `Bid::Double` or `Bid::Redouble` if it was left doubled or redoubled.
    doubling: Option<Bid>,
    declarer: Seat,
    /// The tricks that the declarer's side took.
    tricks: usize,
}

impl Contract {
    /// The score of North and South, not vulnerable, as the game has no
    /// vulnerability.
    fn ns_score(self) -> i32 {
        let (level, strain) = match self.bid {
            Bid::Suit(level, suit) => (level, Some(suit)),
            Bid::NT(level) => (level, None),
            _ => return 0,
        };
        let declarers = match self.doubling {
            Some(Bid::Redouble) => redoubled_score(level, strain, self.tricks),
            doubling => score(level, strain, doubling.is_some(), self.tricks),
        };
        if is_north_south(self.declarer) {
            declarers
        } else {
            -declarers
        }
    }
}

/// [`score`] for a redoubled contract.
fn redoubled_score(level: usize, strain: Option<Suit>, tricks: usize) -> i32 {
    let need = level + 6;
    if tricks < need {
        return 2 * score(level, strain, true, tricks);
    }
    let per = match strain {
        None | Some(Suit::Hearts | Suit::Spades) => 30,
        Some(_) => 20,
    };
    let contracted = 4 * (per * level as i32 + if strain.is_none() { 10 } else { 0 });
    let over = 200 * (tricks - need) as i32;
    let bonus = if contracted >= 100 { 300 } else { 50 };
    let slam = match level {
        6 => 500,
        7 => 1000,
        _ => 0,
    };
    contracted + over + bonus + slam + 100
}

fn is_north_south(seat: Seat) -> bool {
    matches!(seat, Seat::North | Seat::South)
}

/// The deal of `game` after the auction `bids`, before any card is played.
fn deal_of(game: &GameState<()>, system: BiddingSystem, bids: &[Bid]) -> GameState<()> {
    // A copy of `game` with its play undone, since `GameState::new` reads the
    // clock, which panics in the browser.
    let mut deal = game.without_connections();
    deal.system = system;
    deal.bids = bids.to_vec();
    deal.hands = game.original_hands;
    deal.played.clear();
    deal.tricks.clear();
    (deal.ns_tricks, deal.ew_tricks) = (0, 0);
    deal.shown_out = crate::no_cards();
    deal.lead = deal.find_declarer().map(Seat::next);
    deal.hand_done = deal.lead.is_none();
    deal
}

/// The cards that robots bidding by `system` play after the auction `bids`,
/// the same ones that a robot tab would choose.
fn robots_play(game: &GameState<()>, system: BiddingSystem, bids: &[Bid]) -> Vec<Card> {
    let mut deal = deal_of(game, system, bids);
    let mut robot = BridgeAi::with_system(system);
    let mut plays = Vec::with_capacity(52);
    while !deal.hand_done {
        let mut legal = deal.could_be_played();
        let card = match robot.play(&deal) {
            Action::Play(_, card) if legal.contains(card) => card,
            _ => legal.next().expect("a hand to play has a card"),
        };
        deal.play(card);
        plays.push(card);
    }
    plays
}

/// The results that a finished hand is compared by, for one player.
#[wasm_bindgen]
pub struct Comparison {
    game: GameState<()>,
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
        let table = Row {
            who: Who::Table,
            system: game.system,
            bids: game.bids.clone(),
            plays: game.tricks.iter().flat_map(|(_, cards)| *cards).collect(),
        };
        let mut comparison = Comparison {
            seat,
            rows: vec![table],
            game,
        };
        // The table's own system first, which a row that it shares with
        // others is played and explained by.
        let own = comparison.game.system;
        let others = BiddingSystem::ALL.into_iter().filter(|&s| s != own);
        for system in std::iter::once(own).chain(others) {
            comparison.add_robots(system);
        }
        let bids = comparison.game.bids.clone();
        if deal_of(&comparison.game, own, &bids).lead.is_some() {
            let plays = robots_play(&comparison.game, own, &bids);
            comparison.rows.push(Row {
                who: Who::TableAuction,
                system: own,
                bids,
                plays,
            });
        }
        Some(comparison)
    }

    /// Adds what robots make of the deal with `system`, to the row of another
    /// system if that one came to the same.
    fn add_robots(&mut self, system: BiddingSystem) {
        let game = &self.game;
        let bids = table_auction(&system.convention(), game.original_hands, game.dealer);
        let row = Row {
            who: Who::Robots(vec![system]),
            system,
            plays: robots_play(game, system, &bids),
            bids,
        };
        let result = self.contract(&row);
        let same = self.rows.iter().position(|other| {
            matches!(other.who, Who::Robots(_))
                && other.bids == row.bids
                && self.contract(other) == result
        });
        match same {
            Some(i) => {
                if let Who::Robots(systems) = &mut self.rows[i].who {
                    systems.push(system);
                }
            }
            None => self.rows.push(row),
        }
    }

    /// The position in `row` after `step` cards.
    fn position(&self, row: &Row, step: usize) -> GameState<()> {
        let mut deal = deal_of(&self.game, row.system, &row.bids);
        for &card in row.plays.iter().take(step) {
            deal.play(card);
        }
        deal
    }

    /// The contract and tricks of `row`, or `None` if it was passed out.
    fn contract(&self, row: &Row) -> Option<Contract> {
        let end = self.position(row, row.plays.len());
        let declarer = end.find_declarer()?;
        let last = row.bids.iter().rposition(|b| b.is_contract())?;
        let after = &row.bids[last..];
        let doubling = [Bid::Redouble, Bid::Double]
            .into_iter()
            .find(|call| after.contains(call));
        let tricks = if is_north_south(declarer) {
            end.ns_tricks
        } else {
            end.ew_tricks
        };
        Some(Contract {
            bid: row.bids[last],
            doubling,
            declarer,
            tricks,
        })
    }

    /// The score of `row` for the side of the player this is shown to.
    fn my_score(&self, row: &Row) -> i32 {
        let ns = self.contract(row).map_or(0, Contract::ns_score);
        if is_north_south(self.seat) {
            ns
        } else {
            -ns
        }
    }

    /// The match points that the player's table won against `row`.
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
        let cards = self.rows[selected].plays.len();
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

    /// The meaning of the call at `i` of the selected row's auction.
    fn meaning(&self, position: &GameState<()>, i: usize) -> Option<String> {
        position
            .bid_convention(&self.row().bids[..=i])
            .map(|meaning| format_as!(HTML, "" meaning).into_string())
    }

    /// The hand of `seat` in `position`, with the cards already played shown
    /// faintly.
    fn hand(&self, position: &GameState<()>, seat: Seat) -> PlayableHand {
        PlayableHand {
            seat,
            hand: position.hands[seat],
            playable: Cards::EMPTY,
            played_already: position.original_hands[seat] - position.hands[seat],
        }
    }

    /// The card in front of `seat` on the table.
    fn on_the_table(&self, position: &GameState<()>, seat: Seat) -> Option<Card> {
        let lead = position.lead?;
        position.played.get(seat - lead).copied()
    }
}

#[with_template("[%" "%]" "compare.html")]
impl<'a> DisplayAs<HTML> for Panel<'a> {}

#[cfg(test)]
mod tests;
