//! What the player at a seat sees of their table, which the server sends
//! them for their page to draw.
use crate::{GameState, Preferences, Seat, Seated};
use serde::{Deserialize, Serialize};

/// What the player at a seat sees of their table, from which their page is
/// drawn: the server sends it, and the page's worker draws it in wasm
/// (bridge-player's `table_page`), so that the server does none of the work of saying
/// what the calls mean and giving the hint.
#[derive(Serialize, Deserialize)]
pub struct TableView {
    /// The player's seat.
    pub seat: Seat,
    /// The game as they may see it ([`GameState::seen_by`]).
    pub game: GameState<()>,
    pub preferences: Preferences,
    /// Whether the robots are playing at the table, in someone's browser.
    pub robots: bool,
    /// Whether the robot is acting for this player (`Action::ActForMe`).
    pub acting_for_me: bool,
    /// Who is in the video call.
    pub in_call: Seated<bool>,
    /// Who is counting the points (Count for me), which the others see.
    pub counting: Seated<bool>,
}

impl TableView {
    /// The message that sends the view to the page, as its worker reads it.
    pub fn message(&self) -> String {
        #[derive(Serialize)]
        struct Message<'a> {
            table: &'a TableView,
        }
        serde_json::to_string(&Message { table: self }).expect("a view is always written")
    }
}
