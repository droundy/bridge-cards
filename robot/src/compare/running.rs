//! The running score over the hands of a table.  The page keeps it for the
//! tab as a blob that only this module reads: [`Comparison::scored`] gives
//! the blob with a hand added once its tables have all been played, and
//! [`Comparison::html`] shows it.
use super::people::{imps_in_words, Standing};
use super::Comparison;
use crate::Seat;
use serde::{Deserialize, Serialize};
use std::hash::{Hash, Hasher};
use wasm_bindgen::prelude::*;

/// The hands of a table scored so far.
#[derive(Debug, Default, PartialEq, Serialize, Deserialize)]
pub(super) struct Running {
    hands: Vec<Hand>,
}

/// One hand's score against the other tables.
#[derive(Debug, PartialEq, Serialize, Deserialize)]
struct Hand {
    /// Which deal it was, so that no hand is counted twice.
    deal: u64,
    matchpoints: usize,
    top: usize,
    imps: i32,
}

impl Running {
    /// The running score that `blob` holds: none if it is empty, or is not
    /// one.
    pub(super) fn of(blob: &str) -> Running {
        serde_json::from_str(blob).unwrap_or_default()
    }

    /// The blob that holds it.
    pub(super) fn blob(&self) -> String {
        serde_json::to_string(self).expect("a running score is always written")
    }

    /// Adds the hand of `deal`, which did as `standing` says, unless it is
    /// counted already.
    pub(super) fn add(&mut self, deal: u64, standing: &Standing) {
        if self.hands.iter().all(|hand| hand.deal != deal) {
            self.hands.push(Hand { deal, matchpoints: standing.matchpoints(), top: standing.top(), imps: standing.imps() });
        }
    }

    /// The running score in words, once there are two hands or more: with
    /// one, the hand's own standing says it all.
    pub(super) fn text(&self) -> Option<String> {
        let hands = self.hands.len();
        if hands < 2 {
            return None;
        }
        let matchpoints: usize = self.hands.iter().map(|hand| hand.matchpoints).sum();
        let top: usize = self.hands.iter().map(|hand| hand.top).sum();
        let percent = (100.0 * matchpoints as f64 / top as f64).round();
        let imps: i32 = self.hands.iter().map(|hand| hand.imps).sum();
        let against = match imps.signum() {
            1 => format!("won {}", imps_in_words(imps)),
            -1 => format!("lost {}", imps_in_words(-imps)),
            _ => "are level in IMPs".to_string(),
        };
        Some(format!("Over {hands} hands here, against the other tables, you have {percent}% of the matchpoints, and {against}."))
    }
}

impl Comparison {
    /// Which deal this is, as the running score tells hands apart.
    fn deal(&self) -> u64 {
        let mut hasher = std::hash::DefaultHasher::new();
        for seat in Seat::ALL {
            self.rows[0].end.original_hands[seat].hash(&mut hasher);
        }
        hasher.finish()
    }

    /// The running score that `blob` holds, with this hand in it if its
    /// tables have all been played.
    pub(super) fn running(&self, blob: &str) -> Running {
        let mut running = Running::of(blob);
        if let Some(standing) = self.standing().filter(|_| self.all_played()) {
            running.add(self.deal(), &standing);
        }
        running
    }
}

#[wasm_bindgen]
impl Comparison {
    /// The blob of the running score over the hands of the table, which the
    /// page keeps and does not read: `running`, the blob it kept before (or
    /// an empty one), with this hand added if its tables have all been
    /// played and it is not counted already.
    pub fn scored(&self, running: &str) -> String {
        self.running(running).blob()
    }
}
