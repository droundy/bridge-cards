//! The running score over the hands of a table.  The page keeps it for the
//! tab as a blob that only this module reads: [`Comparison::scored`] gives
//! the blob with a hand added once its tables have all been played, and
//! [`Comparison::html`] shows it.
use super::people::{deal_hasher, percent, win_or_lose, Standing};
use super::Comparison;
use serde::{Deserialize, Serialize};
use std::hash::Hasher;
use wasm_bindgen::prelude::*;

/// The hands of a table scored so far, and their totals.
#[derive(Debug, Default, PartialEq, Serialize, Deserialize)]
pub(super) struct Running {
    /// Which deals they were, so that no hand is counted twice.
    deals: Vec<u64>,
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

    /// Adds the hand of `deal`, which did as `standing` says, unless it is
    /// counted already.
    pub(super) fn add(&mut self, deal: u64, standing: &Standing) {
        if !self.deals.contains(&deal) {
            self.deals.push(deal);
            self.matchpoints += standing.matchpoints();
            self.top += standing.top();
            self.imps += standing.imps;
        }
    }

    /// The running score in words, once there are two hands or more: with
    /// one, the hand's own standing says it all.
    pub(super) fn text(&self) -> Option<String> {
        let hands = self.deals.len();
        (hands >= 2).then(|| {
            let percent = percent(self.matchpoints, self.top);
            let imps = win_or_lose(self.imps);
            format!("Over {hands} hands here, you score {percent}% of the matchpoints against the other tables, and {imps} against their averages.")
        })
    }
}

#[wasm_bindgen]
impl Comparison {
    /// The blob of the running score over the hands of the table, which the
    /// page keeps and does not read: `running`, the blob it kept before (or
    /// an empty one), with this hand added if its tables have all been
    /// played and it is not counted already.
    pub fn scored(&self, running: &str) -> String {
        let mut running = Running::of(running);
        if let Some(standing) = self.standing().filter(|_| self.all_played()) {
            running.add(deal_hasher(&self.rows[0].end).finish(), &standing);
        }
        serde_json::to_string(&running).expect("a running score is always written")
    }
}
