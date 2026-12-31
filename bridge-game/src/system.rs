//! The bidding systems that a table may play.  What each one's calls mean
//! is the robot's, which builds a table for each.
use serde::{Deserialize, Serialize};

/// The bidding system a table plays.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub enum BiddingSystem {
    /// The house conventions, the robot's `Convention::sheets`.
    Sheets,
    /// Standard American Yellow Card, `Convention::sayc`.  The system a
    /// table plays until its players change it.
    #[default]
    Sayc,
    /// Two-over-one game force, `Convention::two_over_one`.
    TwoOverOne,
}

impl BiddingSystem {
    /// Every system, in the order they are offered to players.
    pub const ALL: [BiddingSystem; 3] = [
        BiddingSystem::Sheets,
        BiddingSystem::Sayc,
        BiddingSystem::TwoOverOne,
    ];
    /// The name shown to players.
    pub fn name(self) -> &'static str {
        match self {
            BiddingSystem::Sheets => "Sheets",
            BiddingSystem::Sayc => "SAYC",
            BiddingSystem::TwoOverOne => "2/1",
        }
    }
    /// The system's name as a word that can be part of a path.
    pub fn slug(self) -> &'static str {
        match self {
            BiddingSystem::Sheets => "sheets",
            BiddingSystem::Sayc => "sayc",
            BiddingSystem::TwoOverOne => "two-over-one",
        }
    }
}
