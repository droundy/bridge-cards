//! The points formula's sheet, a printable page: how to count, each
//! contract's threshold in real play, and the row of chances by how far the
//! count is from the threshold.  It is written from the same tables that the
//! bidder weighs, so it can never say other than what the bidder does.

use super::{chance_by_offset, count, percent_by_offset, slam_threshold, threshold, Counting, Play, FEWEST_TRICKS, REAL_PLAY_NOTRUMP, REAL_PLAY_SUIT, SHEET_OFFSETS, SHEET_WIDTH};
use crate::ai::knowledge::{Declarer, Knowledge};
use bridge_deck::{Cards, Suit};
use display_as::{with_template, DisplayAs, HTML};

/// The thresholds of the contracts that one side declares.
struct Side {
    /// Whether it is our side.
    ours: bool,
    /// For each level from 1 to 5: the thresholds at a suit by the declaring
    /// side's trumps (6 or fewer, 7, 8, 9, 10 or more), and at notrump (up to
    /// the three level).
    levels: Vec<([i32; 5], Option<i32>)>,
    /// For each number of tricks from [`FEWEST_TRICKS`] to 6, below the one
    /// level, for the chances of going down several: the number and its
    /// thresholds at a suit, as for `levels`, and at notrump.
    fewer: Vec<(usize, [i32; 5], i32)>,
}

/// A hand counted for an example: its count for four spades and for three
/// notrump, and the chance of each.
struct Example {
    hand: Cards,
    partner: Cards,
    spades: f64,
    spades_threshold: i32,
    spades_percent: f64,
    notrump: f64,
    notrump_threshold: i32,
    notrump_percent: f64,
}

/// The sheet: a page for a player to count by and to look up the chance of
/// making a contract, from the one level to slam, in real play.
pub struct Sheet {
    sides: [Side; 2],
    /// The thresholds of our small and grand slams, by the count for slams:
    /// the level, those at a suit as for [`Side::levels`], and at notrump.
    slams: [(usize, [i32; 5], i32); 2],
    /// The offsets from the threshold that the row prints, with the chance
    /// of making at each, in whole percent.
    offsets: Vec<(i32, u8)>,
    /// The chance of making, in percent, when a count at notrump is half a
    /// point below the threshold.
    half_below: f64,
    /// What a player adds when partner may hold more trumps than shown.
    unshown: f64,
    example: Example,
}

#[with_template("[%" "%]" "sheet.html")]
impl DisplayAs<HTML> for Sheet {}

/// The sheet's content, for its own page or within another such as the
/// bidding booklet, with its sections' headings at `level` (2 for `h2`) and
/// their parts' one below.
pub struct SheetBody<'a> {
    sheet: &'a Sheet,
    level: u8,
}

impl<'a> SheetBody<'a> {
    /// The content of `sheet`, with its sections' headings at `level`.
    pub fn new(sheet: &'a Sheet, level: u8) -> Self {
        SheetBody { sheet, level }
    }
}

#[with_template("[%" "%]" "sheet_body.html")]
impl DisplayAs<HTML> for SheetBody<'_> {}

impl Sheet {
    /// The sheet, from the tables the bidder weighs.
    pub fn new() -> Self {
        // A contract's thresholds at a suit, by the declaring side's trumps.
        type Threshold = fn(Play, bool, Option<usize>, usize) -> Option<i32>;
        let by_fit = |of: Threshold, ours: bool, tricks: usize| [6, 7, 8, 9, 10].map(|fit| of(Play::Real, ours, Some(fit), tricks).unwrap());
        let side = |ours: bool| Side {
            ours,
            levels: (1..=5)
                .map(|level| {
                    let tricks = level + 6;
                    (by_fit(threshold, ours, tricks), threshold(Play::Real, ours, None, tricks))
                })
                .collect(),
            fewer: (FEWEST_TRICKS..7)
                .map(|tricks| {
                    (tricks, by_fit(threshold, ours, tricks), threshold(Play::Real, ours, None, tricks).unwrap())
                })
                .collect(),
        };
        Sheet {
            sides: [side(true), side(false)],
            slams: [6, 7].map(|level| {
                (level, by_fit(slam_threshold, true, level + 6), slam_threshold(Play::Real, true, None, level + 6).unwrap())
            }),
            offsets: (-SHEET_OFFSETS..=SHEET_OFFSETS).map(|offset| (offset, percent_by_offset(offset))).collect(),
            half_below: 100.0 * chance_by_offset(-0.5),
            unshown: f64::from(super::UNSHOWN_TRUMPS),
            example: Example::new(),
        }
    }
}

impl Default for Sheet {
    fn default() -> Self {
        Self::new()
    }
}

impl Example {
    fn new() -> Self {
        let hand: Cards = "S AK52 H QJ93 D K C 8652".parse().unwrap();
        let partner: Cards = "S QJ43 H K2 D Q752 C A43".parse().unwrap();
        let knowledge = Knowledge::exact(hand, partner);
        let spades = count(Counting::Whole, &knowledge, Some(Suit::Spades), Declarer::Me);
        let notrump = count(Counting::Whole, &knowledge, None, Declarer::Me);
        let spades_threshold = threshold(Play::Real, true, Some(8), 10).unwrap();
        let notrump_threshold = threshold(Play::Real, true, None, 9).unwrap();
        let percent = |count: f64, threshold: i32| (100.0 * chance_by_offset(count - f64::from(threshold))).round();
        Example {
            hand,
            partner,
            spades,
            spades_threshold,
            spades_percent: percent(spades, spades_threshold),
            notrump,
            notrump_threshold,
            notrump_percent: percent(notrump, notrump_threshold),
        }
    }
}

/// A count or a chance as the sheet writes it: a whole number and any
/// eighths of one, as 26½.
fn number(x: f64) -> String {
    super::in_eighths(x)
}

/// An offset from the threshold, with its sign.
fn offset(offset: i32) -> String {
    match offset {
        _ if offset == -SHEET_OFFSETS => format!("≤ −{SHEET_OFFSETS}"),
        _ if offset == SHEET_OFFSETS => format!("≥ +{SHEET_OFFSETS}"),
        0 => "0".to_string(),
        _ if offset < 0 => format!("−{}", -offset),
        _ => format!("+{offset}"),
    }
}

/// Real play's cost in points, as the sheet writes it.
fn cost(points: f64) -> String {
    format!("{points:.2}").trim_end_matches('0').trim_end_matches('.').to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_sheets_example_counts_as_it_says() {
        let example = &Sheet::new().example;
        // 13 and 12 high-card points; the singleton diamond and partner's
        // fourth spade.
        assert_eq!((13, 12), (example.hand.values().hcp, example.partner.values().hcp));
        // The singleton king is not protected: ½ off each of its 2 points.
        assert_eq!(15, example.hand.values().shcp_in[Suit::Spades]);
        assert_eq!(13.0 - 1.0 + 3.0 + 12.0 + 1.0, example.spades);
        assert_eq!(13.0 + 12.0, example.notrump);
        assert_eq!((26, 75.0), (example.spades_threshold, example.spades_percent));
        assert_eq!((24, 63.0), (example.notrump_threshold, example.notrump_percent));
        assert_eq!(["26⅞", "23", "½", "−⅛"], [26.875, 23.0, 0.5, -0.125].map(number));
    }
}
