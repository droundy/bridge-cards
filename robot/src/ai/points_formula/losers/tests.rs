use super::*;
use bridge_deck::Cards;

fn losers(a: &str, b: &str, strain: Option<Suit>) -> usize {
    let values = |hand: &str| hand.parse::<Cards>().unwrap().values();
    quick_losers(&values(a), &values(b), strain)
}

#[test]
fn top_cards_that_we_lack_cash_until_we_can_ruff() {
    let spades = Some(Suit::Spades);
    // Hearts: the ace and king are missing, and both hands follow twice.
    // Diamonds: the ace is missing.
    let (a, b) = ("S AKQ52 H QJ3 D K43 C A2", "S JT943 H 542 D QJ2 C K843");
    assert_eq!(3, losers(a, b, spades));
    // The same, but a singleton heart stops the king.
    assert_eq!(2, losers("S AKQ52 H QJ43 D K43 C A", "S JT943 H 5 D QJ52 C K83", spades));
    // And a void stops the ace.
    assert_eq!(1, losers("S AKQ52 H QJ43 D K432 C -", "S JT943 H - D QJ65 C K843", spades));
}

#[test]
fn trumps_lose_by_their_own_top_cards() {
    // The ace and king of trumps are missing from ten trumps: the defenders'
    // three may split with them apart, but one hand has two.
    assert_eq!(2, losers("S QJ952 H AK2 D AK2 C A2", "S T8743 H 543 D 543 C K3", Some(Suit::Spades)));
    // From eleven trumps they may fall together.
    assert_eq!(1, losers("S QJ9652 H AK2 D AK2 C A", "S T8743 H 543 D 543 C 32", Some(Suit::Spades)));
}

#[test]
fn at_notrump_a_suit_runs_once_the_top_cards_outlast_us() {
    // Two clubs each, the ace and king missing: the defenders have nine, so
    // one of them has five, all winners.
    assert_eq!(5, losers("S AKQJ H AKQ2 D AKJ C 32", "S 432 H J43 D Q432 C 54", None));
    // With the queen in a hand and three to follow with, only two cash.
    assert_eq!(2, losers("S AKQJ H AKQ D AKJ C Q32", "S 5432 H J43 D Q43 C 654", None));
    // A suit that neither hand holds.
    assert_eq!(7, losers("S AKQJ52 H AKQJ2 D AK C -", "S T9876 H T9876 D QJT C -", None));
}

#[test]
fn a_hand_with_no_trumps_cannot_ruff() {
    // Partner has no spade, so partner's void in hearts stops nothing, and my
    // three hearts all follow.
    assert_eq!(3, losers("S AKQJT98 H 432 D AK C A", "S - H - D QJT98765 C K5432", Some(Suit::Spades)));
}

/// Checks that the quick losers bound the tricks of the data: for every
/// declarer and strain of the deals that `TRICKS_DATA` names (or the
/// published data), how often more tricks were taken than 13 less the quick
/// losers, best play after the robot's opening lead.  Then it solves up to
/// `LOSER_SOLVES` (4000) of those again with the best lead, to tell a lead
/// that missed the defenders' winners from a count that is wrong, and prints
/// examples of the second.
#[test]
#[ignore = "reads the data and solves deals for minutes"]
fn check_quick_losers() {
    use crate::ai::datagen::{records, SEATS, STRAINS};
    use rayon::prelude::*;
    let solves: usize = std::env::var("LOSER_SOLVES").map_or(4000, |n| n.parse().unwrap());
    let records = records();
    // By notrump or not: the questions, those that the count limits, those
    // that took more than it allows, and among them those by two or more.
    let mut tally = [[0usize; 4]; 2];
    let mut over = Vec::new();
    for record in &records {
        for seat in SEATS {
            let Some(tricks) = record.solved(seat) else { continue };
            let (a, b) = (record.hands[seat].values(), record.hands[seat + 2].values());
            for (s, strain) in STRAINS.into_iter().enumerate() {
                let (taken, cap) = (usize::from(tricks[s]), 13 - quick_losers(&a, &b, strain));
                let t = &mut tally[usize::from(strain.is_none())];
                t[0] += 1;
                t[1] += usize::from(cap < 13);
                if taken > cap {
                    t[2] += 1;
                    t[3] += usize::from(taken > cap + 1);
                    over.push((record, seat, strain, cap, taken));
                }
            }
        }
    }
    for (name, t) in ["a suit", "notrump"].into_iter().zip(tally) {
        println!(
            "{name}: {} contracts, the count limits {:.1}%; {:.2}% take more than it allows after the robot's lead ({:.2}% two more or better)",
            t[0],
            100.0 * t[1] as f64 / t[0] as f64,
            100.0 * t[2] as f64 / t[0] as f64,
            100.0 * t[3] as f64 / t[0] as f64
        );
    }
    let step = over.len().div_ceil(solves).max(1);
    let solved: Vec<_> = over
        .par_iter()
        .step_by(step)
        .map(|&(record, seat, strain, cap, taken)| {
            let leader = seat.next();
            let best = 13 - bridge_solver::DoubleDummy::new(strain).tricks(std::array::from_fn(|n| record.hands[leader + n]));
            (record, seat, strain, cap, taken, best)
        })
        .collect();
    for notrump in [false, true] {
        let these: Vec<_> = solved.iter().filter(|x| x.2.is_none() == notrump).collect();
        let wrong: Vec<_> = these.iter().filter(|x| x.5 > x.3).collect();
        println!(
            "{}: of {} violations solved again with the best lead, {:.1}% still take more than the count allows ({:.1}% two more or better)",
            if notrump { "notrump" } else { "a suit" },
            these.len(),
            100.0 * wrong.len() as f64 / these.len().max(1) as f64,
            100.0 * wrong.iter().filter(|x| x.5 > x.3 + 1).count() as f64 / these.len().max(1) as f64
        );
        for &&&(record, seat, strain, cap, _, best) in wrong.iter().filter(|x| x.5 > x.3 + 1).take(4) {
            let hand = |n: usize| crate::ai::datagen::hand_text(record.hands[seat + n]);
            println!("  {strain:?}, count allows {cap}, takes {best}: declarer {} | dummy {} | leader {} | other {}", hand(0), hand(2), hand(1), hand(3));
        }
    }
}
