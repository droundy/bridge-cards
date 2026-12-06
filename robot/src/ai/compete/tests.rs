use super::*;
use crate::ai::datagen::{parse_call, parse_seat, parse_system};
use crate::ai::tricks::imps;
use crate::BiddingSystem;
use crate::{Seat, Seated};
use bridge_deck::Cards;
use rayon::prelude::*;

fn calls(text: &str) -> Vec<Bid> {
    text.split_whitespace().map(|c| parse_call(c).unwrap()).collect()
}

#[test]
fn it_weighs_passing_against_our_suits_up_to_game() {
    let table = BiddingSystem::Sayc.convention();
    // Partner opened 1H and the opponent on the right overcalled 2S; we hold
    // four hearts.
    let hand: Cards = "S 82 H KJ94 D A8432 C Q7".parse().unwrap();
    let situation = table.situation(&calls("1H 2S")).unwrap();
    let weighed = situation.weigh(&hand.values());
    assert_eq!((Bid::Pass, Bid::Suit(2, Suit::Spades)), (weighed[0].call, weighed[0].contract));
    for w in &weighed[1..] {
        assert!(matches!(w.call, Bid::Suit(3 | 4, Suit::Hearts)), "{w:?}");
    }
    let choice = situation.best(&hand.values());
    let best = weighed.iter().map(|w| w.score).fold(f64::MIN, f64::max);
    assert_eq!(best, weighed.iter().find(|w| w.call == choice).unwrap().score);
    assert!(weighed.iter().all(|w| (0.0..=1.0).contains(&w.chance)));
    // No judgement when the last contract is ours, or has been doubled.
    assert!(table.situation(&calls("1H 2S 3H P")).is_none());
    assert!(table.situation(&calls("1S")).is_some());
    assert!(table.situation(&calls("1S X")).is_none());
}

/// The final contract of `bids` from `dealer`, its declarer, and whether it
/// was doubled; or `None` if it was passed out.
fn final_contract(bids: &[Bid], dealer: Seat) -> Option<(Bid, Seat, bool)> {
    let last = bids.iter().rposition(|b| b.is_contract())?;
    let contract = bids[last];
    let side = dealer + last;
    let same = |a: Bid, b: Bid| match (a, b) {
        (Bid::Suit(_, x), Bid::Suit(_, y)) => x == y,
        (Bid::NT(_), Bid::NT(_)) => true,
        _ => false,
    };
    let first = (0..=last).find(|&i| (dealer + i == side || dealer + i == side + 2) && same(bids[i], contract)).unwrap();
    let doubled = bids[last + 1..].iter().any(|&b| b == Bid::Double || b == Bid::Redouble);
    Some((contract, dealer + first, doubled))
}

/// Our side's score in double dummy (as the data give it) of the auction
/// `bids` from `dealer`, for the side of `ours`.
fn our_score(record: &serde_json::Value, bids: &[Bid], dealer: Seat, ours: Seat) -> i32 {
    let Some((contract, declarer, doubled)) = final_contract(bids, dealer) else { return 0 };
    let strain = match contract {
        Bid::Suit(_, suit) => Some(suit),
        _ => None,
    };
    let s = crate::ai::datagen::STRAINS.iter().position(|&x| x == strain).unwrap();
    let tricks = record["tricks"][declarer.name()][s].as_u64().unwrap() as usize;
    let points = score(contract.level().unwrap(), strain, doubled, tricks);
    if declarer == ours || declarer == ours + 2 { points } else { -points }
}

/// `table` without its `Judged` entries: the table as it bid before them.
fn without_judgement(table: &Convention) -> Convention {
    let mut old = Convention::new("without judgement");
    for entry in table.entries() {
        if !matches!(entry, Convention::Judged { .. }) {
            old.add(entry.clone());
        }
    }
    old
}

/// Scores the `Judged` entries on the test deals (seed 0 mod 5) of
/// `TRICKS_DATA`, at most `COMPETE_DEALS` of them: each deal is bid by its
/// system's table, with one side's seats using the table as it is and the
/// other's the table without its `Judged` entries, and the other way round,
/// against all four without them; the final contracts are scored in double
/// dummy as the data give them.  Sheets has no `Judged` entries, so its
/// deals are left out.
#[test]
#[ignore = "bids thousands of deals for minutes"]
fn score_judged_entries() {
    let deals: usize = std::env::var("COMPETE_DEALS").map_or(usize::MAX, |d| d.parse().unwrap());
    let lines: Vec<String> = std::env::var("TRICKS_DATA")
        .expect("TRICKS_DATA")
        .split(',')
        .flat_map(|path| std::fs::read_to_string(path.trim()).unwrap().lines().map(String::from).collect::<Vec<_>>())
        .filter(|line| !line.contains(r#""system":"sheets""#) && serde_json::from_str::<serde_json::Value>(line).unwrap()["seed"].as_u64().unwrap().is_multiple_of(5))
        .take(deals)
        .collect();
    let tables: Vec<(BiddingSystem, std::sync::Arc<Convention>, Convention)> = [BiddingSystem::Sayc, BiddingSystem::TwoOverOne]
        .into_iter()
        .map(|system| {
            let table = system.convention();
            let old = without_judgement(&table);
            (system, table, old)
        })
        .collect();
    let started = std::time::Instant::now();
    let gains: Vec<[Option<i32>; 2]> = lines
        .par_iter()
        .map(|line| {
            let record: serde_json::Value = serde_json::from_str(line).unwrap();
            let system = parse_system(record["system"].as_str().unwrap()).unwrap();
            let dealer = parse_seat(record["dealer"].as_str().unwrap()).unwrap();
            let hand = |seat: Seat| record["hands"][seat.name()].as_str().unwrap().parse::<Cards>().unwrap();
            let hands = Seated::new([Seat::South, Seat::West, Seat::North, Seat::East].map(hand));
            let (_, table, old) = tables.iter().find(|(s, _, _)| *s == system).unwrap();
            let bid = |judging: [bool; 4]| {
                let mut bids: Vec<Bid> = Vec::new();
                while bids.len() < 4 || bids[bids.len() - 3..] != [Bid::Pass, Bid::Pass, Bid::Pass] {
                    let seat = dealer + bids.len();
                    let by: &Convention = if judging[seat as usize] { table } else { old };
                    bids.push(if bids.len() >= 60 { Bid::Pass } else { by.bid_for(&bids, &hands[seat].values()) });
                }
                bids
            };
            let plain = bid([false; 4]);
            [Seat::South, Seat::West].map(|side| {
                let judged = bid(std::array::from_fn(|i| i == side as usize || i == (side + 2) as usize));
                (judged != plain).then(|| imps(our_score(&record, &judged, dealer, side) - our_score(&record, &plain, dealer, side)))
            })
        })
        .collect();
    let changed: Vec<f64> = gains.iter().flatten().flatten().map(|&g| f64::from(g)).collect();
    let n = (gains.len() * 2) as f64;
    let mean = changed.iter().sum::<f64>() / changed.len().max(1) as f64;
    let variance = changed.iter().map(|g| (g - mean).powi(2)).sum::<f64>() / (changed.len().max(2) - 1) as f64;
    println!(
        "{} deals, each side judging in turn, in {:.0} s: {} auctions of {} changed ({:.1}%); the judging side gains {:+.3} IMPs a changed auction (standard error {:.3}), {:+.4} a deal",
        gains.len(),
        started.elapsed().as_secs_f64(),
        changed.len(),
        n,
        100.0 * changed.len() as f64 / n,
        mean,
        (variance / changed.len().max(1) as f64).sqrt(),
        changed.iter().sum::<f64>() / n
    );
}
