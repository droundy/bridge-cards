use super::*;
use crate::ai::datagen::{parse_call, records, Record};
use crate::ai::knowledge::imps;
use crate::BiddingSystem;
use crate::ai::Hand;
use crate::Seat;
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
    let hand = Hand::from("S 82 H KJ94 D A8432 C Q7".parse::<Cards>().unwrap());
    let situation = table.situation(&calls("1H 2S")).unwrap();
    let weighed = situation.weigh(&hand);
    assert_eq!((Bid::Pass, Bid::Suit(2, Suit::Spades)), (weighed[0].call, weighed[0].contract));
    for w in &weighed[1..] {
        assert!(matches!(w.call, Bid::Suit(3 | 4, Suit::Hearts) | Bid::NT(2 | 3)), "{w:?}");
    }
    let choice = situation.best(&hand);
    // The same hand after the same calls is dealt the same partners.
    assert_eq!(weighed[1].score, table.situation(&calls("1H 2S")).unwrap().weigh(&hand)[1].score);
    let best = weighed.iter().map(|w| w.score).fold(f64::MIN, f64::max);
    assert_eq!(best, weighed.iter().find(|w| w.call == choice).unwrap().score);
    assert!(weighed.iter().all(|w| (0.0..=1.0).contains(&w.chance)));
    // No judgement when the last contract is ours, or has been doubled.
    assert!(table.situation(&calls("1H 2S 3H P")).is_none());
    assert!(table.situation(&calls("1S")).is_some());
    assert!(table.situation(&calls("1S X")).is_none());
}

/// A judged call shows what the judgement bids it with, so that later
/// judgements, the advice and the dealt hands know it.
#[test]
fn a_judged_call_shows_its_bounds() {
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        let table = system.convention();
        // The overcall of 3H over 1S is judged, and shows six hearts.
        let bids = calls("1S 3H");
        assert!(matches!(table.refine(&bids), Some(Convention::Judging { .. })), "{system:?}");
        assert_eq!(6, table.shown_bounds(&bids, 1).0.length[Suit::Hearts], "{system:?}");
        // So the overcaller's partner, judging after 1S 3H 4S, weighs a heart
        // raise with as few as two.
        let situation = table.situation(&calls("1S 3H 4S")).unwrap();
        assert_eq!(6, situation.fewest(Suit::Hearts), "{system:?}");
        assert_eq!(2, situation.shortest(Suit::Hearts), "{system:?}");
    }
}

/// When the judgement weighs an auction, the robot makes the call that it
/// judges best of those that it may make, or the call of an entry that comes
/// before it in the table and fits: it never passes for want of a call that
/// fits.
#[test]
fn the_robot_makes_the_judgements_call_unless_an_entry_comes_first() {
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        let table = system.convention();
        let mut judged = 0;
        for (seed, hands, bids) in crate::ai::seeded_deals(table.clone(), 100) {
            for n in 0..bids.len() {
                let history = &bids[..n];
                let Some(situation) = table.situation(history) else { continue };
                let hand = Hand::from(hands[n % 4]);
                let best = situation.best(&hand);
                match table.choose(history, &hand) {
                    Some((bid, Convention::Judging { .. })) => {
                        assert_eq!(best, bid, "seed {seed} after {history:?}");
                        judged += 1;
                    }
                    Some(_) => {}
                    None => assert_eq!(Bid::Pass, best, "seed {seed} after {history:?}: the judgement's call does not fit"),
                }
            }
        }
        assert!(judged > 10, "{system:?}: only {judged} judged calls");
    }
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
fn our_score(record: &Record, bids: &[Bid], dealer: Seat, ours: Seat) -> i32 {
    let Some((contract, declarer, doubled)) = final_contract(bids, dealer) else { return 0 };
    let strain = match contract {
        Bid::Suit(_, suit) => Some(suit),
        _ => None,
    };
    let s = crate::ai::datagen::STRAINS.iter().position(|&x| x == strain).unwrap();
    let tricks = usize::from(record.tricks[declarer][s]);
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

/// Scores the `Judged` entries on the test deals (seed 0 mod 5) of the data
/// (`datagen::records`), at most `COMPETE_DEALS` of them: each deal is bid by
/// its system's table, with one side's seats using the table as it is and the
/// other's the table without its `Judged` entries, and the other way round,
/// against all four without them; the final contracts are scored in double
/// dummy as the data give them.  Sheets has no `Judged` entries, so its deals
/// are left out.
#[test]
#[ignore = "bids thousands of deals for minutes"]
fn score_judged_entries() {
    let deals: usize = std::env::var("COMPETE_DEALS").map_or(usize::MAX, |d| d.parse().unwrap());
    let records: Vec<Record> = records().into_iter().filter(|r| r.system != BiddingSystem::Sheets && r.is_test()).take(deals).collect();
    let tables: Vec<(BiddingSystem, std::sync::Arc<Convention>, Convention)> = [BiddingSystem::Sayc, BiddingSystem::TwoOverOne]
        .into_iter()
        .map(|system| {
            let table = system.convention();
            let old = without_judgement(&table);
            (system, table, old)
        })
        .collect();
    let started = std::time::Instant::now();
    let gains: Vec<[Option<i32>; 2]> = records
        .par_iter()
        .map(|record| {
            let (dealer, hands) = (record.dealer, &record.hands);
            let (_, table, old) = tables.iter().find(|(s, _, _)| *s == record.system).unwrap();
            let bid = |judging: [bool; 4]| {
                let mut bids: Vec<Bid> = Vec::new();
                while bids.len() < 4 || bids[bids.len() - 3..] != [Bid::Pass, Bid::Pass, Bid::Pass] {
                    let seat = dealer + bids.len();
                    let by: &Convention = if judging[seat as usize] { table } else { old };
                    bids.push(if bids.len() >= 60 { Bid::Pass } else { by.bid_for(&bids, &hands[seat].into()) });
                }
                bids
            };
            let plain = bid([false; 4]);
            [Seat::South, Seat::West].map(|side| {
                let judged = bid(std::array::from_fn(|i| i == side as usize || i == (side + 2) as usize));
                (judged != plain).then(|| imps(our_score(record, &judged, dealer, side) - our_score(record, &plain, dealer, side)))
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

