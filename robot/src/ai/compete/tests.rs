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
    // No judgement when the last contract has been doubled, or when it is
    // our own and the auction would end, or before anybody has bid.
    assert!(table.situation(&calls("1H 2S X P")).is_none());
    assert!(table.situation(&calls("1S X")).is_none());
    assert!(table.situation(&calls("P P")).is_none());
    assert!(table.situation(&calls("1S")).is_some());
    // When partner's contract stands, passing leaves it, against the bids
    // that nothing else describes (here the raises are the contract rules').
    let situation = table.situation(&calls("1H P 2H P")).unwrap();
    assert!(situation.standing_is_ours());
    let weighed = situation.weigh(&Hand::from("S A8 H KJ94 D AQ9843 C 7".parse::<Cards>().unwrap()));
    assert_eq!((Bid::Pass, Bid::Suit(2, Suit::Hearts)), (weighed[0].call, weighed[0].contract));
    assert!(weighed[0].chance > 0.8, "{weighed:?}");
    let diamonds = weighed.iter().find(|w| w.call == Bid::Suit(3, Suit::Diamonds)).unwrap();
    assert!(diamonds.chance > 0.5, "{weighed:?}");
}

/// The judgement does not pass partner's forcing bid: when it would rather
/// pass, it leaves the call to the rest of the table, and when nothing there
/// fits, it makes the best of the bids that it weighs.
#[test]
fn it_does_not_pass_a_forcing_bid() {
    let table = BiddingSystem::Sayc.convention();
    // A new suit by responder forces opener.
    let bids = calls("1D P 1S P");
    assert!(table.check_forcing(&bids[..3]) >= crate::ai::Forcing::Forcing);
    let mut passed = bids.clone();
    passed.push(Bid::Pass);
    assert!(!weighs(&table, &passed));
    assert!(!matches!(table.refine(&passed), Some(Convention::Judging { .. })));
    let situation = table.situation(&bids).unwrap();
    assert!(situation.calls.iter().any(|&call| call != Bid::Pass), "{:?}", situation.calls);
    let matcher = table.matcher(&bids);
    let mut rng = <rand::rngs::StdRng as rand::SeedableRng>::seed_from_u64(0);
    let mut forced = 0;
    for _ in 0..200 {
        let hand = Hand::from({ let mut all = Cards::ALL; all.pick_rng(&mut rng, 13).unwrap() });
        // Of its own choice, the judgement bids only games here.
        let best = situation.best(&hand);
        assert!(best == Bid::Pass || is_game(best), "{best:?} with {}", hand.cards);
        // Its last resort is a bid, when it weighs one for the hand.
        let last = situation.forced_bid(&hand);
        assert!(last.is_none_or(|bid| bid != Bid::Pass && situation.calls.contains(&bid)), "{last:?} with {}", hand.cards);
        let chosen = table.choose(&bids, &hand);
        if last.is_some() {
            assert!(chosen.as_ref().is_some_and(|(call, _)| *call != Bid::Pass), "{chosen:?} with {}", hand.cards);
        }
        // A replay of the auction agrees.
        let call = chosen.as_ref().map_or(Bid::Pass, |(call, _)| *call);
        assert_eq!(call, matcher.bid_for(&hand), "with {}", hand.cards);
        assert!(matcher.makes(&hand, call), "{call:?} with {}", hand.cards);
        forced += usize::from(best == Bid::Pass && call == last.unwrap_or(Bid::Pass) && call != Bid::Pass);
    }
    assert!(forced > 0);
}

/// Where the judgement does not weigh the calls, as after a double, the
/// natural bids up to game that came before it describe them; where it does,
/// they do not.
#[test]
fn natural_bids_up_to_game_describe_the_auctions_that_are_not_judged() {
    let natural = |table: &Convention, auction: &str| {
        let bids = calls(auction);
        assert!(!weighs(table, &bids), "{auction}");
        matches!(table.refine(&bids), Some(Convention::Natural { .. }))
    };
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne, BiddingSystem::Sheets] {
        let table = system.convention();
        // Nine trumps over a double, and a game after partner's takeout double.
        assert!(natural(&table, "1S 2H 2S X 3S"), "{system:?}");
        assert!(natural(&table, "1S X P 4H"), "{system:?}");
        // Without a double, the judgement weighs the call.
        let judged = calls("1S 2H 2S P 3S");
        assert!(weighs(&table, &judged), "{system:?}");
        assert!(!matches!(table.refine(&judged), Some(Convention::Natural { .. })), "{system:?}");
    }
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

#[test]
fn it_responds_to_a_judged_bid_by_passing_or_raising_it() {
    let table = BiddingSystem::Sayc.convention();
    // Partner's 3H over the opening 1S was the judgement's, and the opener's
    // partner has passed.
    assert!(matches!(table.refine(&calls("1S 3H")), Some(Convention::Judging { .. })));
    let situation = table.situation(&calls("1S 3H P")).unwrap();
    assert_eq!(Some(Bid::Suit(3, Suit::Hearts)), situation.responding_to());
    let hand = Hand::from("S KJ852 H A732 D AT7 C Q".parse::<Cards>().unwrap());
    let weighed = situation.weigh(&hand);
    assert_eq!(vec![Bid::Pass, Bid::Suit(4, Suit::Hearts)], weighed.iter().map(|w| w.call).collect::<Vec<_>>());
    assert_eq!(Bid::Suit(3, Suit::Hearts), weighed[0].contract);
    assert!(weighed.iter().all(|w| (0.0..=1.0).contains(&w.chance)));
    assert!(weighed[1].chance < weighed[0].chance, "4H makes less often than 3H");
    assert_eq!(Bid::Suit(4, Suit::Hearts), situation.best(&hand));
    // Nothing to raise to below game after partner's judged game.
    assert!(table.situation(&calls("1S 4H P")).is_none_or(|s| s.responding_to().is_none()));
}

/// A bid invites only when there was a cheaper way to play in its strain.
#[test]
fn a_bid_invites_only_when_a_cheaper_one_would_have_done() {
    let table = BiddingSystem::Sayc.convention();
    let invites = |auction: &str, call: &str| table.situation(&calls(auction)).unwrap().is_invitation(parse_call(call).unwrap());
    // Over their 2H, 2S is the cheapest way to play in spades, and 3S is not.
    assert!(!invites("1D P 1S 2H", "2S"));
    assert!(invites("1D P 1S 2H", "3S"));
    // Raising partner's spades, which we could have passed.
    assert!(invites("1D 1H 1S P", "2S"));
    // The same in notrump.
    assert!(!invites("1H 1S", "1N"));
    assert!(invites("1H 1S", "2N"));
    // A game leaves nothing to invite.
    assert!(!invites("1D P 1S 2H", "4S"));
}

/// Partner reads a judged bid as the bidder's hands in the auction's deals
/// with which the judgement makes it, and the bid shows their points.
#[test]
fn partner_reads_a_judged_bid_as_the_hands_that_make_it() {
    let table = BiddingSystem::Sayc.convention();
    let Some(Convention::Judging { situation, call, .. }) = table.refine(&calls("1S 3H")) else { panic!("3H is not judged") };
    let samples = situation.samples(call);
    assert!(!samples.is_empty(), "{samples:?}");
    assert!(samples.iter().all(|s| s.length >= 6), "{samples:?}");
    // A hand that makes it is among their points, and the bid shows them.
    let hand = Hand::from("S 4 H KQJT854 D K93 C 93".parse::<Cards>().unwrap());
    assert_eq!(call, situation.best(&hand));
    let (min, max) = situation.bounds(call);
    assert!((min.hcp..=max.hcp).contains(&hand.hcp), "{:?}", (min.hcp, max.hcp));
    assert!(samples.iter().all(|s| (min.hcp..=max.hcp).contains(&s.hcp)));
    // Partner, responding, sees what the bidder took partner for.
    let (assumed, _) = table.situation(&calls("1S 3H P")).unwrap().assumed(&hand).unwrap();
    assert!(assumed > 5.0 && assumed < 15.0, "{assumed}");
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
/// `bids` from `dealer`, for the side of `ours`; if `penalised`, a contract
/// that goes two or more down is scored doubled, as opponents who saw
/// every good penalty would make it.
fn our_score(record: &Record, bids: &[Bid], dealer: Seat, ours: Seat, penalised: bool) -> i32 {
    let Some((contract, declarer, doubled)) = final_contract(bids, dealer) else { return 0 };
    let strain = match contract {
        Bid::Suit(_, suit) => Some(suit),
        _ => None,
    };
    let s = crate::ai::datagen::STRAINS.iter().position(|&x| x == strain).unwrap();
    let tricks = usize::from(record.tricks[declarer][s]);
    let level = contract.level().unwrap();
    let points = score(level, strain, doubled || (penalised && tricks + 2 <= level + 6), tricks);
    if declarer == ours || declarer == ours + 2 { points } else { -points }
}

/// `table` without its `Judged` entry: the table as it bid before it, with
/// the natural bids up to game that it keeps for the auctions that the
/// judgement does not weigh describing them all.
fn without_judgement(table: &Convention) -> Convention {
    let mut old = Convention::new("without judgement");
    for entry in table.entries().iter().filter(|e| !matches!(e, Convention::Judged { .. })) {
        old.add(entry.clone());
    }
    old
}

/// Scores the `Judged` entries on the test deals (seed 0 mod 5) of the data
/// (`datagen::records`), at most `COMPETE_DEALS` of them: each deal is bid by
/// its system's table, with one side's seats using the table as it is and the
/// other's the table without its `Judged` entries and with the natural bids
/// that they replaced ([`without_judgement`]), and the other way round,
/// against all four without them; the final contracts are scored in double
/// dummy as the data give them.
#[test]
#[ignore = "bids thousands of deals for minutes"]
fn score_judged_entries() {
    let deals: usize = std::env::var("COMPETE_DEALS").map_or(usize::MAX, |d| d.parse().unwrap());
    let records: Vec<Record> = records().into_iter().filter(|r| r.is_test()).take(deals).collect();
    let tables: Vec<(BiddingSystem, std::sync::Arc<Convention>, Convention)> = BiddingSystem::ALL
        .into_iter()
        .map(|system| {
            let table = system.convention();
            let old = without_judgement(&table);
            (system, table, old)
        })
        .collect();
    let started = std::time::Instant::now();
    let gains: Vec<[Option<[i32; 2]>; 2]> = records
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
                (judged != plain).then(|| [false, true].map(|penalised| imps(our_score(record, &judged, dealer, side, penalised) - our_score(record, &plain, dealer, side, penalised))))
            })
        })
        .collect();
    // The gain of each side's auction in each deal, so that runs with other
    // settings can be compared deal by deal.
    if let Some(path) = std::env::var_os("COMPETE_OUT") {
        let lines: Vec<String> = gains.iter().map(|g| g.map(|g| g.map_or("-".to_string(), |g| format!("{}/{}", g[0], g[1]))).join(" ")).collect();
        std::fs::write(path, lines.join("\n")).unwrap();
    }
    let report = |name: &str, gains: &[[Option<[i32; 2]>; 2]]| {
        for (k, scoring) in ["undoubled", "doubled when two or more down"].into_iter().enumerate() {
            let changed: Vec<f64> = gains.iter().flatten().flatten().map(|g| f64::from(g[k])).collect();
            let n = (gains.len() * 2) as f64;
            let mean = changed.iter().sum::<f64>() / changed.len().max(1) as f64;
            let variance = changed.iter().map(|g| (g - mean).powi(2)).sum::<f64>() / (changed.len().max(2) - 1) as f64;
            println!(
                "{name}: {} deals, each side judging in turn, in {:.0} s, scored {scoring}: {} auctions of {} changed ({:.1}%); the judging side gains {:+.3} IMPs a changed auction (standard error {:.3}), {:+.4} a deal",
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
    };
    report("All systems", &gains);
    for system in BiddingSystem::ALL {
        let of: Vec<[Option<[i32; 2]>; 2]> = records.iter().zip(&gains).filter(|(r, _)| r.system == system).map(|(_, g)| *g).collect();
        report(&format!("{system:?}"), &of);
    }
}

/// How the judged bids of the test deals read, at most `COMPETE_DEALS` of
/// them, bid by their systems' tables: how often the band of each bid
/// ([`Situation::samples`]) holds the points of the hand that made it, how
/// long reading a bid and responding to it take, how often the response
/// raises, and how many judged bids make less than half the time, by level,
/// with what they would cost if doubled when down, double dummy.
#[test]
#[ignore = "bids thousands of deals"]
fn read_judged_bids() {
    let deals: usize = std::env::var("COMPETE_DEALS").map_or(2000, |d| d.parse().unwrap());
    let records: Vec<Record> = records().into_iter().filter(|r| r.system != BiddingSystem::Sheets && r.is_test()).take(deals).collect();
    #[derive(Default)]
    struct Count {
        bids: usize,
        read_as_made: usize,
        within: usize,
        reading: f64,
        responses: usize,
        raises: usize,
        responding: f64,
        doubtful: [usize; 6],
        doubtful_down: [usize; 6],
        doubled_cost: [i32; 6],
    }
    let counts: Vec<Count> = records
        .par_iter()
        .map(|record| {
            let mut count = Count::default();
            let table = record.system.table();
            let mut bids: Vec<Bid> = Vec::new();
            while bids.len() < 4 || bids[bids.len() - 3..] != [Bid::Pass, Bid::Pass, Bid::Pass] {
                let seat = record.dealer + bids.len();
                let hand = Hand::from(record.hands[seat]);
                let started = std::time::Instant::now();
                let bid = if bids.len() >= 60 { Bid::Pass } else { table.bid_for(&bids, &hand) };
                let took = started.elapsed().as_secs_f64();
                bids.push(bid);
                let Some(Convention::Judging { situation, call, .. }) = table.refine(&bids) else { continue };
                if situation.responding_to().is_some() {
                    count.responses += 1;
                    count.responding += took;
                    count.raises += usize::from(call != Bid::Pass);
                    continue;
                }
                if call == Bid::Pass {
                    continue;
                }
                count.bids += 1;
                // A situation made afresh, so that its deals and readings are
                // worked out again and timed.
                let fresh = Situation::new(table, &bids[..bids.len() - 1], situation.calls[1..].to_vec()).unwrap();
                let started = std::time::Instant::now();
                fresh.band(call);
                count.reading += started.elapsed().as_secs_f64();
                let (least, most) = situation.bounds(call);
                count.read_as_made += usize::from(situation.samples(call).iter().any(|s| s.hcp == hand.hcp));
                count.within += usize::from((least.hcp..=most.hcp).contains(&hand.hcp));
                let w = situation.weigh(&hand).into_iter().find(|w| w.call == call).unwrap();
                if w.chance < 0.5 {
                    let (level, strain) = (call.level().unwrap(), trump(call));
                    count.doubtful[level - 1] += 1;
                    let s = crate::ai::datagen::STRAINS.iter().position(|&x| x == strain).unwrap();
                    let tricks = usize::from(record.tricks[seat][s]);
                    if tricks < level + 6 {
                        count.doubtful_down[level - 1] += 1;
                        count.doubled_cost[level - 1] += imps(score(level, strain, false, tricks) - score(level, strain, true, tricks));
                    }
                }
            }
            count
        })
        .collect();
    let total = counts.into_iter().fold(Count::default(), |mut t, c| {
        t.bids += c.bids;
        t.read_as_made += c.read_as_made;
        t.within += c.within;
        t.reading += c.reading;
        t.responses += c.responses;
        t.raises += c.raises;
        t.responding += c.responding;
        for l in 0..6 {
            t.doubtful[l] += c.doubtful[l];
            t.doubtful_down[l] += c.doubtful_down[l];
            t.doubled_cost[l] += c.doubled_cost[l];
        }
        t
    });
    println!(
        "{} deals: {} judged bids, {:.1}% made with points among those of the hands they read as, {:.1}% within their bounds, {:.1} ms an auction's readings; {} responses, {} raises, {:.1} ms a response",
        records.len(),
        total.bids,
        100.0 * total.read_as_made as f64 / total.bids.max(1) as f64,
        100.0 * total.within as f64 / total.bids.max(1) as f64,
        1000.0 * total.reading / total.bids.max(1) as f64,
        total.responses,
        total.raises,
        1000.0 * total.responding / total.responses.max(1) as f64
    );
    let sayc = BiddingSystem::Sayc.convention();
    if let Some(Convention::Judging { situation, call, .. }) = sayc.refine(&calls("1S 3H")) {
        println!("1S (3H) reads as {} hands of {:?} high-card points", situation.samples(call).len(), situation.band(call));
    } else {
        println!("1S (3H) is not judged");
    }
    for l in 0..6 {
        if total.doubtful[l] > 0 {
            println!(
                "level {}: {} judged bids make less than half the time, {} go down double dummy, costing {} IMPs more if doubled",
                l + 1,
                total.doubtful[l],
                total.doubtful_down[l],
                total.doubled_cost[l]
            );
        }
    }
}

/// How long settling an auction takes, and what it settles: run with
/// `JUDGED_INVITES` and `JUDGED_TRACE` set.
#[test]
#[ignore = "for experiments"]
fn settle_an_auction() {
    let table = BiddingSystem::Sayc.convention();
    for auction in ["1H 1S", "1S P 2S 3D", "1N 2H", "1D P 1S 2H"] {
        let situation = table.situation(&calls(auction)).unwrap();
        let started = std::time::Instant::now();
        let chosen = situation.chosen().to_vec();
        let mut counts: std::collections::BTreeMap<String, usize> = Default::default();
        for c in chosen {
            *counts.entry(format!("{c:?}")).or_default() += 1;
        }
        println!("{auction}: {:.1} s, {counts:?}", started.elapsed().as_secs_f64());
    }
}

/// EXPERIMENT: Sheets or SAYC (`TABLE`), with or without its invitations
/// (`NO_INVITES`), against it without the judgement, on every test deal.
#[test]
#[ignore = "experiment"]
fn score_sheets_invitations() {
    let deals: usize = std::env::var("COMPETE_DEALS").map_or(usize::MAX, |d| d.parse().unwrap());
    let records: Vec<Record> = records().into_iter().filter(|r| r.is_test()).take(deals).collect();
    let build = match std::env::var("TABLE").unwrap().as_str() {
        "sheets" => Convention::sheets_experiment as fn(bool) -> Convention,
        "sayc" => Convention::sayc_experiment,
        other => panic!("{other}"),
    };
    let table = std::sync::Arc::new(build(std::env::var_os("NO_INVITES").is_none()));
    let old = without_judgement(&build(true));
    let lines: Vec<String> = records
        .par_iter()
        .enumerate()
        .flat_map(|(i, record)| {
            let (dealer, hands) = (record.dealer, &record.hands);
            let bid = |judging: [bool; 4]| {
                let mut bids: Vec<Bid> = Vec::new();
                while bids.len() < 4 || bids[bids.len() - 3..] != [Bid::Pass, Bid::Pass, Bid::Pass] {
                    let seat = dealer + bids.len();
                    let by: &Convention = if judging[seat as usize] { &table } else { &old };
                    bids.push(if bids.len() >= 60 { Bid::Pass } else { by.bid_for(&bids, &hands[seat].into()) });
                }
                bids
            };
            let plain = bid([false; 4]);
            [Seat::South, Seat::West]
                .into_iter()
                .map(|side| {
                    let bids = bid(std::array::from_fn(|i| i == side as usize || i == (side + 2) as usize));
                    let gain = [false, true].map(|penalised| imps(our_score(record, &bids, dealer, side, penalised) - our_score(record, &plain, dealer, side, penalised)));
                    let result = final_contract(&bids, dealer).map(|(c, d, doubled)| {
                        let strain = crate::ai::datagen::STRAINS.iter().position(|&x| x == trump(c)).unwrap();
                        (format!("{c:?}"), d as usize, doubled, record.tricks[d][strain], c.level().unwrap())
                    });
                    // The invitations that the judgement made, and whether
                    // partner went on to game.
                    let invites: Vec<serde_json::Value> = (0..bids.len())
                        .filter_map(|n| {
                            let (seat, call) = (dealer + n, bids[n]);
                            if !(seat == side || seat == side + 2) || !call.is_contract() {
                                return None;
                            }
                            let hand = Hand::from(hands[seat]);
                            if !matches!(table.choose(&bids[..n], &hand), Some((b, Convention::Judging { .. })) if b == call) {
                                return None;
                            }
                            // A reply to a judged bid invites nothing.
                            let situation = table.situation(&bids[..n]).filter(|s| matches!(s.kind, Kind::Compete { .. }))?;
                            situation.responses_in_use()?.get(call)?;
                            let strain = trump(call);
                            let quiet = bids.get(n + 1) == Some(&Bid::Pass);
                            let accepted = quiet && bids.get(n + 2).is_some_and(|b| b.is_contract() && trump(*b) == strain && b.level().unwrap() >= game_tricks(strain) - 6);
                            Some(serde_json::json!({"call": format!("{call:?}"), "quiet": quiet, "accepted": accepted, "shaped": situation.is_invitation(call)}))
                        })
                        .collect();
                    let text: Vec<String> = bids.iter().map(|b| format!("{b:?}")).collect();
                    let shown: Vec<String> = [Seat::South, Seat::West, Seat::North, Seat::East].map(|s| format!("{}", hands[s])).to_vec();
                    serde_json::json!({"i": i, "side": side as usize, "dealer": dealer as usize, "hands": shown, "bids": text, "gain": gain, "result": result, "invites": invites}).to_string()
                })
                .collect::<Vec<_>>()
        })
        .collect();
    std::fs::write(std::env::var_os("COMPETE_OUT").unwrap(), lines.join("\n")).unwrap();
}

#[test]
#[ignore = "experiment"]
fn peek() {
    let table = Convention::sheets_experiment(false);
    let situation = table.situation(&calls("1N P")).unwrap();
    for hand in ["S K32 H Q32 D KJ32 C 432", "S K32 H Q32 D KJ32 C J32", "S Q32 H Q32 D Q432 C Q32", "S K32 H A32 D KJ32 C 432"] {
        let hand = Hand::from(hand.parse::<Cards>().unwrap());
        let weighed = situation.weigh(&hand);
        let text: Vec<String> = weighed.iter().map(|w| format!("{:?} {:+.2} ({:.2}) band {:?}", w.call, w.score, w.chance, situation.band(w.call))).collect();
        println!("hcp {}: {} -> {:?}", hand.hcp, text.join("; "), situation.best(&hand));
    }
    println!("invitation 2N: {}", situation.is_invitation(Bid::NT(2)));
}

#[test]
#[ignore = "experiment"]
fn one_notrump_data() {
    use crate::ai::datagen::STRAINS;
    let table = Convention::sheets_experiment(false);
    let situation = table.situation(&calls("1N P")).unwrap();
    let (_, threshold, _) = situation.median_answer(Bid::NT(2)).expect("median invites");
    println!("median threshold for opener's part: {threshold}");
    let nt = STRAINS.iter().position(|&x| x.is_none()).unwrap();
    let rows: Vec<(u8, bool, [f64; 12])> = records()
        .par_iter()
        .flat_map_iter(|record| {
            let (table, situation) = (&table, &situation);
            [Seat::South, Seat::West, Seat::North, Seat::East].into_iter().filter_map(move |opener| {
                let open = Hand::from(record.hands[opener]);
                if table.bid_for(&[], &open) != Bid::NT(1) || table.bid_for(&[Bid::NT(1)], &record.hands[opener + 1].into()) != Bid::Pass {
                    return None;
                }
                let hand = Hand::from(record.hands[opener + 2]);
                if !(6..=10).contains(&hand.hcp) || hand.length[Suit::Hearts] >= 4 || hand.length[Suit::Spades] >= 4 {
                    return None;
                }
                let flat = Suit::ALL.into_iter().all(|s| hand.length[s] <= 4);
                let t = usize::from(record.tricks[opener][nt]);
                let imp = |level: usize| f64::from(imps(score(level, None, false, t) - score(1, None, false, t)));
                let (points, parts) = whole_parts(&hand, &open, None, true);
                let formula = chance_at(Counting::Whole, Play::Real, true, None, 9, points + parts.iter().sum::<f64>()).expect("a line for 3NT");
                let weighed = situation.weigh(&hand);
                let get = |c: Bid| weighed.iter().find(|w| w.call == c).map(|w| (w.chance, w.score)).unwrap();
                let raises = own_part(&open, None) > threshold;
                Some((hand.hcp, flat, [
                    f64::from(u8::from(t >= 9)),
                    formula,
                    get(Bid::NT(3)).0,
                    imp(3),
                    get(Bid::NT(3)).1,
                    imp(2),
                    if raises { imp(3) } else { imp(2) },
                    get(Bid::NT(2)).1,
                    f64::from(u8::from(raises)),
                    t as f64,
                    f64::from(open.hcp),
                    f64::from(u8::from(situation.best(&hand) == Bid::NT(3))),
                ]))
            })
        })
        .collect();
    for (name, which) in [("all", None), ("no 5+ minor", Some(true)), ("with a 5+ minor", Some(false))] {
        println!("\n== responder {name}");
        println!("hcp     n | 3N makes: data formula judged | 3N IMPs: data judged | 2N passed IMPs | invite IMPs: data judged | raise% opener tricks bids3N%");
        for k in 6..=10u8 {
            let rows: Vec<&[f64; 12]> = rows.iter().filter(|r| r.0 == k && which.is_none_or(|w| r.1 == w)).map(|r| &r.2).collect();
            let n = rows.len();
            let m = |i: usize| rows.iter().map(|r| r[i]).sum::<f64>() / n as f64;
            let se = |i: usize| (rows.iter().map(|r| (r[i] - m(i)).powi(2)).sum::<f64>() / (n as f64 - 1.0) / n as f64).sqrt();
            println!("{k:3} {n:5} |           {:.3}±{:.3} {:.3} {:.3} |   {:+.2}±{:.2} {:+.2} | {:+.2} | {:+.2}±{:.2} {:+.2} | {:.0} {:.2} {:.2} {:.0}", m(0), se(0), m(1), m(2), m(3), se(3), m(4), m(5), m(6), se(6), m(7), 100.0 * m(8), m(10), m(9), 100.0 * m(11));
        }
    }
}

/// EXPERIMENT: responder's call to a one-level opening that the next hand
/// (a weak one) passes, by Sheets with or without its invitations.
#[test]
#[ignore = "experiment"]
fn responder_calls() {
    let table = Convention::sheets_experiment(std::env::var_os("NO_INVITES").is_none());
    let lines: Vec<String> = records()
        .into_iter()
        .filter(|r| r.is_test())
        .collect::<Vec<_>>()
        .par_iter()
        .enumerate()
        .flat_map_iter(|(i, record)| {
            let table = &table;
            [Seat::South, Seat::West, Seat::North, Seat::East].into_iter().filter_map(move |seat| {
                let opening = table.bid_for(&[], &record.hands[seat].into());
                if opening.level() != Some(1) || Hand::from(record.hands[seat + 1]).hcp > 8 {
                    return None;
                }
                let hand = Hand::from(record.hands[seat + 2]);
                let call = table.bid_for(&[opening, Bid::Pass], &hand);
                let support = trump(opening).map_or(0, |suit| hand.length[suit]);
                Some(serde_json::json!({"key": format!("{i} {}", seat as usize), "opening": format!("{opening:?}"), "hcp": hand.hcp, "support": support, "call": format!("{call:?}")}).to_string())
            })
        })
        .collect();
    std::fs::write(std::env::var_os("COMPETE_OUT").unwrap(), lines.join("\n")).unwrap();
}

#[test]
#[ignore = "experiment"]
fn peek_limit_raises() {
    let today = Convention::sheets_experiment(true);
    let new = Convention::sheets_experiment(false);
    let mut sums: std::collections::BTreeMap<(String, String), (f64, f64, usize)> = Default::default();
    for record in records().into_iter().filter(|r| r.is_test()) {
        for seat in [Seat::South, Seat::West, Seat::North, Seat::East] {
            let opening = today.bid_for(&[], &record.hands[seat].into());
            let Bid::Suit(1, suit) = opening else { continue };
            if Hand::from(record.hands[seat + 1]).hcp > 8 {
                continue;
            }
            let hand = Hand::from(record.hands[seat + 2]);
            let level = if suit >= Suit::Hearts { 3 } else { 2 };
            if today.bid_for(&[opening, Bid::Pass], &hand) != Bid::Suit(level, suit) {
                continue;
            }
            let family = if level == 3 { "1M" } else { "1m" };
            for w in new.situation(&[opening, Bid::Pass]).unwrap().weigh(&hand) {
                let name = match w.call {
                    Bid::Pass => "pass".to_string(),
                    Bid::NT(n) => format!("{n}NT"),
                    Bid::Suit(n, s) if s == suit => format!("{n} of the suit"),
                    _ => continue,
                };
                let entry = sums.entry((family.to_string(), name)).or_default();
                entry.0 += w.score;
                entry.1 += w.chance;
                entry.2 += 1;
            }
        }
    }
    for ((family, call), (score, chance, n)) in sums {
        println!("{family} {call:14} mean IMPs {:+.2}  makes {:.2}  ({n} hands)", score / n as f64, chance / n as f64);
    }
}

#[test]
#[ignore = "experiment"]
fn limit_raise_data() {
    let today = Convention::sheets_experiment(true);
    let mut counts = std::collections::BTreeMap::<&str, (usize, usize, usize, usize)>::new();
    for record in records() {
        for seat in [Seat::South, Seat::West, Seat::North, Seat::East] {
            let opening = today.bid_for(&[], &record.hands[seat].into());
            let Bid::Suit(1, suit) = opening else { continue };
            if Hand::from(record.hands[seat + 1]).hcp > 8 {
                continue;
            }
            let level = if suit >= Suit::Hearts { 3 } else { 2 };
            if today.bid_for(&[opening, Bid::Pass], &record.hands[seat + 2].into()) != Bid::Suit(level, suit) {
                continue;
            }
            let strain = |s: Option<Suit>| crate::ai::datagen::STRAINS.iter().position(|&x| x == s).unwrap();
            let entry = counts.entry(if level == 3 { "1M-3M" } else { "1m-2m" }).or_default();
            entry.0 += 1;
            entry.1 += usize::from(usize::from(record.tricks[seat][strain(Some(suit))]) >= if level == 3 { 10 } else { 11 });
            entry.2 += usize::from(usize::from(record.tricks[seat][strain(None)]) >= 9);
            entry.3 += usize::from(usize::from(record.tricks[seat][strain(Some(suit))]) >= level + 6);
        }
    }
    for (name, (n, suit_game, notrump, invite)) in counts {
        let p = |k: usize| k as f64 / n as f64;
        println!("{name}: {n} hands; game in the suit makes {:.2}, 3NT {:.2}, the invitation level {:.2}", p(suit_game), p(notrump), p(invite));
    }
}

/// EXPERIMENT: what opener does over today's Sheets invitations.
#[test]
#[ignore = "experiment"]
fn opener_answers() {
    let table = Convention::sheets_experiment(true);
    let mut counts = std::collections::BTreeMap::<(&str, u8), (usize, usize)>::new();
    for record in records().into_iter().filter(|r| r.is_test()) {
        for seat in [Seat::South, Seat::West, Seat::North, Seat::East] {
            let opener = Hand::from(record.hands[seat]);
            let opening = table.bid_for(&[], &opener);
            if opening.level() != Some(1) || Hand::from(record.hands[seat + 1]).hcp > 8 {
                continue;
            }
            let (name, invite) = match opening {
                Bid::NT(_) => ("1NT-2NT", Bid::NT(2)),
                Bid::Suit(_, suit) if suit >= Suit::Hearts => ("1M-3M", Bid::Suit(3, suit)),
                Bid::Suit(_, suit) => ("1m-2m", Bid::Suit(2, suit)),
                _ => continue,
            };
            let history = [opening, Bid::Pass, invite, Bid::Pass];
            if table.bid_for(&history[..2], &record.hands[seat + 2].into()) != invite {
                continue;
            }
            let entry = counts.entry((name, opener.hcp.clamp(10, 18))).or_default();
            entry.0 += 1;
            entry.1 += usize::from(table.bid_for(&history, &opener) != Bid::Pass);
        }
    }
    for name in ["1NT-2NT", "1M-3M", "1m-2m"] {
        let rows: Vec<String> = counts.iter().filter(|((n, _), _)| *n == name).map(|((_, hcp), (n, on))| format!("{hcp}: {}%/{n}", 100 * on / n)).collect();
        let (n, on) = counts.iter().filter(|((m, _), _)| *m == name).fold((0, 0), |(a, b), (_, (n, on))| (a + n, b + on));
        println!("{name:8} accepts {:3}% of {n} | by opener's points (accepts/hands) {}", 100 * on / n.max(1), rows.join("  "));
    }
}
