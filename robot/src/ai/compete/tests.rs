use super::*;
use crate::ai::datagen::{parse_call, records, table_auction, Record};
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
fn no_small_slam_is_likely_below_the_count_that_looks_for_one() {
    for fit in [Some(6), Some(7), Some(8), Some(9), Some(10), None] {
        let chance = slam_chance_at(Play::Real, true, fit, 12, SLAM_COUNT).unwrap();
        assert!(chance < SLAM_HOPE, "{fit:?}: {chance}");
    }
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
    // No judgement before anybody has bid, and one after a double.
    assert!(table.situation(&calls("1H 2S X P")).is_some());
    assert!(table.situation(&calls("1S X")).is_some());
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

/// After a double, the judgement describes the bids that nothing else does.
#[test]
fn it_judges_the_bids_after_a_double() {
    for system in BiddingSystem::ALL {
        let table = system.convention();
        // A raise over a double, and a game after partner's takeout double.
        for auction in ["1S 2H 2S X 3S", "1S X P 4H", "1H 2S X P 6H"] {
            let bids = calls(auction);
            assert!(weighs(&table, &bids), "{system:?} {auction}");
            let meaning = table.refine(&bids);
            assert!(!matches!(meaning, None | Some(Convention::Forced { .. })), "{system:?} {auction}");
        }
    }
}

/// Passing leaves a double in where it would stay: theirs always, and ours
/// only when the pass ends the auction.
#[test]
fn a_double_counts_where_it_would_stay() {
    let times = |auction: &str| {
        let standing = standing(&calls(auction)).unwrap();
        (standing.ours, standing.doubled, standing.times)
    };
    assert_eq!((false, false, 1), times("1H"));
    // Partner's takeout double, passed to us.
    assert_eq!((false, true, 2), times("1H X P"));
    // Their double of partner's opening, with their other hand yet to call.
    assert_eq!((true, true, 1), times("1H X"));
    assert_eq!((true, true, 2), times("1H X P P"));
    // They redoubled, and the doubler's side is to call.
    assert_eq!((false, true, 4), times("1H X XX P P"));
}

/// With the cards for a slam that nothing in the table describes, the
/// judgement bids it.
#[test]
fn it_bids_a_slam_that_it_expects_to_make() {
    let table = BiddingSystem::Sheets.convention();
    // Partner opened 1S and the opponent overcalled 2H.
    let history = calls("1S 2H");
    let situation = table.situation(&history).unwrap();
    let hand = Hand::from("S AKQJ4 H - D AKQJ2 C A43".parse::<Cards>().unwrap());
    let choice = situation.best(&hand);
    assert!(is_slam(choice), "{choice:?}: {:?}", situation.weigh(&hand));
    // A hand far short of one weighs no slam at all.
    let hand = Hand::from("S KJ943 H 432 D KQ42 C 3".parse::<Cards>().unwrap());
    let weighed = situation.weigh(&hand);
    assert!(weighed.iter().all(|w| !is_slam(w.call)), "{weighed:?}");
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
        assert_eq!(6, situation.promised().length[Suit::Hearts], "{system:?}");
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

/// Raising partner's contract short of game invites, and no other bid does.
#[test]
fn only_a_raise_of_partners_contract_invites() {
    let table = BiddingSystem::Sayc.convention();
    let invites = |auction: &str, call: &str| table.situation(&calls(auction)).unwrap().invites(parse_call(call).unwrap());
    assert!(invites("1S P 2S P", "3S"));
    // A game leaves nothing to invite.
    assert!(!invites("1S P 2S P", "4S"));
    // A jump into another strain, a raise of a bid that could not be
    // passed, and any bid over their contract do not.
    assert!(!invites("1S P 2S P", "3C"));
    assert!(!invites("1D P 1S P", "2S"));
    assert!(!invites("1D P 1S 2H", "3S"));
}

/// Partner goes on from an invitation with the better half of the hands
/// that the calls have shown, as in Sheets' 1NT-2NT, which opens 15 to 17.
#[test]
fn partner_goes_on_from_an_invitation_with_the_better_half() {
    let table = Convention::sheets();
    let auction = calls("1N P 2N P");
    let answer = |hand: &str| table.bid_for(&auction, &Hand::from(hand.parse::<Cards>().unwrap()));
    assert_eq!(Bid::Pass, answer("S AQ2 H KJ3 D KJ32 C J32"));
    assert_eq!(Bid::NT(3), answer("S AQ2 H KJ3 D KJ32 C Q32"));
}

/// Partner reads a judged bid as the bidder's hands in the auction's deals
/// with which the judgement makes it, and the bid shows their points.
#[test]
fn partner_reads_a_judged_bid_as_the_hands_that_make_it() {
    let table = BiddingSystem::Sayc.convention();
    let Some(Convention::Judging { situation, call, .. }) = table.refine(&calls("1S 3H")) else { panic!("3H is not judged") };
    let samples: Vec<_> = situation.making(call).collect();
    assert!(!samples.is_empty(), "{samples:?}");
    let Bid::Suit(_, suit) = call else { panic!("{call:?} is not in a suit") };
    assert!(samples.iter().all(|s| s.length[suit] >= 6), "{samples:?}");
    // A hand that makes it is among their points, and the bid shows them.
    let hand = Hand::from("S 4 H KQJT854 D K93 C 93".parse::<Cards>().unwrap());
    assert_eq!(call, situation.best(&hand));
    let (min, max) = situation.bounds(call);
    assert!((min.hcp..=max.hcp).contains(&hand.hcp), "{:?}", (min.hcp, max.hcp));
    assert!(samples.iter().all(|s| (min.hcp..=max.hcp).contains(&s.hcp)));
}

/// Partner, responding to a judged bid, weighs against hands for the bidder
/// that do not hold the responder's cards and that the bid shows.
#[test]
fn a_response_deals_the_bidder_none_of_the_responders_cards() {
    let table = BiddingSystem::Sayc.convention();
    let situation = table.situation(&calls("1S 3H P")).unwrap();
    // The ace and king of hearts and the ace of spades, with four hearts.
    let hand = Hand::from("S A752 H AK32 D K43 C 54".parse::<Cards>().unwrap());
    let partners = situation.partners(hand.cards);
    assert!(!partners.is_empty());
    let (min, max) = table.shown_bounds(&calls("1S 3H P"), 2);
    for partner in partners.iter() {
        assert_eq!((0, 0, 0), (partner.ace_in_suit[Suit::Hearts], partner.king_in_suit[Suit::Hearts], partner.ace_in_suit[Suit::Spades]));
        assert!(partner.length[Suit::Hearts] <= 9, "{partner:?}");
        assert!(partner.within(min, max), "{partner:?}");
    }
    // Enough of them are found, and the judgement makes the bid with each.
    assert!(partners.len() >= ENOUGH, "{}", partners.len());
    let Kind::Respond { bidder } = &situation.kind else { panic!("partner bid last") };
    let mut worked = Worked::default();
    for partner in partners.iter() {
        assert_eq!(situation.standing, bidder.choose(&bidder.weigh_in_auction(partner, &mut worked), partner.hcp));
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
    let tricks = usize::from(record.tricks(declarer)[s]);
    let level = contract.level().unwrap();
    let points = score(level, strain, doubled || (penalised && tricks + 2 <= level + 6), tricks);
    if declarer == ours || declarer == ours + 2 { points } else { -points }
}

/// `table` without its `Judged` entry, which leaves its natural bids, if it
/// has any, only after a redouble.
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
/// other's the table without its `Judged` entries ([`without_judgement`]),
/// which has natural bids only after a redouble, and the other way round,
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
            let mut table = system.convention();
            if std::env::var("JUDGE_TOLD").is_ok() {
                table = std::sync::Arc::new(table.judging_as_told(true));
            }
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
    // Each deal's gains, to pair them with another version's.
    if let Ok(path) = std::env::var("SCORE_OUT") {
        let lines: Vec<String> = records
            .iter()
            .zip(&gains)
            .flat_map(|(record, sides)| sides.iter().enumerate().map(move |(side, g)| format!("{} {side} {}", record.seed, g.map_or("- -".to_string(), |g| format!("{} {}", g[0], g[1])))))
            .collect();
        std::fs::write(path, lines.join("\n") + "\n").unwrap();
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
/// ([`Situation::making`]) holds the points of the hand that made it, how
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
                // A bid that none of the deals' hands makes reads as any hand
                // with its length.
                count.read_as_made += usize::from(situation.band(call).is_none() || situation.making(call).any(|s| s.hcp == hand.hcp));
                count.within += usize::from((least.hcp..=most.hcp).contains(&hand.hcp));
                let w = situation.weigh(&hand).into_iter().find(|w| w.call == call).unwrap();
                if w.chance < 0.5 {
                    let (level, strain) = (call.level().unwrap(), trump(call));
                    count.doubtful[level - 1] += 1;
                    let s = crate::ai::datagen::STRAINS.iter().position(|&x| x == strain).unwrap();
                    let tricks = usize::from(record.tricks(seat)[s]);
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
        println!("1S (3H) reads as {} hands of {:?} high-card points", situation.making(call).count(), situation.band(call));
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

/// How widely each count spreads among the hands that make a judged bid
/// ([`Situation::making`]), over the judged bids of the test deals, at most
/// `COMPETE_DEALS` of them: for each of high-card points, lhcp, shcp, the
/// bidder's own abridge points at the bid's strain ([`own_count`]) and its
/// own abridge slam points (high-card points, short suits and unprotected
/// honours, as [`SLAM_WEIGHTS`] counts them), the mean width of the hull of
/// those hands (the band that the bid shows today), of their middle 80% and
/// middle two thirds, and their standard deviation; how often each count's
/// middle 80% is the narrowest; and how often the hand that made the bid lies
/// in the middle 80% of each.
#[test]
#[ignore = "bids thousands of deals"]
fn spread_of_judged_bids() {
    const COUNTS: [&str; 5] = ["hcp", "lhcp", "shcp", "own AP", "own ASP"];
    fn counts(hand: &HandValuation, strain: Option<Suit>) -> [f64; 5] {
        let (_, slam) = parts_by(&SLAM_WEIGHTS, hand, hand, hand, strain, true);
        let own_slam = f64::from(hand.hcp) + slam[Part::Short as usize] + slam[Part::Unprotected as usize];
        [f64::from(hand.hcp), f64::from(hand.lhcp), hand.shcp(), own_count(hand, strain), own_slam]
    }
    let deals: usize = std::env::var("COMPETE_DEALS").map_or(2000, |d| d.parse().unwrap());
    let records: Vec<Record> = records().into_iter().filter(|r| r.system != BiddingSystem::Sheets && r.is_test()).take(deals).collect();
    #[derive(Default, Clone)]
    struct Spread {
        bids: usize,
        hands: usize,
        hull: [f64; 5],
        eighty: [f64; 5],
        two_thirds: [f64; 5],
        sd: [f64; 5],
        narrowest: [f64; 5],
        inside: [usize; 5],
    }
    let quantile = |sorted: &[f64], q: f64| sorted[((sorted.len() - 1) as f64 * q).round() as usize];
    let spreads: Vec<HashMap<String, Spread>> = records
        .par_iter()
        .map(|record| {
            let mut out: HashMap<String, Spread> = HashMap::new();
            let table = record.system.table();
            let auction = table_auction(table, record.hands, record.dealer);
            for n in 1..=auction.len() {
                let bids = &auction[..n];
                let hand = Hand::from(record.hands[record.dealer + (n - 1)]);
                let Some(Convention::Judging { situation, call, .. }) = table.refine(bids) else { continue };
                if situation.responding_to().is_some() || call == Bid::Pass || situation.band(call).is_none() {
                    continue;
                }
                let strain = trump(call);
                let making: Vec<[f64; 5]> = situation.making(call).map(|h| counts(h, strain)).collect();
                if making.len() < 5 {
                    continue;
                }
                let made = counts(&hand, strain);
                let kind = format!("{}{}", if is_game(call) { "game " } else { "below game " }, if strain.is_some() { "suit" } else { "notrump" });
                let mut eighty = [0.0; 5];
                for key in [kind, "all".to_string()] {
                    let spread = out.entry(key).or_default();
                    spread.bids += 1;
                    spread.hands += making.len();
                    for c in 0..5 {
                        let mut v: Vec<f64> = making.iter().map(|m| m[c]).collect();
                        v.sort_by(f64::total_cmp);
                        let mean = v.iter().sum::<f64>() / v.len() as f64;
                        spread.hull[c] += v[v.len() - 1] - v[0];
                        eighty[c] = quantile(&v, 0.9) - quantile(&v, 0.1);
                        spread.eighty[c] += eighty[c];
                        spread.two_thirds[c] += quantile(&v, 5.0 / 6.0) - quantile(&v, 1.0 / 6.0);
                        spread.sd[c] += (v.iter().map(|x| (x - mean).powi(2)).sum::<f64>() / v.len() as f64).sqrt();
                        spread.inside[c] += usize::from((quantile(&v, 0.1)..=quantile(&v, 0.9)).contains(&made[c]));
                    }
                    let least = eighty.iter().copied().fold(f64::INFINITY, f64::min);
                    let ties = eighty.iter().filter(|&&e| e == least).count() as f64;
                    for c in 0..5 {
                        if eighty[c] == least {
                            spread.narrowest[c] += 1.0 / ties;
                        }
                    }
                }
            }
            out
        })
        .collect();
    let mut total: HashMap<String, Spread> = HashMap::new();
    for s in spreads {
        for (kind, x) in s {
            let t = total.entry(kind).or_default();
            t.bids += x.bids;
            t.hands += x.hands;
            for c in 0..5 {
                t.hull[c] += x.hull[c];
                t.eighty[c] += x.eighty[c];
                t.two_thirds[c] += x.two_thirds[c];
                t.sd[c] += x.sd[c];
                t.narrowest[c] += x.narrowest[c];
                t.inside[c] += x.inside[c];
            }
        }
    }
    let mut kinds: Vec<&String> = total.keys().collect();
    kinds.sort();
    for kind in kinds {
        let t = &total[kind];
        let n = t.bids as f64;
        println!("ROW {kind}: {} judged bids, {:.0} hands making each", t.bids, t.hands as f64 / n);
        for c in 0..5 {
            println!(
                "ROW   {:8} hull {:5.2}  middle 80% {:5.2}  middle 2/3 {:5.2}  sd {:5.2}  narrowest {:4.1}%  made inside 80% {:4.1}%",
                COUNTS[c],
                t.hull[c] / n,
                t.eighty[c] / n,
                t.two_thirds[c] / n,
                t.sd[c] / n,
                100.0 * t.narrowest[c] / n,
                100.0 * t.inside[c] as f64 / n
            );
        }
    }
}

/// How well the count for people up to game (`points_formula::people`)
/// predicts the tricks at the judgement's decision points, against the
/// judgement's way of dealing partner's hands to fit the calls and
/// averaging the whole count's chances over them, and against the whole
/// count with partner's own hand.  Each deal of the data
/// (`datagen::records`) is bid by its system's table; at each call after a
/// bid where the judgement would weigh against the opponents, each strain's
/// tricks from four to game are asked, with the seat declaring for our side
/// and the opponent on its left for theirs.  The lines of the count for
/// people are fitted to the training deals and scored on the test deals,
/// `TOLD_DEALS` of each (default 2,000), and printed to paste into
/// `people::TOLD`.
#[test]
#[ignore = "bids and deals thousands of deals"]
fn count_partner_as_told() {
    use crate::ai::points_formula::fit::{fit_counted, whole_curve, Counted};
    use crate::ai::points_formula::people::{people_count, people_count_with, Shape, Told};
    use crate::ai::points_formula::{FEWEST_TRICKS, PARTS};
    let deals: usize = std::env::var("TOLD_DEALS").map_or(2000, |d| d.parse().unwrap());
    let all = records();
    let pick = |test: bool| -> Vec<&Record> { all.iter().filter(|r| if test { r.is_test() } else { r.is_training() }).take(deals).collect() };
    let tables: Vec<(BiddingSystem, std::sync::Arc<Convention>)> = BiddingSystem::ALL.into_iter().map(|s| (s, s.convention())).collect();
    // Each question: as the count for people asks it, and its chances by
    // the dealt hands and by partner's own hand.
    struct Asked {
        told: Counted,
        /// The count without the shape (`people::SHAPE`), with its parts as
        /// the amounts 0 (trumps beyond two) and 1 (the trumps that the fit
        /// is short of six, taken off), whose weights are fitted.
        shaped: Counted,
        dealt: f64,
        exact: f64,
    }
    let started = std::time::Instant::now();
    let ask = |records: &[&Record]| -> Vec<Asked> {
        records
            .par_iter()
            .flat_map_iter(|record| {
                let table = &tables.iter().find(|(s, _)| *s == record.system).unwrap().1;
                let auction = table_auction(table, record.hands, record.dealer);
                let mut asked = Vec::new();
                for n in 0..auction.len() {
                    let bids = &auction[..n];
                    let seat = record.dealer + n;
                    let hand = Hand::from(record.hands[seat]);
                    if let Some(situation) = Situation::new(table, bids, Vec::new()).filter(|s| matches!(s.kind, Kind::Compete { .. })) {
                        let mine = record.hands[seat].values();
                        let exact = record.hands[seat + 2].values();
                        let told = Told::new(&situation.shown, &situation.judged, &mine);
                        let partners = situation.partners(hand.cards);
                        for (s, strain) in STRAINS.into_iter().enumerate() {
                            for ours in [true, false] {
                                let declarer = if ours { seat } else { seat + 1 };
                                let taken = usize::from(record.tricks(declarer)[s]);
                                let fit = told.fit(&mine, strain, ours);
                                let count = people_count(&mine, &told, strain, ours, false);
                                let chance = |partner: &HandValuation, tricks: usize| {
                                    let p = Opposite::Dealt(partner);
                                    whole_curve(ours, p.fit(&mine, strain, ours), tricks, situation.counted(&mine, p, strain, ours, None)).unwrap()
                                };
                                for tricks in FEWEST_TRICKS..=game_tricks(strain) {
                                    let made = taken >= tricks;
                                    let dealt = partners.iter().map(|p| chance(p, tricks)).sum::<f64>() / partners.len().max(1) as f64;
                                    // The count without the shape, and the
                                    // shape's amounts: the trumps beyond two in
                                    // the hand that holds them, and the trumps
                                    // that the fit is short of six, each found
                                    // as `people_count` adds it at one point.
                                    let none = people_count_with(&mine, &told, strain, ours, false, [Shape { trump: 0.0, short_of_six: 0.0 }; 2]);
                                    let by = |shape: Shape| (people_count_with(&mine, &told, strain, ours, false, [shape; 2]) - none).round() as u8;
                                    let mut amounts = [0; PARTS];
                                    amounts[0] = by(Shape { trump: 1.0, short_of_six: 0.0 });
                                    amounts[1] = (none - people_count_with(&mine, &told, strain, ours, false, [Shape { trump: 0.0, short_of_six: 1.0 }; 2])).round() as u8;
                                    let shaped = Counted { ours, fit, tricks, count: none, amounts, made };
                                    asked.push(Asked { told: Counted { ours, fit, tricks, count, amounts: [0; PARTS], made }, shaped, dealt, exact: chance(&exact, tricks) });
                                }
                            }
                        }
                    }
                }
                asked
            })
            .collect()
    };
    let training = ask(&pick(false));
    let test = ask(&pick(true));
    println!("{} training and {} test questions, in {:.0} s", training.len(), test.len(), started.elapsed().as_secs_f64());
    let loss = |asked: &[Asked], ours: bool, chance: &dyn Fn(&Asked) -> f64| {
        let of: Vec<&Asked> = asked.iter().filter(|a| a.told.ours == ours).collect();
        of.iter()
            .map(|a| {
                let p = chance(a).clamp(1e-9, 1.0 - 1e-9);
                -if a.told.made { p.ln() } else { (1.0 - p).ln() }
            })
            .sum::<f64>()
            / of.len() as f64
    };
    for ours in [true, false] {
        let side = if ours { "ours" } else { "theirs" };
        println!("ROW {side}: partner's own hand, the whole count: {:.5}", loss(&test, ours, &|a| a.exact));
        println!("ROW {side}: partner's hands dealt, chances averaged (the judgement): {:.5}", loss(&test, ours, &|a| a.dealt));
    }
    let of = |asked: &[Asked]| -> Vec<Counted> { asked.iter().map(|a| a.told).collect() };
    let levels = |_: bool, fit: Option<usize>| if fit.is_some() { 8 } else { 6 };
    let free = [[false; PARTS]; 4];
    let (_, test_loss, _) = fit_counted("the count for people, lines fitted", &of(&training), &of(&test), [[0.0; PARTS]; 4], free, levels);
    for ours in [true, false] {
        let side: Vec<Counted> = test.iter().filter(|a| a.told.ours == ours).map(|a| a.told).collect();
        let (_, side_loss, _) = fit_counted("(one side's test questions)", &of(&training), &side, [[0.0; PARTS]; 4], free, |_, _| 0);
        println!("ROW {}: the count for people, lines fitted: {side_loss:.5}", if ours { "ours" } else { "theirs" });
    }
    println!("ROW both sides: the count for people, lines fitted: {test_loss:.5}");
    let shapes = |asked: &[Asked]| -> Vec<Counted> { asked.iter().map(|a| a.shaped).collect() };
    let none = |asked: &[Asked]| -> Vec<Counted> { asked.iter().map(|a| Counted { amounts: [0; PARTS], ..a.shaped }).collect() };
    let (_, none_loss, _) = fit_counted("no shape", &none(&training), &none(&test), [[0.0; PARTS]; 4], free, levels);
    println!("ROW both sides: no shape: {none_loss:.5}");
    let mut shape_free = [[false; PARTS]; 4];
    shape_free[0][..2].fill(true);
    shape_free[2][..2].fill(true);
    let (_, shape_loss, weights) = fit_counted("the shape, weights fitted", &shapes(&training), &shapes(&test), [[0.0; PARTS]; 4], shape_free, levels);
    for (kind, side) in [(0, "ours"), (2, "theirs")] {
        println!("ROW shape's weights, {side}: {:.2} a trump beyond two, {:.2} off a trump short of six", weights[kind][0], weights[kind][1]);
    }
    for ours in [true, false] {
        let side: Vec<Counted> = test.iter().filter(|a| a.shaped.ours == ours).map(|a| a.shaped).collect();
        let (_, side_loss, _) = fit_counted("(one side's test questions)", &shapes(&training), &side, [[0.0; PARTS]; 4], shape_free, |_, _| 0);
        println!("ROW {}: the shape, weights fitted: {side_loss:.5}", if ours { "ours" } else { "theirs" });
    }
    println!("ROW both sides: the shape, weights fitted: {shape_loss:.5}");
}
/// A team match on the test deals, at most `COMPETE_DEALS` of them, of the
/// judgement counting partner as the calls have told it (the count for
/// people) against the judgement over partner's hands dealt to fit them:
/// at one table the told judgement sits North and South, at the other East
/// and West, and every seat bids by its system's table.  The IMPs are the
/// told team's, scored double dummy as the data give the tricks,
/// undoubled and doubled when two or more down.
#[test]
#[ignore = "bids thousands of deals for minutes"]
fn match_told_against_dealt() {
    let deals: usize = std::env::var("COMPETE_DEALS").map_or(usize::MAX, |d| d.parse().unwrap());
    let records: Vec<Record> = records().into_iter().filter(|r| r.is_test()).take(deals).collect();
    let tables: Vec<(BiddingSystem, Convention, Convention)> = BiddingSystem::ALL
        .into_iter()
        .map(|system| {
            let table = system.convention();
            (system, table.judging_as_told(true), (*table).clone())
        })
        .collect();
    let started = std::time::Instant::now();
    let gains: Vec<(BiddingSystem, Option<[i32; 2]>, Option<String>)> = records
        .par_iter()
        .map(|record| {
            let (dealer, hands) = (record.dealer, &record.hands);
            let (_, told, dealt) = tables.iter().find(|(s, _, _)| *s == record.system).unwrap();
            let bid = |told_side: Seat| {
                let mut bids: Vec<Bid> = Vec::new();
                while bids.len() < 4 || bids[bids.len() - 3..] != [Bid::Pass, Bid::Pass, Bid::Pass] {
                    let seat = dealer + bids.len();
                    let by = if seat == told_side || seat == told_side + 2 { told } else { dealt };
                    bids.push(if bids.len() >= 60 { Bid::Pass } else { by.bid_for(&bids, &hands[seat].into()) });
                }
                bids
            };
            let (one, other) = (bid(Seat::South), bid(Seat::West));
            let gain = (one != other).then(|| [false, true].map(|penalised| imps(our_score(record, &one, dealer, Seat::South, penalised) - our_score(record, &other, dealer, Seat::South, penalised))));
            // Where the two auctions part: the same calls before, and the
            // seat that calls next is judged as told at one table and with
            // dealt partners at the other.
            let parted = gain.map(|g| {
                let at = one.iter().zip(&other).take_while(|(a, b)| a == b).count();
                let seat = dealer + at;
                let (told_calls, dealt_calls) = if seat == Seat::South || seat == Seat::North { (&one, &other) } else { (&other, &one) };
                format!(
                    "{}\t{:?}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}",
                    record.seed,
                    record.system,
                    crate::ai::bids_string(&one[..at]).trim(),
                    told_calls.get(at).map_or("-".to_string(), |b| crate::ai::bids_string(&[*b]).trim().to_string()),
                    dealt_calls.get(at).map_or("-".to_string(), |b| crate::ai::bids_string(&[*b]).trim().to_string()),
                    g[0],
                    g[1],
                    hands[seat],
                    hands[seat + 2],
                    crate::ai::bids_string(told_calls).trim(),
                    crate::ai::bids_string(dealt_calls).trim(),
                    (0..4).map(|i| format!("{}", hands[dealer + i])).collect::<Vec<_>>().join(" "),
                )
            });
            (record.system, gain, parted)
        })
        .collect();
    if let Ok(path) = std::env::var("SCORE_OUT") {
        let lines: Vec<&String> = gains.iter().filter_map(|g| g.2.as_ref()).collect();
        std::fs::write(path, lines.iter().map(|l| format!("{l}\n")).collect::<String>()).unwrap();
    }
    let gains: Vec<(BiddingSystem, Option<[i32; 2]>)> = gains.into_iter().map(|(s, g, _)| (s, g)).collect();
    let report = |name: &str, of: &[Option<[i32; 2]>]| {
        for (k, scoring) in ["undoubled", "doubled when two or more down"].into_iter().enumerate() {
            // A deal whose auctions agree gains nothing.
            let gained: Vec<f64> = of.iter().map(|g| g.map_or(0.0, |g| f64::from(g[k]))).collect();
            let (mean, error) = crate::ai::fitting::mean_and_error(&gained);
            println!(
                "{name}: {} deals in {:.0} s, scored {scoring}: {} auctions differ; the told team gains {mean:+.4} IMPs a deal (standard error {error:.4})",
                of.len(),
                started.elapsed().as_secs_f64(),
                of.iter().flatten().count(),
            );
        }
    };
    report("All systems", &gains.iter().map(|g| g.1).collect::<Vec<_>>());
    for system in BiddingSystem::ALL {
        report(&format!("{system:?}"), &gains.iter().filter(|g| g.0 == system).map(|g| g.1).collect::<Vec<_>>());
    }
}

/// For the lines of `PARTED` (as `match_told_against_dealt` writes them to
/// `SCORE_OUT`), what partner had shown where the two judgements part: the
/// hull of partner's shown high card points, the told points and lengths,
/// the dealt partners' mean and spread, partner's actual hand, and each
/// judgement's weighing of the two calls.
#[test]
#[ignore]
fn explain_told_partings() {
    use crate::ai::datagen::parse_call;
    use crate::ai::points_formula::people::Told;
    let path = std::env::var("PARTED").expect("PARTED names a file of parted lines");
    let wanted: Vec<Vec<String>> = std::fs::read_to_string(path).unwrap().lines().map(|l| l.split('\t').map(String::from).collect()).collect();
    let seeds: std::collections::HashSet<u64> = wanted.iter().map(|w| w[0].parse().unwrap()).collect();
    let records: HashMap<u64, Record> = records().into_iter().filter(|r| r.is_test() && seeds.contains(&r.seed)).map(|r| (r.seed, r)).collect();
    for w in &wanted {
        let record = &records[&w[0].parse::<u64>().unwrap()];
        let history: Vec<Bid> = w[2].split_whitespace().map(|c| parse_call(c).unwrap()).collect();
        let table = record.system.convention();
        let (told_table, dealt_table) = (table.judging_as_told(true), (*table).clone());
        let seat = record.dealer + history.len();
        let hand: Hand = record.hands[seat].into();
        let partner = record.hands[seat + 2].values();
        let mine = record.hands[seat].values();
        println!("\n{:?} seed {}  {} | told {} dealt {}  IMPs {} / {}", record.system, w[0], w[2], w[3], w[4], w[5], w[6]);
        println!("  hand {} ({} hcp)   partner {} ({} hcp, lengths {:?})", record.hands[seat], mine.hcp, record.hands[seat + 2], partner.hcp, Suit::ALL.map(|s| partner.length[s]));
        let (Some(told), Some(dealt)) = (told_table.situation(&history), dealt_table.situation(&history)) else {
            println!("  no situation");
            continue;
        };
        let (lo, hi) = &told.shown[1];
        println!("  partner shown hcp {}-{}, lengths {:?}-{:?}, responding to a judged bid: {}", lo.hcp, hi.hcp, Suit::ALL.map(|s| lo.length[s]), Suit::ALL.map(|s| hi.length[s]), matches!(dealt.kind, Kind::Respond { .. }));
        let (dlo, dhi) = &dealt.shown[1];
        println!("  dealt table: partner shown hcp {}-{}, lengths {:?}-{:?}", dlo.hcp, dhi.hcp, Suit::ALL.map(|s| dlo.length[s]), Suit::ALL.map(|s| dhi.length[s]));
        let t = Told::new(&told.shown, &told.judged, &mine);
        println!("  told points {} spread {} lengths {:?}", t.points, t.spread, t.length);
        let partners = dealt.partners(hand.cards);
        let n = partners.len() as f64;
        let mean = partners.iter().map(|p| f64::from(p.hcp)).sum::<f64>() / n;
        let sd = (partners.iter().map(|p| (f64::from(p.hcp) - mean).powi(2)).sum::<f64>() / n).sqrt();
        let lens = Suit::ALL.map(|s| (partners.iter().map(|p| f64::from(p.length[s])).sum::<f64>() / n * 10.0).round() / 10.0);
        println!("  dealt {} partners: hcp {:.1} ± {:.1}, lengths {:?}", partners.len(), mean, sd, lens);
        for (name, situation) in [("told", &told), ("dealt", &dealt)] {
            let weighed = situation.weigh(&hand);
            let shown: Vec<String> = weighed
                .iter()
                .filter(|x| [&w[3], &w[4]].iter().any(|c| parse_call(c) == Some(x.call)))
                .map(|x| format!("{:?}→{:?} {:+.2} (made {:.2}, count {:.1})", x.call, x.contract, x.score, x.chance, x.count))
                .collect();
            println!("  {name}: {}", shown.join("  "));
        }
    }
}

/// `Told::ace_chance` against the deals: for each seat of the test deals
/// with partner's high-card points known exactly, and each ace that the
/// seat lacks, the chance it gives that partner holds it, binned, beside
/// how often partner does, and beside partner's share of the points that
/// the seat lacks (the chance with no base).  Only where the two hands hold 26 or more, as for
/// slams.
#[test]
#[ignore = "reads the published deals"]
fn ace_chance_on_the_deals() {
    use crate::ai::points_formula::people::Told;
    let any = (HandValuation::MIN, HandValuation::MAX);
    let mut bins = [(0usize, 0usize, 0.0f64, 0.0f64); 21];
    for record in records().iter().filter(|r| r.is_test()).take(20_000) {
        for seat in Seat::ALL {
            let (mine, partner) = (record.hands[seat].values(), record.hands[seat + 2].values());
            if mine.hcp + partner.hcp < 26 {
                continue;
            }
            let told = Told { points: f64::from(partner.hcp), ..Told::new(&[any; 4], &[None; 3], &mine) };
            for suit in Suit::ALL.into_iter().filter(|&s| mine.ace_in_suit[s] == 0) {
                let chance = told.ace_chance(&mine, suit);
                let bin = &mut bins[(chance * 20.0).round() as usize];
                bin.0 += 1;
                bin.1 += usize::from(partner.ace_in_suit[suit] > 0);
                bin.2 += chance;
                bin.3 += f64::from(partner.hcp) / (40.0 - f64::from(mine.hcp));
            }
        }
    }
    println!("ROW chance  aces  share  formula  held");
    let mut worst: f64 = 0.0;
    for &(n, held, chance, share) in bins.iter().filter(|b| b.0 >= 300) {
        let (held, chance, share) = (held as f64 / n as f64, chance / n as f64, share / n as f64);
        println!("ROW {:6} {share:.3}  {chance:.3}  {held:.3}", n);
        worst = worst.max((held - chance).abs());
    }
    assert!(worst < 0.06, "the chance of partner's ace is off by {worst:.3}");
}

/// The judgement's questions up to game on `records`, as the count for
/// people asks them: ours, the trumps (`None` at notrump), the tricks, the
/// count, the standard deviation of partner's points as told
/// (`Told::spread`), whether it made, and the chance by the dealt partners.
fn told_questions(records: &[&Record]) -> Vec<(bool, Option<usize>, usize, f64, f64, bool, f64, f64, f64)> {
    use crate::ai::points_formula::fit::whole_curve;
    use crate::ai::points_formula::people::{people_count, Told};
    use crate::ai::points_formula::FEWEST_TRICKS;
    let tables: Vec<(BiddingSystem, std::sync::Arc<Convention>)> = BiddingSystem::ALL.into_iter().map(|s| (s, s.convention())).collect();
    records
        .par_iter()
        .flat_map_iter(|record| {
            let table = &tables.iter().find(|(s, _)| *s == record.system).unwrap().1;
            let auction = table_auction(table, record.hands, record.dealer);
            let mut asked = Vec::new();
            for n in 0..auction.len() {
                let seat = record.dealer + n;
                let hand = Hand::from(record.hands[seat]);
                let Some(situation) = Situation::new(table, &auction[..n], Vec::new()).filter(|s| matches!(s.kind, Kind::Compete { .. })) else { continue };
                let mine = record.hands[seat].values();
                let told = Told::new(&situation.shown, &situation.judged, &mine);
                let sigma = told.spread / (2.0 / std::f64::consts::PI).sqrt();
                let partners = situation.partners(hand.cards);
                if partners.is_empty() {
                    continue;
                }
                let n = partners.len() as f64;
                let mean = partners.iter().map(|p| f64::from(p.hcp)).sum::<f64>() / n;
                let sd = (partners.iter().map(|p| (f64::from(p.hcp) - mean).powi(2)).sum::<f64>() / n).sqrt();
                for (s, strain) in STRAINS.into_iter().enumerate() {
                    for ours in [true, false] {
                        let declarer = if ours { seat } else { seat + 1 };
                        let taken = usize::from(record.tricks(declarer)[s]);
                        let fit = told.fit(&mine, strain, ours);
                        let count = people_count(&mine, &told, strain, ours, false);
                        // The count with partner's points at the dealt partners' mean.
                        let shift = if ours { mean - told.points } else { told.points - mean };
                        for tricks in FEWEST_TRICKS..=game_tricks(strain) {
                            let dealt = partners
                                .iter()
                                .map(|p| {
                                    let o = Opposite::Dealt(p);
                                    whole_curve(ours, o.fit(&mine, strain, ours), tricks, situation.counted(&mine, o, strain, ours, None)).unwrap()
                                })
                                .sum::<f64>()
                                / partners.len().max(1) as f64;
                            asked.push((ours, fit.map(|f| f.clamp(6, 10)), tricks, count, sigma, taken >= tricks, dealt, shift, sd));
                        }
                    }
                }
            }
            asked
        })
        .collect()
}

/// Whether the count for people's chances should widen with how little is
/// known of partner's points.  On `TOLD_DEALS` training deals, a line for
/// each side, trumps and tricks is fitted by maximum likelihood with each
/// width model, and the log loss is taken on as many test deals: one width
/// for all, one for each side and trumps, and √(w₀² + k σ²) with σ the
/// standard deviation of partner's points as told (`Told::spread`), for
/// k = 1 (the dealt partners' spread added to the width of a count that knows
/// partner's points) and for the best k.  Beside them, the chance averaged
/// over the dealt partners.
#[test]
#[ignore = "bids thousands of deals"]
fn told_width_models() {
    use crate::ai::points_formula::normal;
    type Q = (bool, Option<usize>, usize, f64, f64, bool, f64, f64, f64);
    let deals: usize = std::env::var("TOLD_DEALS").map_or(2000, |d| d.parse().unwrap());
    let all = records();
    let pick = |test: bool| -> Vec<&Record> { all.iter().filter(|r| if test { r.is_test() } else { r.is_training() }).take(deals).collect() };
    let (training, test) = (told_questions(&pick(false)), told_questions(&pick(true)));
    let loss = |p: f64, made: bool| -(if made { p } else { 1.0 - p }).clamp(1e-12, 1.0).ln();
    let cell = |q: &Q| (q.0, q.1, q.2);
    let mut cells: Vec<(bool, Option<usize>, usize)> = training.iter().map(cell).collect();
    cells.sort();
    cells.dedup();
    // The lines that fit `width` best, cell by cell (the log-likelihood is
    // concave in the line), and the mean log loss on `test` with them, in
    // all and by ours or theirs at a suit or notrump.
    let parts: [(&str, fn(&Q) -> bool); 4] = [
        ("ours, suit", |q| q.0 && q.1.is_some()),
        ("ours, notrump", |q| q.0 && q.1.is_none()),
        ("theirs, suit", |q| !q.0 && q.1.is_some()),
        ("theirs, notrump", |q| !q.0 && q.1.is_none()),
    ];
    let score = |count: &(dyn Fn(&Q) -> f64 + Sync), width: &(dyn Fn(&Q) -> f64 + Sync)| -> (Vec<f64>, Vec<f64>) {
        let lines: HashMap<(bool, Option<usize>, usize), f64> = cells
            .par_iter()
            .map(|&c| {
                let of: Vec<&Q> = training.iter().filter(|q| cell(q) == c).collect();
                let at = |line: f64| of.iter().map(|q| loss(normal((count(q) - line) / width(q)), q.5)).sum::<f64>();
                let (mut lo, mut hi) = (-20.0, 60.0);
                for _ in 0..60 {
                    let (a, b) = (lo + (hi - lo) / 3.0, hi - (hi - lo) / 3.0);
                    if at(a) < at(b) { hi = b } else { lo = a }
                }
                (c, (lo + hi) / 2.0)
            })
            .collect();
        let of = |data: &[&Q]| data.iter().filter_map(|q| lines.get(&cell(q)).map(|line| loss(normal((count(q) - line) / width(q)), q.5))).sum::<f64>() / data.len() as f64;
        let split = |data: &[Q]| -> Vec<f64> { std::iter::once(data.iter().collect::<Vec<_>>()).chain(parts.iter().map(|(_, keep)| data.iter().filter(|q| keep(q)).collect())).map(|d| of(&d)).collect() };
        (split(&training), split(&test))
    };
    let dealt: Vec<f64> = std::iter::once(test.iter().collect::<Vec<_>>())
        .chain(parts.iter().map(|(_, keep)| test.iter().filter(|q| keep(q)).collect()))
        .map(|d| d.iter().map(|q| loss(q.6, q.5)).sum::<f64>() / d.len() as f64)
        .collect();
    let names: Vec<&str> = std::iter::once("all").chain(parts.iter().map(|p| p.0)).collect();
    let show = |tests: &[f64]| names.iter().zip(tests).map(|(n, t)| format!("{n} {t:.5}")).collect::<Vec<_>>().join(", ");
    println!("ROW {} training and {} test questions; dealt partners on the test: {}", training.len(), test.len(), show(&dealt));
    // For each part, the width parameter that fits its training questions
    // best, and its test loss; "all" weighs the parts by their questions.
    let best = |name: &str, grid: &[f64], count: &(dyn Fn(&Q) -> f64 + Sync), width: &(dyn Fn(f64, &Q) -> f64 + Sync)| {
        let scored: Vec<(f64, (Vec<f64>, Vec<f64>))> = grid.iter().map(|&w| (w, score(count, &|q: &Q| width(w, q)))).collect();
        let mut cells = Vec::new();
        let mut total = 0.0;
        for (p, (part, keep)) in parts.iter().enumerate() {
            let (w, (_, tests)) = scored.iter().min_by(|a, b| a.1 .0[p + 1].total_cmp(&b.1 .0[p + 1])).unwrap();
            total += tests[p + 1] * test.iter().filter(|q| keep(q)).count() as f64;
            cells.push(format!("{part} {:.5} at {w:.2}", tests[p + 1]));
        }
        println!("ROW   {name}: test all {:.5}, {}", total / test.len() as f64, cells.join(", "));
    };
    let grid: Vec<f64> = (8..=24).map(|i| f64::from(i) / 4.0).collect();
    let told = |q: &Q| q.3;
    let dealt_mean = |q: &Q| q.3 + q.7;
    best("told, one width", &grid, &told, &|w, _| w);
    best("told, sqrt(w0^2 + sigma^2)", &grid, &told, &|w, q: &Q| (w * w + q.4 * q.4).sqrt());
    best("dealt mean, one width", &grid, &dealt_mean, &|w, _| w);
    best("dealt mean, sqrt(w0^2 + told sigma^2)", &grid, &dealt_mean, &|w, q: &Q| (w * w + q.4 * q.4).sqrt());
    best("dealt mean, sqrt(w0^2 + dealt sd^2)", &grid, &dealt_mean, &|w, q: &Q| (w * w + q.8 * q.8).sqrt());
}

/// How far partner's points as told (`Told::points`) are from the mean of
/// the dealt partners' high-card points, at the judgement's questions on
/// `TOLD_DEALS` test deals, by what partner's calls have bounded: high-card
/// points, other counts only, or nothing; and the count for people's
/// thresholds beside the whole count's.
#[test]
#[ignore = "bids thousands of deals"]
fn told_points_against_dealt() {
    use crate::ai::points_formula::people::{people_threshold, Told};
    use crate::ai::points_formula::{threshold, Play};
    let deals: usize = std::env::var("TOLD_DEALS").map_or(2000, |d| d.parse().unwrap());
    let records: Vec<Record> = records().into_iter().filter(|r| r.is_test()).take(deals).collect();
    let tables: Vec<(BiddingSystem, std::sync::Arc<Convention>)> = BiddingSystem::ALL.into_iter().map(|s| (s, s.convention())).collect();
    let rows: Vec<(String, f64, f64)> = records
        .par_iter()
        .flat_map_iter(|record| {
            let table = &tables.iter().find(|(s, _)| *s == record.system).unwrap().1;
            let auction = table_auction(table, record.hands, record.dealer);
            let mut rows = Vec::new();
            for n in 0..auction.len() {
                let seat = record.dealer + n;
                let hand = Hand::from(record.hands[seat]);
                let Some(situation) = Situation::new(table, &auction[..n], Vec::new()).filter(|s| matches!(s.kind, Kind::Compete { .. })) else { continue };
                let mine = record.hands[seat].values();
                let told = Told::new(&situation.shown, &situation.judged, &mine);
                let partners = situation.partners(hand.cards);
                if partners.is_empty() {
                    continue;
                }
                let dealt = partners.iter().map(|p| f64::from(p.hcp)).sum::<f64>() / partners.len() as f64;
                let (min, max) = &situation.shown[1];
                let most = HandValuation::MAX;
                let hcp = min.hcp > 0 || max.hcp < most.hcp;
                let other = min.lhcp > 0 || max.lhcp < most.lhcp || min.shcp2 > 0 || max.shcp2 < most.shcp2 || Suit::ALL.into_iter().any(|s| min.shcp_in[s] > 0 || max.shcp_in[s] < most.shcp_in[s]);
                let judged = situation.judged[1].is_some();
                let kind = match (judged, hcp, other) {
                    (true, _, _) => "a judged bid",
                    (false, true, false) => "high-card points only",
                    (false, true, true) => "high-card points and other counts",
                    (false, false, true) => "other counts only",
                    (false, false, false) => "no points",
                };
                rows.push((kind.to_string(), told.points, dealt));
            }
            rows
        })
        .collect();
    let mut kinds: Vec<String> = rows.iter().map(|r| r.0.clone()).collect();
    kinds.sort();
    kinds.dedup();
    for kind in kinds.iter().map(String::as_str).chain(["all"]) {
        let of: Vec<_> = rows.iter().filter(|r| kind == "all" || r.0 == kind).collect();
        let n = of.len() as f64;
        let diff: Vec<f64> = of.iter().map(|r| r.1 - r.2).collect();
        let mean = diff.iter().sum::<f64>() / n;
        let sd = (diff.iter().map(|d| (d - mean).powi(2)).sum::<f64>() / n).sqrt();
        println!("ROW {kind:36} {:7} questions: told less dealt {mean:+.3} (SD {sd:.3})", of.len());
    }
    for fit in [None, Some(8)] {
        for tricks in 7..=11 {
            if let (Some((told, width)), Some(whole)) = (people_threshold(true, fit, tricks), threshold(Play::Real, true, fit, tricks)) {
                println!("ROW threshold ours {fit:?} {tricks} tricks: people {told:.2} (width {width:.2}), whole {whole}");
            }
        }
    }
}

/// Whether the count for people at a suit should weigh partner's trumps as
/// a spread of lengths rather than its mean, rounded: the questions at a
/// suit of `told_width_models`, with the chance either by the count at the
/// rounded length or averaged over partner's trump lengths as the dealt
/// partners hold them (a stand-in for what `Told` could work out), each
/// length with its own count and fit; lines fitted by maximum likelihood on
/// the training deals (by coordinate descent, as a mixed question touches
/// several lines), widths √(w₀² + σ²), log loss on the test deals.
#[test]
#[ignore = "bids thousands of deals"]
fn told_trump_mixture() {
    use crate::ai::points_formula::normal;
    use crate::ai::points_formula::people::{people_count, Told};
    use crate::ai::points_formula::FEWEST_TRICKS;
    struct Mq {
        ours: bool,
        tricks: usize,
        sigma: f64,
        made: bool,
        dealt: f64,
        single: Vec<(f64, usize, f64)>,
        mixed: Vec<(f64, usize, f64)>,
    }
    let deals: usize = std::env::var("TOLD_DEALS").map_or(2000, |d| d.parse().unwrap());
    let all = records();
    let tables: Vec<(BiddingSystem, std::sync::Arc<Convention>)> = BiddingSystem::ALL.into_iter().map(|s| (s, s.convention())).collect();
    let collect = |test: bool| -> Vec<Mq> {
        let records: Vec<&Record> = all.iter().filter(|r| if test { r.is_test() } else { r.is_training() }).take(deals).collect();
        records
            .par_iter()
            .flat_map_iter(|record| {
                use crate::ai::points_formula::fit::whole_curve;
                let table = &tables.iter().find(|(s, _)| *s == record.system).unwrap().1;
                let auction = table_auction(table, record.hands, record.dealer);
                let mut asked = Vec::new();
                for n in 0..auction.len() {
                    let seat = record.dealer + n;
                    let hand = Hand::from(record.hands[seat]);
                    let Some(situation) = Situation::new(table, &auction[..n], Vec::new()).filter(|s| matches!(s.kind, Kind::Compete { .. })) else { continue };
                    let mine = record.hands[seat].values();
                    let told = Told::new(&situation.shown, &situation.judged, &mine);
                    let sigma = told.spread / (2.0 / std::f64::consts::PI).sqrt();
                    let partners = situation.partners(hand.cards);
                    if partners.is_empty() {
                        continue;
                    }
                    for (s, strain) in STRAINS.into_iter().enumerate() {
                        let Some(trumps) = strain else { continue };
                        for ours in [true, false] {
                            let declarer = if ours { seat } else { seat + 1 };
                            let taken = usize::from(record.tricks(declarer)[s]);
                            let component = |told: &Told| (people_count(&mine, told, strain, ours, false), told.fit(&mine, strain, ours).unwrap().clamp(6, 10));
                            let (count, fit) = component(&told);
                            let mut by_length = [0usize; 14];
                            for p in partners.iter() {
                                by_length[usize::from(p.length[trumps])] += 1;
                            }
                            let mixed: Vec<(f64, usize, f64)> = by_length
                                .iter()
                                .enumerate()
                                .filter(|&(_, &n)| n > 0)
                                .map(|(k, &n)| {
                                    let mut at = told;
                                    at.length[trumps as usize] = k as f64;
                                    let (count, fit) = component(&at);
                                    (count, fit, n as f64 / partners.len() as f64)
                                })
                                .collect();
                            for tricks in FEWEST_TRICKS..=game_tricks(strain) {
                                let dealt = partners
                                    .iter()
                                    .map(|p| {
                                        let o = Opposite::Dealt(p);
                                        whole_curve(ours, o.fit(&mine, strain, ours), tricks, situation.counted(&mine, o, strain, ours, None)).unwrap()
                                    })
                                    .sum::<f64>()
                                    / partners.len() as f64;
                                asked.push(Mq { ours, tricks, sigma, made: taken >= tricks, dealt, single: vec![(count, fit, 1.0)], mixed: mixed.clone() });
                            }
                        }
                    }
                }
                asked
            })
            .collect()
    };
    let (training, test) = (collect(false), collect(true));
    type Cell = (bool, usize, usize);
    let loss = |p: f64, made: bool| -(if made { p } else { 1.0 - p }).clamp(1e-12, 1.0).ln();
    let chance = |q: &Mq, comps: &[(f64, usize, f64)], lines: &HashMap<Cell, f64>, w0: f64| -> Option<f64> {
        let width = (w0 * w0 + q.sigma * q.sigma).sqrt();
        comps.iter().map(|&(count, fit, w)| lines.get(&(q.ours, fit, q.tricks)).map(|line| w * normal((count - line) / width))).sum()
    };
    let fit_lines = |pick: fn(&Mq) -> &[(f64, usize, f64)], w0: f64| -> HashMap<Cell, f64> {
        let mut touching: HashMap<Cell, Vec<usize>> = HashMap::new();
        for (i, q) in training.iter().enumerate() {
            for &(_, fit, _) in pick(q) {
                let list = touching.entry((q.ours, fit, q.tricks)).or_default();
                if list.last() != Some(&i) {
                    list.push(i);
                }
            }
        }
        let ternary = |at: &dyn Fn(f64) -> f64| {
            let (mut lo, mut hi) = (-20.0, 60.0);
            for _ in 0..50 {
                let (a, b) = (lo + (hi - lo) / 3.0, hi - (hi - lo) / 3.0);
                if at(a) < at(b) { hi = b } else { lo = a }
            }
            (lo + hi) / 2.0
        };
        let width = |q: &Mq| (w0 * w0 + q.sigma * q.sigma).sqrt();
        // Each component on its own, weighted, to start.
        let mut lines: HashMap<Cell, f64> = touching
            .par_iter()
            .map(|(&cell, list)| {
                let at = |line: f64| {
                    list.iter()
                        .map(|&i| {
                            let q = &training[i];
                            pick(q).iter().filter(|c| (q.ours, c.1, q.tricks) == cell).map(|&(count, _, w)| w * loss(normal((count - line) / width(q)), q.made)).sum::<f64>()
                        })
                        .sum::<f64>()
                };
                (cell, ternary(&at))
            })
            .collect();
        let mut cells: Vec<Cell> = touching.keys().copied().collect();
        cells.sort();
        for _ in 0..4 {
            for &cell in &cells {
                let list = &touching[&cell];
                let at = |line: f64| {
                    let mut with = lines.clone();
                    with.insert(cell, line);
                    list.par_iter().map(|&i| loss(chance(&training[i], pick(&training[i]), &with, w0).unwrap(), training[i].made)).sum::<f64>()
                };
                let best = ternary(&at);
                lines.insert(cell, best);
            }
        }
        lines
    };
    let test_loss = |pick: fn(&Mq) -> &[(f64, usize, f64)], lines: &HashMap<Cell, f64>, w0: f64, ours: bool| {
        let of: Vec<f64> = test.iter().filter(|q| q.ours == ours).filter_map(|q| chance(q, pick(q), lines, w0).map(|p| loss(p, q.made))).collect();
        of.iter().sum::<f64>() / of.len() as f64
    };
    for ours in [true, false] {
        let of: Vec<&Mq> = test.iter().filter(|q| q.ours == ours).collect();
        println!("ROW {} at a suit: {} test questions, dealt {:.5}", if ours { "ours" } else { "theirs" }, of.len(), of.iter().map(|q| loss(q.dealt, q.made)).sum::<f64>() / of.len() as f64);
    }
    let picks: [(&str, fn(&Mq) -> &[(f64, usize, f64)]); 2] = [("rounded length", |q| &q.single), ("spread of lengths", |q| &q.mixed)];
    for (name, pick) in picks {
        for w0 in [3.0, 3.5, 4.0, 4.5] {
            let lines = fit_lines(pick, w0);
            println!("ROW   {name}, w0 {w0}: test ours {:.5}, theirs {:.5}", test_loss(pick, &lines, w0, true), test_loss(pick, &lines, w0, false));
        }
    }
}
