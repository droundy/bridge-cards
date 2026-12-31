use crate::Tables;
use super::*;
use crate::ai::datagen::{auction_by, parse_call, records, table_auction, Record};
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
fn cue_bid_slam_check_conditions_on_the_missing_controls() {
    let table = BiddingSystem::Sheets.convention();
    let situation = table.situation(&calls("1S P 2N P")).unwrap();
    let values = |cards: &str| cards.parse::<Cards>().unwrap().values();
    let hand = Hand::from("S AKQ432 H A32 D KQ C 32".parse::<Cards>().unwrap());
    let good = values("S JT98 H K4 D AJ3 C AQ65");
    let bad = values("S JT98 H KQ4 D JT43 C KQ");
    let dealt: Vec<_> = std::iter::repeat_n(good, ENOUGH)
        .chain(std::iter::repeat_n(bad, 9 * ENOUGH))
        .collect();
    let original: Vec<_> = dealt.iter().map(Opposite::Dealt).collect();
    let slam = Bid::Suit(6, Suit::Spades);
    let weighed = situation.weigh_calls(
        &[slam], Weighing::Placing { prune: false }, &hand, &original, None, &mut Worked::default(), false,
    ).0;
    assert!(weighed.iter().find(|w| w.call == slam).unwrap().chance < SLAM_HOPE);
    let gain = situation.slam_gain_with_controls(&hand, Suit::Spades, &dealt).unwrap();
    assert!(gain > 0.0, "conditional slam gain: {gain} IMPs");
}

#[test]
fn a_possible_slam_is_not_enough_to_cue_if_game_scores_better() {
    let table = BiddingSystem::Sheets.convention();
    let situation = table.situation(&calls("1S P 2N P")).unwrap();
    let hand = Hand::from("S AKJ32 H A32 D KQ C 432".parse::<Cards>().unwrap());
    let partner = "S QT98 H J4 D A43 C AJ65".parse::<Cards>().unwrap().values();
    let dealt = [partner; ENOUGH];
    let partners: Vec<_> = dealt.iter().map(Opposite::Dealt).collect();
    let game = Bid::Suit(4, Suit::Spades);
    let slam = Bid::Suit(6, Suit::Spades);
    let weighed = situation.weigh_calls(
        &[game, slam], Weighing::Placing { prune: false }, &hand, &partners, None, &mut Worked::default(), false,
    ).0;
    let slam = weighed.iter().find(|w| w.call == slam).unwrap();
    assert!(slam.chance >= SLAM_HOPE, "slam chance: {}", slam.chance);
    let gain = situation.slam_gain_with_controls(&hand, Suit::Spades, &dealt).unwrap();
    assert!(gain <= 0.0, "conditional slam gain: {gain} IMPs");
}

#[test]
fn cue_bid_partner_deals_respect_the_return_cue() {
    let table = BiddingSystem::Sheets.convention();
    let hand = Hand::from("S AQ2 H AKQ432 D 43 C A2".parse::<Cards>().unwrap());
    let after_return = calls("1H P 2N P 3C P 3D P");
    let situation = table.situation(&after_return).unwrap();
    let partners = situation.partners(hand.cards);
    assert!(!partners.is_empty());
    assert!(partners.iter().all(|p| p.first_round_control[Suit::Diamonds] == 1));

    let signoff = calls("1H P 2N P 3C P 3D P 4H P");
    let (_, max) = table.shown_bounds(&signoff, 2);
    assert_eq!(max.first_round_control[Suit::Spades], 0);
}

#[test]
fn cue_bid_partner_deals_keep_the_controls_when_the_calls_cannot_be_dealt() {
    let table = BiddingSystem::Sheets.convention();
    // With 32 points here, opener's 1♥ cannot be dealt.
    let hand = Hand::from("S AKQJ H AKQ2 D AKQ C A2".parse::<Cards>().unwrap());
    let situation = table.situation(&calls("1H P 2N P 3C P")).unwrap();
    let partners = situation.partners(hand.cards);
    assert!(!partners.is_empty());
    assert!(partners.iter().all(|p| p.first_round_control[Suit::Clubs] == 1));
    assert!(partners.iter().any(|p| p.hcp > 0));
}

#[test]
fn over_jacoby_a_cue_needs_only_slam_to_beat_game() {
    let table = BiddingSystem::Sheets.convention();
    let jacoby = table.situation(&calls("1H P 2N P")).unwrap();
    assert!(!cueing_needs(jacoby.is_forced()).contains("game to be worth bidding"));
    let natural = table.situation(&calls("1S P 2S P")).unwrap();
    assert!(cueing_needs(natural.is_forced()).contains("game to be worth bidding"));
}

#[test]
fn a_minor_cue_requires_preferring_the_suit_game_to_notrump() {
    let table = BiddingSystem::Sheets.convention();
    let hand = Hand::from("S AK4 H AQ3 D Q32 C KJ32".parse::<Cards>().unwrap());
    let history = calls("1C P 2C P");
    let cue = table.refine2(Bid::Suit(4, Suit::Hearts), &history).unwrap();
    assert!(cue.fits(&hand));

    let situation = table.situation(&history).unwrap();
    let game = Bid::Suit(5, Suit::Clubs);
    let notrump = Bid::NT(3);
    let dealt = situation.partners(hand.cards);
    let partners: Vec<_> = dealt.iter().map(Opposite::Dealt).collect();
    let weighed = situation.weigh_calls(
        &[game, notrump],
        Weighing::Placing { prune: true },
        &hand,
        &partners,
        None,
        &mut Worked::default(),
        false,
    ).0;
    let score = |call| weighed.iter().find(|w| w.call == call).unwrap().score;
    assert!(score(game) > 0.0 && score(notrump) > score(game));
    assert!(!situation.worth_cueing(&hand, Suit::Clubs));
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
    // that nothing else describes.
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
    assert!(!weighs(&table, &passed, Scored::Contract));
    assert!(!matches!(table.refine(&passed), Some(Convention::Judging { .. })));
    let situation = table.situation(&bids).unwrap();
    assert!(situation.calls.iter().any(|&call| call != Bid::Pass), "{:?}", situation.calls);
    let matcher = table.matcher(&bids);
    let mut rng = <rand::rngs::StdRng as rand::SeedableRng>::seed_from_u64(0);
    let mut forced = 0;
    for _ in 0..200 {
        let hand = Hand::from({ let mut all = Cards::ALL; all.pick_rng(&mut rng, 13).unwrap() });
        // Of its own choice, the judgement bids only games and slams here.
        let best = situation.best(&hand);
        assert!(best == Bid::Pass || is_game(best) || is_slam(best), "{best:?} with {}", hand.cards);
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

/// After a redouble of ours, the judgement weighs the calls, as it does after
/// any other auction: the opponents' escape, and the bids over it.
#[test]
fn it_judges_the_bids_after_our_redouble() {
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        let table = system.convention();
        // Over their escape, and to opener after the redouble.
        for auction in ["1S X XX 2H 3S", "1S X XX 2H P", "1S X XX 2H 4S", "1S X XX P 2S"] {
            let bids = calls(auction);
            assert!(weighs(&table, &bids, Scored::Contract), "{system:?} {auction}");
            let meaning = table.refine(&bids);
            assert!(!matches!(meaning, None | Some(Convention::Forced { .. })), "{system:?} {auction}");
        }
    }
}

/// After a double, the judgement describes the bids that nothing else does.
#[test]
fn it_judges_the_bids_after_a_double() {
    for system in BiddingSystem::ALL {
        let table = system.convention();
        // A raise over a double, and a game after partner's takeout double.
        for auction in ["1S 2H 2S X 3S", "1S X P 4H", "1H 2S X P 6H"] {
            let bids = calls(auction);
            assert!(weighs(&table, &bids, Scored::Contract), "{system:?} {auction}");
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
    // We redoubled and they passed: the doubler is still to call.
    assert_eq!((true, true, 1), times("1H X XX P"));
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
    let invites = |auction: &str, call: &str| table.situation(&calls(auction)).unwrap().invitation_by(parse_call(call).unwrap()).is_some();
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
    let (min, max) = situation.bounds(call, true);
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
        assert_eq!(situation.standing, bidder.choose(&bidder.weigh_in_auction(bidder.public(), partner, &mut worked), partner));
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
    our_score_at(crate::Vulnerability::NONE, record, bids, dealer, ours, penalised)
}

/// [`our_score`] where `vulnerability` says who is vulnerable.
fn our_score_at(vulnerability: crate::Vulnerability, record: &Record, bids: &[Bid], dealer: Seat, ours: Seat, penalised: bool) -> i32 {
    let Some((contract, declarer, doubled)) = final_contract(bids, dealer) else { return 0 };
    let strain = match contract {
        Bid::Suit(_, suit) => Some(suit),
        _ => None,
    };
    let s = crate::ai::datagen::STRAINS.iter().position(|&x| x == strain).unwrap();
    let tricks = usize::from(record.tricks(declarer)[s]);
    let level = contract.level().unwrap();
    let points = score(vulnerability.is_vulnerable(declarer), level, strain, doubled || (penalised && tricks + 2 <= level + 6), tricks);
    if declarer == ours || declarer == ours + 2 { points } else { -points }
}

/// `table` without its `Judged` entry.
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
/// and the other way round, against all four without them; the final
/// contracts are scored in double dummy as the data give them.
#[test]
#[ignore = "bids thousands of deals for minutes"]
fn score_judged_entries() {
    let deals: usize = std::env::var("COMPETE_DEALS").map_or(usize::MAX, |d| d.parse().unwrap());
    let only = std::env::var("COMPETE_SYSTEM").ok();
    let records: Vec<Record> = records().into_iter().filter(|r| r.is_test() && only.as_ref().is_none_or(|s| *s == format!("{:?}", r.system))).take(deals).collect();
    let tables: Vec<(BiddingSystem, std::sync::Arc<Convention>, Convention)> = BiddingSystem::ALL
        .into_iter()
        .map(|system| {
            let mut table = system.convention();
            if std::env::var("JUDGE_TOLD").is_ok() {
                table = std::sync::Arc::new(table.judging_as_told(true));
            }
            // Compared with a table that has no penalty doubles, if `JUDGE_DOUBLES` is set.
            let old = if std::env::var("JUDGE_DOUBLES").is_ok() { table.without_penalty_doubles() } else { without_judgement(&table) };
            (system, table, old)
        })
        .collect();
    let started = std::time::Instant::now();
    let gains: Vec<[Option<[i32; 2]>; 2]> = records
        .par_iter()
        .map(|record| {
            let (dealer, hands) = (record.dealer, &record.hands);
            let (_, table, old) = tables.iter().find(|(s, _, _)| *s == record.system).unwrap();
            let bid = |judging: [bool; 4]| auction_by(|seat| if judging[seat as usize] { table } else { old }, *hands, dealer);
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
                fresh.band(call, true);
                count.reading += started.elapsed().as_secs_f64();
                let (least, most) = situation.bounds(call, true);
                // A bid that none of the deals' hands makes reads as any hand
                // with its length.
                count.read_as_made += usize::from(situation.band(call, true).is_none() || situation.making(call).any(|s| s.hcp == hand.hcp));
                count.within += usize::from((least.hcp..=most.hcp).contains(&hand.hcp));
                let w = situation.weigh(&hand).into_iter().find(|w| w.call == call).unwrap();
                if w.chance < 0.5 {
                    let (level, strain) = (call.level().unwrap(), trump(call));
                    count.doubtful[level - 1] += 1;
                    let s = crate::ai::datagen::STRAINS.iter().position(|&x| x == strain).unwrap();
                    let tricks = usize::from(record.tricks(seat)[s]);
                    if tricks < level + 6 {
                        count.doubtful_down[level - 1] += 1;
                        count.doubled_cost[level - 1] += imps(score(false, level, strain, false, tricks) - score(false, level, strain, true, tricks));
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
        println!("1S (3H) reads as {} hands of {:?} high-card points", situation.making(call).count(), situation.band(call, true));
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
                if situation.responding_to().is_some() || call == Bid::Pass || situation.band(call, true).is_none() {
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
                    if let Some(situation) = Situation::new(table, bids, Vec::new()).filter(|s| matches!(s.kind, Kind::Compete)) {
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
/// Writes the auction that each system's table bids on each test deal, at
/// its board's vulnerability ([`Record::table`]), at most `COMPETE_DEALS` of
/// them, to `AUCTIONS_OUT`, a line of the seed and
/// the calls for each deal, so that `match_written_auctions` can match two
/// versions of the code, such as before and after a change to the count.
#[test]
#[ignore = "bids thousands of deals for minutes"]
fn write_auctions() {
    let path = std::env::var("AUCTIONS_OUT").expect("AUCTIONS_OUT names the file to write");
    let deals: usize = std::env::var("COMPETE_DEALS").map_or(usize::MAX, |d| d.parse().unwrap());
    let records: Vec<Record> = records().into_iter().filter(|r| r.is_test()).take(deals).collect();
    let lines: Vec<String> = records
        .par_iter()
        .map(|record| format!("{}\t{}\n", record.seed, crate::ai::bids_string(&table_auction(record.table(), record.hands, record.dealer)).trim()))
        .collect();
    std::fs::write(path, lines.concat()).unwrap();
}

/// A match of the auctions written by `write_auctions` to `AUCTIONS_A`
/// against those in `AUCTIONS_B`, scored double dummy as the data give the
/// tricks, at each deal's board's vulnerability, undoubled and doubled when
/// two or more down.  Each version bids
/// all four seats, so a deal is scored for the side that made the first call
/// in which the two auctions differ, whose bidding the change is taken to
/// have changed: A's score for that side less B's.
#[test]
#[ignore = "needs AUCTIONS_A and AUCTIONS_B"]
fn match_written_auctions() {
    let read = |name: &str| -> HashMap<u64, Vec<Bid>> {
        let path = std::env::var(name).unwrap_or_else(|_| panic!("{name} names a file that write_auctions wrote"));
        std::fs::read_to_string(path)
            .unwrap()
            .lines()
            .map(|line| {
                let (seed, calls) = line.split_once('\t').unwrap();
                (seed.parse().unwrap(), calls.split_whitespace().map(|c| parse_call(c).unwrap()).collect())
            })
            .collect()
    };
    let (a, b) = (read("AUCTIONS_A"), read("AUCTIONS_B"));
    let records: Vec<Record> = records().into_iter().filter(|r| a.contains_key(&r.seed) && b.contains_key(&r.seed)).collect();
    for system in [None, Some(BiddingSystem::Sheets), Some(BiddingSystem::Sayc), Some(BiddingSystem::TwoOverOne)] {
        let of: Vec<&Record> = records.iter().filter(|r| system.is_none_or(|s| r.system == s)).collect();
        for (penalised, scoring) in [(false, "undoubled"), (true, "doubled when two or more down")] {
            let gained: Vec<f64> = of
                .iter()
                .map(|r| {
                    let (one, other) = (&a[&r.seed], &b[&r.seed]);
                    if one == other {
                        return 0.0;
                    }
                    let side = r.dealer + one.iter().zip(other).take_while(|(a, b)| a == b).count();
                    let score = |bids| our_score_at(r.vulnerability(), r, bids, r.dealer, side, penalised);
                    f64::from(imps(score(one) - score(other)))
                })
                .collect();
            let (mean, error) = crate::ai::fitting::mean_and_error(&gained);
            let differ = of.iter().filter(|r| a[&r.seed] != b[&r.seed]).count();
            println!("{}: {} deals, scored {scoring}: {differ} auctions differ; A gains {mean:+.4} IMPs a deal (standard error {error:.4})", system.map_or("All systems".to_string(), |s| format!("{s:?}")), of.len());
        }
    }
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
    let tables: Vec<(BiddingSystem, Convention, Convention)> = BiddingSystem::ALL
        .into_iter()
        .map(|system| {
            let table = system.convention();
            (system, table.judging_as_told(true), (*table).clone())
        })
        .collect();
    team_match("told", &tables);
}

/// A team match like `match_told_against_dealt`, of each system's table,
/// whose judgement asks for aces or key cards with 4NT, against the same
/// table without it, in which nothing asks.
/// The IMPs are the asking team's.
#[test]
#[ignore = "bids thousands of deals for minutes"]
fn match_asking_against_not() {
    let tables: Vec<(BiddingSystem, Convention, Convention)> = vec![
        (BiddingSystem::Sheets, Convention::sheets(), Convention::sheets_with(None)),
        (BiddingSystem::Sayc, Convention::sayc(), Convention::sayc_with(None)),
        (BiddingSystem::TwoOverOne, Convention::two_over_one(), Convention::two_over_one_with(None)),
    ];
    team_match("asking", &tables);
}

/// A team match like `match_told_against_dealt`, of each system's table at
/// each aggression of `AGGRESSIONS` (or a few of them) against the table as
/// it is ([`Convention::with_aggression`]).  Each is the points for suits
/// and for notrump, as in `1/0.5`, or one number for both.
#[test]
#[ignore = "bids thousands of deals for minutes"]
fn match_aggressions() {
    let aggressions = std::env::var("AGGRESSIONS").unwrap_or("-2 -1 1 2 1/0 0/1".to_string());
    for aggression in aggressions.split_whitespace() {
        let points = |text: &str| text.parse::<f64>().unwrap();
        let by = aggression.split_once('/').map_or_else(
            || crate::ai::Aggression::both(points(aggression)),
            |(suits, notrump)| crate::ai::Aggression { suits: points(suits), notrump: points(notrump) },
        );
        let tables: Vec<(BiddingSystem, Convention, Convention)> = BiddingSystem::ALL
            .into_iter()
            .map(|system| (system, system.table().with_aggression(by), (**system.table()).clone()))
            .collect();
        team_match(&format!("aggression {aggression}"), &tables);
    }
}

/// A team match on the test deals, at most `COMPETE_DEALS` of them, of the
/// first of each system's two `tables` against the second: at one table the
/// first sits North and South, at the other East and West.  The IMPs are
/// the first team's, called `name`, scored double dummy as the data give
/// the tricks, undoubled and doubled when two or more down.  Where the
/// auctions part is written to `SCORE_OUT`, if set.  How often each team
/// declares and goes down shows how boldly it bids.
fn team_match(name: &str, tables: &[(BiddingSystem, Convention, Convention)]) {
    let deals: usize = std::env::var("COMPETE_DEALS").map_or(usize::MAX, |d| d.parse().unwrap());
    let records: Vec<Record> = records().into_iter().filter(|r| r.is_test()).take(deals).collect();
    let started = std::time::Instant::now();
    let results: Vec<_> = records
        .par_iter()
        .map(|record| {
            let (dealer, hands) = (record.dealer, &record.hands);
            let (_, first, second) = tables.iter().find(|(s, _, _)| *s == record.system).unwrap();
            let bid = |first_side: Seat| auction_by(|seat| if seat == first_side || seat == first_side + 2 { first } else { second }, *hands, dealer);
            let (one, other) = (bid(Seat::South), bid(Seat::West));
            let gain = (one != other).then(|| [false, true].map(|penalised| imps(our_score(record, &one, dealer, Seat::South, penalised) - our_score(record, &other, dealer, Seat::South, penalised))));
            // Where the two auctions part: the same calls before, and the
            // seat that calls next bids by the first table at one table and by
            // the second at the other.
            let parted = gain.map(|g| {
                let at = one.iter().zip(&other).take_while(|(a, b)| a == b).count();
                let seat = dealer + at;
                let (first_calls, second_calls) = if seat == Seat::South || seat == Seat::North { (&one, &other) } else { (&other, &one) };
                format!(
                    "{}\t{:?}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}",
                    record.seed,
                    record.system,
                    crate::ai::bids_string(&one[..at]).trim(),
                    first_calls.get(at).map_or("-".to_string(), |b| crate::ai::bids_string(&[*b]).trim().to_string()),
                    second_calls.get(at).map_or("-".to_string(), |b| crate::ai::bids_string(&[*b]).trim().to_string()),
                    g[0],
                    g[1],
                    hands[seat],
                    hands[seat + 2],
                    crate::ai::bids_string(first_calls).trim(),
                    crate::ai::bids_string(second_calls).trim(),
                    (0..4).map(|i| format!("{}", hands[dealer + i])).collect::<Vec<_>>().join(" "),
                )
            });
            // Whether each contract was the first team's, and went down.
            let declared: Vec<(bool, bool)> = [(&one, Seat::South), (&other, Seat::West)]
                .into_iter()
                .filter_map(|(bids, first_side)| {
                    let (_, declarer, _) = final_contract(bids, dealer)?;
                    let first = declarer == first_side || declarer == first_side + 2;
                    Some((first, our_score(record, bids, dealer, declarer, false) < 0))
                })
                .collect();
            ((record.system, gain, parted), declared)
        })
        .collect();
    let (gains, declared): (Vec<_>, Vec<_>) = results.into_iter().unzip();
    for (team, first) in [(name, true), ("other", false)] {
        let down: Vec<bool> = declared.iter().flatten().filter(|d| d.0 == first).map(|d| d.1).collect();
        let failed = down.iter().filter(|&&d| d).count();
        println!("The {team} team declares {} contracts and goes down in {:.1}%", down.len(), 100.0 * failed as f64 / down.len().max(1) as f64);
    }
    if let Ok(path) = std::env::var("SCORE_OUT") {
        let lines: Vec<&String> = gains.iter().filter_map(|g| g.2.as_ref()).collect();
        std::fs::write(path, lines.iter().map(|l| format!("{l}\n")).collect::<String>()).unwrap();
    }
    let gains: Vec<(BiddingSystem, Option<[i32; 2]>)> = gains.into_iter().map(|(s, g, _)| (s, g)).collect();
    let report = |system: &str, of: &[Option<[i32; 2]>]| {
        for (k, scoring) in ["undoubled", "doubled when two or more down"].into_iter().enumerate() {
            // A deal whose auctions agree gains nothing.
            let gained: Vec<f64> = of.iter().map(|g| g.map_or(0.0, |g| f64::from(g[k]))).collect();
            let (mean, error) = crate::ai::fitting::mean_and_error(&gained);
            println!(
                "{system}: {} deals in {:.0} s, scored {scoring}: {} auctions differ; the {name} team gains {mean:+.4} IMPs a deal (standard error {error:.4})",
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

/// Prints deals where the judgement's penalty double changed the auction,
/// with what it predicted and the bounds that the calls had shown of each
/// hand: `INSPECT_SHOW` of them from `INSPECT_DEALS` deals, picked at random
/// (by the deals' seeds, so the same every time) and not the worst, which
/// would show only what went wrong; and how well its chances of making match
/// what the deals did.
#[test]
#[ignore = "bids thousands of deals for minutes"]
fn inspect_penalty_doubles() {
    let deals: usize = std::env::var("INSPECT_DEALS").map_or(1500, |d| d.parse().unwrap());
    let show: usize = std::env::var("INSPECT_SHOW").map_or(6, |d| d.parse().unwrap());
    let only = std::env::var("COMPETE_SYSTEM").ok();
    let records: Vec<Record> = records().into_iter().filter(|r| r.is_test() && only.as_ref().is_none_or(|s| *s == format!("{:?}", r.system))).take(deals).collect();
    let tables: Vec<(BiddingSystem, std::sync::Arc<Convention>, Convention)> = BiddingSystem::ALL
        .into_iter()
        .map(|system| {
            let table = system.convention();
            let old = table.without_penalty_doubles();
            (system, table, old)
        })
        .collect();
    let found: Vec<(u64, i32, String, [f64; 3])> = records
        .par_iter()
        .flat_map(|record| {
            let (dealer, hands) = (record.dealer, &record.hands);
            let (_, table, old) = tables.iter().find(|(s, _, _)| *s == record.system).unwrap();
            let bid = |judging: [bool; 4]| auction_by(|seat| if judging[seat as usize] { table } else { old }, *hands, dealer);
            let plain = bid([false; 4]);
            [Seat::South, Seat::West]
                .into_iter()
                .filter_map(|side| {
                    let judged = bid(std::array::from_fn(|i| i == side as usize || i == (side + 2) as usize));
                    // The judging side's first double of the other side's contract.
                    let ours = |i: usize| dealer + i == side || dealer + i == side + 2;
                    let at = judged.iter().enumerate().position(|(i, &b)| b == Bid::Double && ours(i))?;
                    // Only where the auction is not what it would have been.
                    if plain.get(..=at) == Some(&judged[..=at]) {
                        return None;
                    }
                    let gain = imps(our_score(record, &judged, dealer, side, false) - our_score(record, &plain, dealer, side, false));
                    let history = &judged[..at];
                    let situation = table.situation(history)?;
                    let seat = dealer + at;
                    let hand: Hand = hands[seat].into();
                    let weighed = situation.weigh(&hand);
                    let double = weighed.iter().find(|w| w.call == Bid::Double)?;
                    let (contract, declarer, _) = final_contract(history, dealer)?;
                    let strain = match contract {
                        Bid::Suit(_, suit) => Some(suit),
                        _ => None,
                    };
                    let s = crate::ai::datagen::STRAINS.iter().position(|&x| x == strain).unwrap();
                    let tricks = record.tricks(declarer)[s];
                    let mut text = format!(
                        "seed {} {:?} dealer {:?}, doubler {:?}: gain {gain:+} IMPs\n  judged: {}\n  plain:  {}\n",
                        record.seed,
                        record.system,
                        dealer,
                        seat,
                        crate::ai::bids_string(&judged),
                        crate::ai::bids_string(&plain)
                    );
                    for h in [Seat::South, Seat::West, Seat::North, Seat::East] {
                        text += &format!("  {h:?}{}: {} ({} hcp)\n", if h == seat { " (doubler)" } else { "" }, hands[h], hands[h].values().hcp);
                    }
                    text += &format!(
                        "  {contract:?} by {declarer:?} takes {tricks} double dummy (needs {}); weighed: pass makes {:.0}%, double makes {:.0}%, score {:+.1} IMPs, count {:.1}\n",
                        contract.level().unwrap() + 6,
                        100.0 * weighed[0].chance,
                        100.0 * double.chance,
                        double.score,
                        double.count
                    );
                    // What the calls had shown of each hand, as the doubler's
                    // left, partner, right and own hands.
                    for (who, (min, max)) in ["left-hand opponent", "partner", "right-hand opponent", "own hand"].iter().zip(&situation.shown) {
                        text += &format!("  shown of {who}: {}–{} hcp, lengths {:?}–{:?}\n", min.hcp, max.hcp, min.length, max.length);
                    }
                    let over = f64::from(tricks) - (contract.level().unwrap() + 6) as f64;
                    Some((record.seed, gain, text, [weighed[0].chance, f64::from(over >= 0.0), over]))
                })
                .collect::<Vec<_>>()
        })
        .collect();
    let mut found = found;
    let total = found.len();
    let mean = found.iter().map(|(_, g, _, _)| f64::from(*g)).sum::<f64>() / total.max(1) as f64;
    println!("{total} penalty doubles in {deals} deals, mean gain {mean:+.2} IMPs");
    let n = total.max(1) as f64;
    println!(
        "predicted to make {:.0}% of the time, made {:.0}%, mean tricks over the contract {:+.2}",
        100.0 * found.iter().map(|f| f.3[0]).sum::<f64>() / n,
        100.0 * found.iter().map(|f| f.3[1]).sum::<f64>() / n,
        found.iter().map(|f| f.3[2]).sum::<f64>() / n
    );
    let mut gains: Vec<i32> = found.iter().map(|f| f.1).collect();
    gains.sort_unstable();
    println!("gains by decile: {:?}", (0..=10).map(|d| gains[(gains.len() - 1) * d / 10]).collect::<Vec<_>>());
    for (low, high) in [(0.0, 0.3), (0.3, 0.5), (0.5, 0.7), (0.7, 1.01)] {
        let these: Vec<&(u64, i32, String, [f64; 3])> = found.iter().filter(|f| (low..high).contains(&f.3[0])).collect();
        let m = these.len().max(1) as f64;
        println!(
            "  predicted {:.0}–{:.0}%: {} doubles, predicted {:.0}%, made {:.0}%, mean gain {:+.2}",
            100.0 * low,
            100.0 * high.min(1.0),
            these.len(),
            100.0 * these.iter().map(|f| f.3[0]).sum::<f64>() / m,
            100.0 * these.iter().map(|f| f.3[1]).sum::<f64>() / m,
            these.iter().map(|f| f64::from(f.1)).sum::<f64>() / m
        );
    }
    found.sort_by_key(|(seed, ..)| seed.wrapping_mul(0x9E37_79B9_7F4A_7C15));
    for (_, _, text, _) in found.iter().take(show) {
        println!("{text}");
    }
}

/// How well the judgement's chance that their contract makes, where it
/// weighs passing, matches double dummy: in every position of the data's
/// auctions where the standing contract is theirs and the bidder's hand is
/// known, by the chance it gave and by the kind of contract.  The system is
/// `COMPETE_SYSTEM`, `Sheets` unless it says otherwise.
#[test]
#[ignore = "weighs thousands of auctions for minutes"]
fn calibrate_their_contracts() {
    let deals: usize = std::env::var("COMPETE_DEALS").map_or(4000, |d| d.parse().unwrap());
    let name = std::env::var("COMPETE_SYSTEM").unwrap_or("Sheets".to_string());
    let records: Vec<Record> = records().into_iter().filter(|r| r.is_test() && format!("{:?}", r.system) == name).take(deals).collect();
    let tables: Vec<(BiddingSystem, std::sync::Arc<Convention>)> = BiddingSystem::ALL.into_iter().map(|s| (s, s.convention())).collect();
    // For each position: the kind of contract, the chance, whether it made,
    // and whether the position's own contract was a bid of a judged entry.
    let rows: Vec<(usize, f64, bool, i32)> = records
        .par_iter()
        .flat_map(|record| {
            let (_, table) = tables.iter().find(|(s, _)| *s == record.system).unwrap();
            let mut rows = Vec::new();
            for i in 1..record.auction.len() {
                let history = &record.auction[..i];
                let Some(situation) = table.situation(history) else { continue };
                if situation.standing_is_ours() {
                    continue;
                }
                let Some((contract, declarer, doubled)) = final_contract(history, record.dealer) else { continue };
                if doubled {
                    continue;
                }
                let hand: Hand = record.hands[record.dealer + i].into();
                let chance = situation.weigh(&hand)[0].chance;
                let strain = match contract {
                    Bid::Suit(_, suit) => Some(suit),
                    _ => None,
                };
                let s = crate::ai::datagen::STRAINS.iter().position(|&x| x == strain).unwrap();
                let level = contract.level().unwrap();
                let kind = if level >= 6 { 2 } else if is_game(contract) || level + 6 > game_tricks(strain) { 1 } else { 0 };
                let tricks = i32::from(record.tricks(declarer)[s]);
                rows.push((kind, chance, tricks >= (level + 6) as i32, tricks - (level + 6) as i32));
            }
            rows
        })
        .collect();
    println!("{name}: {} positions where passing leaves their contract", rows.len());
    for (kind, label) in ["part-scores", "games", "slams"].into_iter().enumerate() {
        println!("{label}:");
        let these: Vec<_> = rows.iter().filter(|r| r.0 == kind).collect();
        for tenth in 0..10 {
            let (low, high) = (tenth as f64 / 10.0, (tenth + 1) as f64 / 10.0);
            let bucket: Vec<_> = these.iter().filter(|r| r.1 >= low && (r.1 < high || tenth == 9)).collect();
            if bucket.is_empty() {
                continue;
            }
            let n = bucket.len() as f64;
            println!(
                "  predicted {:>3.0}–{:>3.0}%: {:>5} positions, predicted {:>3.0}%, made {:>3.0}%, mean tricks over {:+.2}",
                100.0 * low,
                100.0 * high,
                bucket.len(),
                100.0 * bucket.iter().map(|r| r.1).sum::<f64>() / n,
                100.0 * bucket.iter().filter(|r| r.2).count() as f64 / n,
                bucket.iter().map(|r| f64::from(r.3)).sum::<f64>() / n
            );
        }
        let n = these.len().max(1) as f64;
        println!("  all: predicted {:.0}%, made {:.0}%", 100.0 * these.iter().map(|r| r.1).sum::<f64>() / n, 100.0 * these.iter().filter(|r| r.2).count() as f64 / n);
    }
}

/// What a meaning is, for `explain_penalty_doubles`: which entry made it,
/// and the bounds it shows.
fn meaning_text(meaning: &Convention) -> String {
    let (min, max) = meaning.bounds();
    let shown = format!("shows {}–{} hcp, lengths {:?}–{:?}", min.hcp, max.hcp, min.length, max.length).replace("PerSuit { internal: ", "").replace(" }", "");
    match meaning {
        Convention::Judging { the_name, .. } => format!("judgement, '{the_name}'; {shown}"),
        Convention::Simple { the_name, .. } => format!("table entry (simple) '{the_name}'; {shown}"),
        Convention::Rule { the_name, .. } => format!("table entry (rule) '{the_name}'; {shown}"),
        Convention::Forced { the_name, .. } => format!("forced '{the_name}'; {shown}"),
        Convention::Explored { the_name, .. } => format!("exploring '{the_name}'; {shown}"),
        _ => format!("other; {shown}"),
    }
}

/// Prints, for the seeded Sheets deals named by `EXPLAIN_SEEDS` (comma
/// separated), where the judgement makes a penalty double: the auction, the
/// hands, how each call before the double is read (which entry made it,
/// and what it shows), what the judgement thought of each hand at the
/// double, and what it weighed.
#[test]
#[ignore = "prints"]
fn explain_penalty_doubles() {
    let seeds: Vec<u64> = std::env::var("EXPLAIN_SEEDS").unwrap().split(',').map(|s| s.trim().parse().unwrap()).collect();
    let table = BiddingSystem::Sheets.convention();
    let without = std::sync::Arc::new(table.without_penalty_doubles());
    for seed in seeds {
        let (_, hands, bids) = crate::ai::seeded_deal(&table, seed);
        let (_, _, plain) = crate::ai::seeded_deal(&without, seed);
        let Some(at) = (0..bids.len()).find(|&i| plain.get(i) != Some(&bids[i])).filter(|&i| bids[i] == Bid::Double) else {
            println!("seed {seed}: no penalty double ({})\n", crate::ai::bids_string(&bids));
            continue;
        };
        println!("seed {seed}: {}\n  without: {}", crate::ai::bids_string(&bids), crate::ai::bids_string(&plain));
        for (i, h) in hands.iter().enumerate() {
            println!("  seat {i} (calls {i}, {}, ...){}: {h} ({} hcp)", i + 4, if i == at % 4 { "  <- doubles" } else { "" }, h.values().hcp);
        }
        for k in 0..at {
            if bids[k] == Bid::Pass {
                continue;
            }
            let meaning = table.refine(&bids[..=k]);
            println!("  call {k} by seat {}: {:?} = {}", k % 4, bids[k], meaning.as_ref().map_or("no meaning".to_string(), meaning_text));
        }
        let situation = table.situation(&bids[..at]).unwrap();
        let hand: Hand = hands[at % 4].into();
        for (who, (min, max)) in ["left-hand opponent", "partner", "right-hand opponent", "own hand"].iter().zip(&situation.shown) {
            println!("  the judgement counted the {who} at {}–{} hcp, lengths {:?}–{:?}", min.hcp, max.hcp, min.length, max.length);
        }
        let weighed = situation.weigh(&hand);
        for w in weighed.iter().filter(|w| matches!(w.call, Bid::Pass | Bid::Double)) {
            println!("  weighed {:?}: their contract {:?} makes {:.0}%, {:+.1} IMPs over passing, count {:.1}", w.call, w.contract, 100.0 * w.chance, w.score, w.count);
        }
        println!();
    }
}

/// A bid of the judgement's shows the strength of the hands that make it:
/// its points are narrower than all that a hand may hold, whatever the
/// calls before it showed.  (A slam places the contract, and shows only its
/// length, which the judgement says in [`Situation::band`], as does a
/// contract placed after an ask; the ask shows nothing, and nor may a game
/// that the seat may not pass below.)  A rare bid
/// that no hand makes in the deals, even with the seat's earlier calls
/// dropped ([`Situation::making_hands`]), shows only its length; there are
/// few.
#[test]
fn a_judged_bid_narrows_the_points_that_it_shows() {
    let deals: u64 = std::env::var("NARROW_DEALS").map_or(150, |d| d.parse().unwrap());
    let mut failures: Vec<String> = Vec::new();
    let mut unreadable: Vec<String> = Vec::new();
    let mut judged = 0;
    for system in BiddingSystem::ALL {
        let table = system.convention();
        for (seed, _, bids) in crate::ai::seeded_deals(table.clone(), deals) {
            for i in 0..bids.len() {
                let Some(meaning) = table.refine(&bids[..=i]) else { continue };
                let Convention::Judging { the_name, call, situation, .. } = &meaning else { continue };
                let call = *call;
                // An ask shows nothing, and the contract placed after its
                // answer only its length.
                let asks = situation.ask_by(call).is_some();
                // Nor does a game in a game force that the weakest hands
                // bid too, such as responder's preference after 2C.
                let forced_game = !situation.passable && is_game(call);
                if call == Bid::Pass || is_slam(call) || asks || forced_game || super::placing(&table, &bids[..i]).is_some() {
                    continue;
                }
                judged += 1;
                let (min, max) = meaning.bounds();
                // Only the suit that was bid has its suit high card points bounded.
                for suit in bridge_deck::Suit::ALL {
                    if Some(suit) != trump(call) {
                        assert_eq!(
                            (min.shcp_in[suit], max.shcp_in[suit]),
                            (HandValuation::MIN.shcp_in[suit], HandValuation::MAX.shcp_in[suit]),
                            "{system:?} seed {seed}: {} bounds the SHCP in {suit:?}",
                            crate::ai::bids_string(&bids[..=i])
                        );
                    }
                }
                if min.hcp == HandValuation::MIN.hcp && max.hcp == HandValuation::MAX.hcp {
                    let list = if situation.making_hands(call, true, true).is_empty() { &mut unreadable } else { &mut failures };
                    list.push(format!(
                        "{system:?} seed {seed}: {} ({the_name}, {}) shows {}–{} hcp",
                        crate::ai::bids_string(&bids[..=i]),
                        if situation.responding_to().is_some() { "a response" } else { "against the opponents" },
                        min.hcp,
                        max.hcp,
                    ));
                }
            }
        }
    }
    let responses = failures.iter().filter(|f| f.contains("a response")).count();
    for f in failures.iter().chain(&unreadable).take(15) {
        println!("{f}");
    }
    assert!(failures.is_empty(), "{} of {judged} judged bids show no points ({responses} of them responses)", failures.len());
    assert!(unreadable.len() * 50 <= judged, "{} of {judged} judged bids are made by no hand in the deals", unreadable.len());
}

/// Prints how the judgement reads the last call of `EXPLAIN_AUCTION` (as
/// `bids_string` writes it) after `EXPLAIN_SEED` in `EXPLAIN_SYSTEM`: the
/// situation's flags, and the points of the hands that make each call.
#[test]
#[ignore = "prints"]
fn explain_a_judged_call() {
    let system = match std::env::var("EXPLAIN_SYSTEM").as_deref() {
        Ok("sayc") => BiddingSystem::Sayc,
        Ok("2/1") => BiddingSystem::TwoOverOne,
        _ => BiddingSystem::Sheets,
    };
    let table = system.convention();
    let seed: u64 = std::env::var("EXPLAIN_SEED").unwrap().parse().unwrap();
    let (_, hands, bids) = crate::ai::seeded_deal(&table, seed);
    let n = calls(&std::env::var("EXPLAIN_AUCTION").unwrap()).len();
    assert_eq!(&bids[..n], &calls(&std::env::var("EXPLAIN_AUCTION").unwrap())[..]);
    let history = &bids[..n - 1];
    let situation = table.situation(history).unwrap();
    let hand: Hand = hands[(n - 1) % 4].into();
    println!("{system:?} seed {seed}: {}; the call {:?} was made with {} ({} hcp)", crate::ai::bids_string(&bids[..n]), bids[n - 1], hands[(n - 1) % 4], hand.values.hcp);
    println!("passable {}, forced {}, ours {}, kind {:?}", situation.passable, situation.forced, situation.ours, situation.kind);
    for w in situation.weigh(&hand) {
        let band = situation.band(w.call, true);
        println!("  {:?}: {:+.1} IMPs, makes {:.0}%, band {band:?}", w.call, w.score, 100.0 * w.chance);
    }
    println!("the judgement makes {:?} with it", situation.best(&hand));
}

/// How well the hands that the judgement reads a bid by match the hand that
/// made it: for every judged bid of seeded deals, whether the bidder's high
/// card points are within the band that it shows, and how far they are from
/// the mean of the hands that make it in the deals, for the bids that the
/// deals as first dealt have hands for and for those that needed them dealt
/// again ([`Situation::making_hands`]).  Prints; set `MATCH_DEALS` for more.
#[test]
#[ignore = "prints"]
fn redealt_hands_match_the_hand_that_bid() {
    let deals: u64 = std::env::var("MATCH_DEALS").map_or(300, |d| d.parse().unwrap());
    // For each bid: whether it was redealt, whether the bidder's points are in
    // the band, the distance from the mean of the hands, how many hands make
    // it, and whether the suit's length is, and its text.
    let mut rows: Vec<(bool, bool, f64, usize, bool, String)> = Vec::new();
    for system in BiddingSystem::ALL {
        let table = system.convention();
        for (seed, hands, bids) in crate::ai::seeded_deals(table.clone(), deals) {
            for i in 0..bids.len() {
                let Some(Convention::Judging { call, situation, .. }) = table.refine(&bids[..=i]) else { continue };
                if call == Bid::Pass || is_slam(call) {
                    continue;
                }
                let made = situation.making_hands(call, true, true);
                if made.is_empty() {
                    continue;
                }
                let hand = hands[i % 4].values();
                let redealt = situation.making(call).next().is_none();
                let band = situation.band(call, true).unwrap();
                let mean = made.iter().map(|h| f64::from(h.hcp)).sum::<f64>() / made.len() as f64;
                let long_enough = match call {
                    Bid::Suit(_, suit) => hand.length[suit] >= situation.length_bounds(call).0.length[suit],
                    _ => true,
                };
                rows.push((
                    redealt,
                    (band.0..=band.1).contains(&hand.hcp),
                    (f64::from(hand.hcp) - mean).abs(),
                    made.len(),
                    long_enough,
                    format!("{system:?} seed {seed}: {} with {} hcp, band {}–{}, {} hands of mean {mean:.1}", crate::ai::bids_string(&bids[..=i]), hand.hcp, band.0, band.1, made.len()),
                ));
            }
        }
    }
    for (redealt, label) in [(false, "dealt first time"), (true, "dealt again")] {
        let these: Vec<_> = rows.iter().filter(|r| r.0 == redealt).collect();
        let n = these.len().max(1) as f64;
        println!(
            "{label}: {} bids; bidder's points within the band {:.0}%; long enough in the suit {:.0}%; mean distance of the bidder's points from the hands' mean {:.1}; hands found, median {}",
            these.len(),
            100.0 * these.iter().filter(|r| r.1).count() as f64 / n,
            100.0 * these.iter().filter(|r| r.4).count() as f64 / n,
            these.iter().map(|r| r.2).sum::<f64>() / n,
            {
                let mut counts: Vec<usize> = these.iter().map(|r| r.3).collect();
                counts.sort_unstable();
                counts.get(counts.len() / 2).copied().unwrap_or(0)
            }
        );
    }
    for r in rows.iter().filter(|r| r.0).take(20) {
        println!("  {}{}", r.5, if r.1 { "" } else { "   <- outside the band" });
    }
}

/// How often the judgement makes a penalty double in seeded auctions:
/// prints, for each system, the auctions that have one, among those of
/// `COUNT_DEALS` deals (default 1,000), with the contract doubled.
#[test]
#[ignore = "prints"]
fn count_penalty_doubles() {
    let deals: u64 = std::env::var("COUNT_DEALS").map_or(1000, |d| d.parse().unwrap());
    for system in BiddingSystem::ALL {
        let table = system.convention();
        let (mut auctions, mut with_double, mut doubles, mut shown) = (0, 0, 0, Vec::new());
        for (seed, _, bids) in crate::ai::seeded_deals(table.clone(), deals) {
            auctions += 1;
            let mut any = false;
            for i in 0..bids.len() {
                if bids[i] != Bid::Double {
                    continue;
                }
                let Some(Convention::Judging { call: Bid::Double, .. }) = table.refine(&bids[..=i]) else { continue };
                doubles += 1;
                if !any && shown.len() < 8 {
                    shown.push(format!("seed {seed}: {}", crate::ai::bids_string(&bids)));
                }
                any = true;
            }
            with_double += usize::from(any);
        }
        println!("{system:?}: {with_double} of {auctions} auctions have a penalty double ({:.1}%), {doubles} doubles in all", 100.0 * with_double as f64 / auctions as f64);
        for s in shown {
            println!("  {s}");
        }
    }
}

/// How wide the points that a judged bid shows are, and how much of that is
/// the thin tails of the hands that make it: for the judged bids of
/// seeded deals, prints the widths of the band and of the band without the
/// `TAIL` fraction (default 0.02) of the hands at each end, and how often
/// the hand that made the bid is within each.  Prints; `WIDTH_DEALS` sets the
/// number of deals.
#[test]
#[ignore = "prints"]
fn how_wide_are_the_judged_bands() {
    let deals: u64 = std::env::var("WIDTH_DEALS").map_or(300, |d| d.parse().unwrap());
    let tail: f64 = std::env::var("TAIL").map_or(0.02, |d| d.parse().unwrap());
    let mut rows: Vec<(u8, u8, u8, u8, u8, String)> = Vec::new();
    for system in BiddingSystem::ALL {
        let table = system.convention();
        for (seed, hands, bids) in crate::ai::seeded_deals(table.clone(), deals) {
            for i in 0..bids.len() {
                let Some(Convention::Judging { call, situation, .. }) = table.refine(&bids[..=i]) else { continue };
                if call == Bid::Pass || is_slam(call) || call == Bid::Double {
                    continue;
                }
                let made = situation.making_hands(call, true, true);
                if made.len() < 20 {
                    continue;
                }
                let Some((least, most)) = situation.band(call, true) else { continue };
                let mut hcps: Vec<u8> = made.iter().map(|h| h.hcp).collect();
                hcps.sort_unstable();
                let cut = (hcps.len() as f64 * tail) as usize;
                let (lo, hi) = (hcps[cut], hcps[hcps.len() - 1 - cut]);
                let mine = hands[i % 4].values().hcp;
                rows.push((least, most, lo, hi, mine, format!("{system:?} seed {seed}: {} ({} hands)", crate::ai::bids_string(&bids[..=i]), made.len())));
            }
        }
    }
    let n = rows.len() as f64;
    let width = |r: &(u8, u8, u8, u8, u8, String), trimmed: bool| if trimmed { f64::from(r.3 - r.2) } else { f64::from(r.1.min(40) - r.0) };
    println!("{} judged bids with 20 or more hands", rows.len());
    for trimmed in [false, true] {
        let mean = rows.iter().map(|r| width(r, trimmed)).sum::<f64>() / n;
        let inside = rows.iter().filter(|r| if trimmed { (r.2..=r.3).contains(&r.4) } else { (r.0..=r.1).contains(&r.4) }).count() as f64 / n;
        println!("{}: mean width {mean:.1} points, the bidder's hand inside {:.1}%", if trimmed { "trimmed" } else { "band" }, 100.0 * inside);
    }
    let mut widest: Vec<_> = rows.iter().collect();
    widest.sort_by(|a, b| width(b, false).total_cmp(&width(a, false)));
    for r in widest.iter().take(12) {
        println!("  band {}–{}, trimmed {}–{}, bidder {}: {}", r.0, r.1, r.2, r.3, r.4, r.5);
    }
}

/// Prints every point count that each call of `EXPLAIN_SEEDS`' auctions (in
/// `EXPLAIN_SYSTEM`, default Sheets) bounds, as the table reads it: the
/// counts that are narrower than all that a hand may hold.
#[test]
#[ignore = "prints"]
fn print_point_counts_shown() {
    let system = match std::env::var("EXPLAIN_SYSTEM").as_deref() {
        Ok("sayc") => BiddingSystem::Sayc,
        Ok("2/1") => BiddingSystem::TwoOverOne,
        _ => BiddingSystem::Sheets,
    };
    let table = system.convention();
    for seed in std::env::var("EXPLAIN_SEEDS").unwrap().split(',').map(|s| s.trim().parse::<u64>().unwrap()) {
        let (_, hands, bids) = crate::ai::seeded_deal(&table, seed);
        println!("seed {seed}: {}", crate::ai::bids_string(&bids));
        for k in 0..bids.len() {
            let Some(meaning) = table.refine(&bids[..=k]) else { continue };
            let (min, max) = meaning.bounds();
            let v = hands[k % 4].values();
            let mut counts = Vec::new();
            let mut add = |name: &str, lo: u8, hi: u8, any_hi: u8, had: u8| {
                if lo > 0 || hi < any_hi {
                    counts.push(format!("{name} {lo}–{hi} (had {had})"));
                }
            };
            add("hcp", min.hcp, max.hcp, HandValuation::MAX.hcp, v.hcp);
            add("lhcp", min.lhcp, max.lhcp, HandValuation::MAX.lhcp, v.lhcp);
            add("shcp2", min.shcp2, max.shcp2, HandValuation::MAX.shcp2, v.shcp2);
            add("nltc2", min.nltc2, max.nltc2, HandValuation::MAX.nltc2, v.nltc2);
            for suit in bridge_deck::Suit::ALL {
                add(&format!("shcp_in {suit:?}"), min.shcp_in[suit], max.shcp_in[suit], HandValuation::MAX.shcp_in[suit], v.shcp_in[suit]);
            }
            println!("  call {k} by seat {}: {:?} ({}): {}", k % 4, bids[k], meaning_text(&meaning).split(';').next().unwrap_or(""), if counts.is_empty() { "no point count".to_string() } else { counts.join(", ") });
        }
    }
}

/// Which point count a judged suit bid is best predicted by: for the judged
/// bids of seeded deals that name a suit, how wide each count is over the
/// hands that make the bid (the band, and the standard deviation), so that
/// the count that the judgement weighs by should be the narrowest.  Prints;
/// `WIDTH_DEALS` sets the number of deals.
#[test]
#[ignore = "prints"]
fn which_count_predicts_a_judged_bid() {
    let deals: u64 = std::env::var("WIDTH_DEALS").map_or(300, |d| d.parse().unwrap());
    let names = ["hcp", "lhcp", "shcp_in of the bid suit", "shcp2"];
    let (mut bands, mut sds, mut n) = ([0.0; 4], [0.0; 4], 0.0);
    let mut narrowest = [0usize; 4];
    let mut by_kind: std::collections::BTreeMap<&str, ([f64; 4], f64)> = Default::default();
    for system in BiddingSystem::ALL {
        let table = system.convention();
        for (_, _, bids) in crate::ai::seeded_deals(table.clone(), deals) {
            for i in 0..bids.len() {
                let Some(Convention::Judging { call, situation, .. }) = table.refine(&bids[..=i]) else { continue };
                let Some(suit) = trump(call) else { continue };
                if is_slam(call) || call == Bid::Pass {
                    continue;
                }
                let made = situation.making_hands(call, true, true);
                if made.len() < 20 {
                    continue;
                }
                let counts = |h: &HandValuation| [f64::from(h.hcp), f64::from(h.lhcp), f64::from(h.shcp_in[suit]), f64::from(h.shcp2) / 2.0];
                let (mut lo, mut hi, mut sum, mut squares) = ([f64::MAX; 4], [0.0f64; 4], [0.0; 4], [0.0; 4]);
                for h in made.iter() {
                    for (k, c) in counts(h).into_iter().enumerate() {
                        (lo[k], hi[k], sum[k], squares[k]) = (lo[k].min(c), hi[k].max(c), sum[k] + c, squares[k] + c * c);
                    }
                }
                let m = made.len() as f64;
                let sd: Vec<f64> = (0..4).map(|k| (squares[k] / m - (sum[k] / m).powi(2)).max(0.0).sqrt()).collect();
                for k in 0..4 {
                    bands[k] += hi[k] - lo[k];
                    sds[k] += sd[k];
                }
                narrowest[(0..4).min_by(|&a, &b| sd[a].total_cmp(&sd[b])).unwrap()] += 1;
                n += 1.0;
                let kind = if situation.responding_to().is_some() { "responses" } else { "against the opponents" };
                let e = by_kind.entry(kind).or_default();
                for k in 0..4 {
                    e.0[k] += sd[k];
                }
                e.1 += 1.0;
            }
        }
    }
    println!("{n} judged suit bids with 20 or more hands");
    for k in 0..4 {
        println!("{:>26}: mean band {:.1}, mean standard deviation {:.2}, narrowest for {} bids", names[k], bands[k] / n, sds[k] / n, narrowest[k]);
    }
    for (kind, (sd, n)) in by_kind {
        println!("  {kind} ({n}): standard deviations {:?}", sd.iter().map(|s| (100.0 * s / n).round() / 100.0).collect::<Vec<_>>());
    }
}

/// The forced notrump fits every hand, so in SAYC and 2/1 it comes after the
/// judgement's own bids, or the robots would bid it rather than judge.
#[test]
fn the_forced_notrump_comes_after_the_judgement() {
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        let table = system.convention();
        let last = |is: fn(&Convention) -> bool| table.entries().iter().rposition(is).unwrap();
        let judged = last(|e| matches!(e, Convention::Judged { .. }));
        let forced = last(|e| matches!(e, Convention::Forced { .. }));
        assert!(judged < forced, "{system:?}");
    }
}

/// The judgement weighs each call by the first of its conventions that
/// applies, which names it and says what it asks of the hand.
#[test]
fn each_call_is_weighed_by_one_of_the_judgements_conventions() {
    let table = BiddingSystem::Sayc.convention();
    let needs = |controls: &[Suit]| {
        let mut min = HandValuation::MIN;
        controls.iter().for_each(|&suit| min.first_round_control[suit] = 1);
        min
    };
    use Suit::*;
    for (auction, expected) in [
        ("1N P 4C", Some(("Gerber", needs(&[])))),
        // Over notrump 4NT is natural, and with a suit agreed it asks.
        ("1N P 4N", Some((crate::ai::JUDGEMENT, needs(&[])))),
        ("1S P 3S P 4N", Some(("Blackwood", needs(&[])))),
        ("2S P 2N", Some(("Feature ask", needs(&[])))),
        ("2S X 2N", Some(("Feature ask", needs(&[])))),
        // After a cue bid the ask and the slam need the controls that nobody
        // has shown, but over a sign-off the ask can find them out.
        ("1S P 3S P 4C P 4N", Some(("Blackwood", needs(&[Diamonds, Hearts])))),
        ("1S P 3S P 4C P 6S", Some(("Slam after a cue bid", needs(&[Diamonds, Hearts])))),
        ("1S P 3S P 4C P 4S P 4N", Some(("Blackwood", needs(&[])))),
        ("1S P 3S P 4C P 4S P 6S", Some(("Slam after a cue bid", needs(&[Diamonds, Hearts])))),
        ("1S P 3S P 4C P 6H", None),
        // Only a game or more is doubled for penalty.
        ("1S P 4S X", Some(("Penalty double", needs(&[])))),
        ("1S P 2S P P X", None),
    ] {
        let option = table.judged_option(&calls(auction)).map(|(_, entry)| (entry.the_name(), entry.bounds().0));
        assert_eq!(option, expected, "{auction}");
        // Partner may pass anything but an ask.
        let asks = expected.is_some_and(|(name, _)| ["Blackwood", "Gerber", "Feature ask"].contains(&name));
        let forcing = table.refine(&calls(auction)).map_or(Forcing::Passable, |meaning| meaning.is_forcing());
        assert_eq!(forcing == Forcing::Forcing, asks, "{auction}");
    }
}

/// Prints the seeds of `FIND_DEALS` (default 3,000) seeded Sheets deals whose
/// auction is `FIND_AUCTION`, as `bids_string` writes it.
#[test]
#[ignore = "prints"]
fn find_seeds_of_an_auction() {
    let deals: u64 = std::env::var("FIND_DEALS").map_or(3000, |d| d.parse().unwrap());
    let want = std::env::var("FIND_AUCTION").unwrap();
    let table = BiddingSystem::Sheets.convention();
    for (seed, _, bids) in crate::ai::seeded_deals(table, deals) {
        if crate::ai::bids_string(&bids) == want {
            println!("seed {seed}");
        }
    }
}

mod team_match;

#[test]
fn it_weighs_a_penalty_double_of_their_part_score_after_a_redouble() {
    let table = BiddingSystem::Sayc.convention();
    // They opened 1S and redoubled partner's takeout double, and ran from
    // our 2C to 2S; we hold strong spades behind the opener.
    let hand = Hand::from("S KQJ9 H A32 D K32 C Q32".parse::<Cards>().unwrap());
    let situation = table.situation(&calls("1S X XX 2C 2S P P")).unwrap();
    assert!(situation.calls.contains(&Bid::Double));
    let weighed = situation.weigh(&hand);
    let double = weighed.iter().find(|w| w.call == Bid::Double).expect("no double weighed");
    assert!(double.score > 0.0, "{weighed:?}");
}

/// The calls of `bids` that save against the opponents' game: bids over a
/// game or more of theirs, by a side that has not bid a game itself.  Each
/// is given by how many calls came before it.
fn saves(bids: &[Bid]) -> Vec<usize> {
    let game_or_more = |bid: Bid| ContractKind::of(bid) >= ContractKind::Game;
    let mut found = Vec::new();
    let mut standing: Option<usize> = None;
    for (i, &bid) in bids.iter().enumerate() {
        if !bid.is_contract() {
            continue;
        }
        let ours_before = || bids[..i].iter().enumerate().any(|(j, &b)| (i - j) % 2 == 0 && game_or_more(b));
        if standing.is_some_and(|s| (i - s) % 2 == 1 && game_or_more(bids[s])) && !ours_before() {
            found.push(i);
        }
        standing = Some(i);
    }
    found
}

#[test]
#[ignore = "prints how vulnerability changes games and saves against their game; SACRIFICE_DEALS deals (2000)"]
fn measure_games_and_saves() {
    use crate::Vulnerable;
    let deals: u64 = std::env::var("SACRIFICE_DEALS").map_or(2000, |d| d.parse().unwrap());
    for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
        for (dealers, others) in [(false, false), (true, true), (true, false), (false, true)] {
            let vulnerable = Vulnerable { dealers, others };
            let table = system.table_at(vulnerable);
            let auctions: Vec<(u64, crate::Seated<Cards>, Seat, Vec<Bid>)> = (0..deals)
                .into_par_iter()
                .map(|seed| {
                    let (hands, dealer) = crate::ai::datagen::deal(seed);
                    (seed, hands, dealer, table_auction(table, hands, dealer))
                })
                .collect();
            // By side, the dealer's first: each save's trumps between the hands.
            let found: Vec<(usize, usize, String)> = auctions
                .iter()
                .flat_map(|(seed, hands, dealer, bids)| {
                    saves(bids).into_iter().map(move |i| {
                        let seat = *dealer + i;
                        let trumps = trump(bids[i]).map_or(0, |suit| (hands[seat] + hands[seat + 2]).in_suit(suit).len());
                        (i % 2, trumps, format!("{seed} {}", crate::ai::bids_string(bids)))
                    })
                })
                .collect();
            // By side, the games and slams that each side's contract is.
            let games = |side: usize| {
                auctions
                    .iter()
                    .filter(|(_, _, _, bids)| {
                        bids.iter().rposition(|b| b.is_contract()).is_some_and(|last| {
                            last % 2 == side && ContractKind::of(bids[last]) >= ContractKind::Game
                        })
                    })
                    .count()
            };
            for side in 0..2 {
                let (us, them) = (vulnerable.ours(side), vulnerable.theirs(side));
                let of: Vec<_> = found.iter().filter(|f| f.0 == side).collect();
                let short: Vec<_> = of.iter().filter(|f| f.1 < 10).collect();
                println!("{system:?} {} side, {}vulnerable against {}vulnerable: {} games, {} saves, {} with fewer than 10 trumps", ["dealer's", "other"][side], if us { "" } else { "not " }, if them { "" } else { "not " }, games(side), of.len(), short.len());
                if us && !them {
                    for f in &short {
                        println!("    {} trumps: {}", f.1, f.2);
                    }
                }
            }
        }
    }
}

/// Over their 1♥, partner's 1♠ overcall and their jump to game, a weak hand
/// with four or five spades saves in 4♠ only at favourable vulnerability:
/// vulnerable against not, going down costs too much, even with ten trumps
/// between the hands.
#[test]
fn a_save_depends_on_the_vulnerability() {
    use crate::Vulnerable;
    let bids = calls("1H 1S 4H");
    // The seat to call sits on the other side from the dealer.
    let favourable = Vulnerable { dealers: true, others: false };
    let unfavourable = Vulnerable { dealers: false, others: true };
    for hand in ["S K932 H 32 D Q8432 C 92", "S K9832 H 2 D Q843 C 932"] {
        let hand: Hand = hand.parse::<Cards>().unwrap().into();
        let bid = |vulnerable| BiddingSystem::Sayc.table_at(vulnerable).bid_for(&bids, &hand);
        assert_eq!(bid(favourable), Bid::Suit(4, bridge_deck::Suit::Spades), "{hand:?}");
        assert_eq!(bid(unfavourable), Bid::Pass, "{hand:?}");
    }
}
