use super::*;
use bridge_deck::Cards;

fn losers(a: &str, b: &str, strain: Option<Suit>) -> usize {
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
    assert_eq!(
        2,
        losers(
            "S AKQ52 H QJ43 D K43 C A",
            "S JT943 H 5 D QJ52 C K83",
            spades
        )
    );
    // And a void stops the ace.
    assert_eq!(
        1,
        losers(
            "S AKQ52 H QJ43 D K432 C -",
            "S JT943 H - D QJ65 C K843",
            spades
        )
    );
}

#[test]
fn trumps_lose_by_their_own_top_cards() {
    // The ace and king of trumps are missing from ten trumps: the defenders'
    // three may split with them apart, but one hand has two.
    assert_eq!(
        2,
        losers(
            "S QJ952 H AK2 D AK2 C A2",
            "S T8743 H 543 D 543 C K3",
            Some(Suit::Spades)
        )
    );
    // From eleven trumps they may fall together.
    assert_eq!(
        1,
        losers(
            "S QJ9652 H AK2 D AK2 C A",
            "S T8743 H 543 D 543 C 32",
            Some(Suit::Spades)
        )
    );
}

#[test]
fn at_notrump_a_suit_runs_once_the_top_cards_outlast_us() {
    // Two clubs each, the ace and king missing: the defenders have nine, so
    // one of them has five, all winners.
    assert_eq!(
        5,
        losers("S AKQJ H AKQ2 D AKJ C 32", "S 432 H J43 D Q432 C 54", None)
    );
    // With the queen in a hand and three to follow with, only two cash.
    assert_eq!(
        2,
        losers("S AKQJ H AKQ D AKJ C Q32", "S 5432 H J43 D Q43 C 654", None)
    );
    // A suit that neither hand holds.
    assert_eq!(
        7,
        losers(
            "S AKQJ52 H AKQJ2 D AK C -",
            "S T9876 H T9876 D QJT C -",
            None
        )
    );
}

#[test]
fn a_hand_with_no_trumps_cannot_ruff() {
    // Partner has no spade, so partner's void in hearts stops nothing, and my
    // three hearts all follow.
    assert_eq!(
        3,
        losers(
            "S AKQJT98 H 432 D AK C A",
            "S - H - D QJT98765 C K5432",
            Some(Suit::Spades)
        )
    );
}

fn values(hand: &str) -> HandValuation {
    hand.parse::<Cards>().unwrap().values()
}

#[test]
fn a_missing_ace_and_a_king_behind_our_ace_are_one_quick_loser() {
    // The ace of clubs is missing, and the king of diamonds under our ace.
    let (mine, partner) = ("S AKQ52 H AK4 D A53 C 72", "S J943 H QJ2 D Q42 C K43");
    let spades = Some(Suit::Spades);
    for strain in [spades, None] {
        assert_eq!(1, losers(mine, partner, strain));
        // Partner shows exactly that hand, or only no ace and no king of
        // diamonds, with no void.
        let shown = values(partner);
        assert_eq!(
            Some(1),
            fewest_quick_losers(&values(mine), &shown, &shown, strain)
        );
        let (mut min, mut max) = (HandValuation::MIN, HandValuation::MAX.with_aces(0));
        min.length = [1; 4].into();
        max.king_in_suit[Suit::Diamonds] = 0;
        assert_eq!(
            Some(1),
            fewest_quick_losers(&values(mine), &min, &max, strain)
        );
    }
}

#[test]
fn an_ace_answer_is_taken_to_deny_a_void() {
    // Two aces are mine and partner answers one, so one of the minor aces is
    // out.
    let mine = values("S AKQJ5 H AKQ4 D K53 C 7");
    let (min, max) = (
        HandValuation::MIN.with_aces(1),
        HandValuation::MAX.with_aces(1),
    );
    for strain in [Some(Suit::Spades), None] {
        assert!(fewest_quick_losers(&mine, &min, &max, strain) >= Some(1));
    }
}

#[test]
fn a_splinter_is_a_quick_loser_without_the_ace() {
    // Partner has at most one club, and no honour above the jack.
    let (min, mut max) = (HandValuation::MIN, HandValuation::MAX);
    max.length[Suit::Clubs] = 1;
    max.hcp_in_suit[Suit::Clubs] = 1;
    let count = |mine: &str, max: &HandValuation| {
        fewest_quick_losers(&values(mine), &min, max, Some(Suit::Spades))
    };
    assert_eq!(Some(1), count("S AKQJ5 H AKQ D AK5 C 72", &max));
    // With the ace, or a void of my own, there is none.
    assert_eq!(Some(0), count("S AKQJ5 H AKQ D AK5 C A2", &max));
    assert_eq!(Some(0), count("S AKQJ52 H AKQ4 D AK5 C -", &max));
    // And none opposite a void that partner has shown.
    max.length[Suit::Clubs] = 0;
    assert_eq!(Some(0), count("S AKQJ5 H AKQ D AK5 C 72", &max));
}

#[test]
fn a_suit_where_partner_cannot_have_the_ace_is_a_quick_loser() {
    let mine = values("S AKQJ5 H AKQ D 752 C AK");
    let (min, mut max) = (HandValuation::MIN, HandValuation::MAX);
    let spades = Some(Suit::Spades);
    assert_eq!(Some(0), fewest_quick_losers(&mine, &min, &max, spades));
    max.hcp_in_suit[Suit::Diamonds] = 3;
    assert_eq!(Some(1), fewest_quick_losers(&mine, &min, &max, spades));
}

#[test]
fn no_aces_or_four_is_told_apart_by_my_own() {
    let shown = [0, 4].map(|aces| {
        (
            HandValuation::MIN.with_aces(aces),
            HandValuation::MAX.with_aces(aces),
        )
    });
    let count = |mine: &str| {
        shown
            .iter()
            .filter_map(|(min, max)| {
                fewest_quick_losers(&values(mine), min, max, Some(Suit::Spades))
            })
            .min()
    };
    // With an ace, partner has none, and three are out.
    assert_eq!(Some(3), count("S AKQJ5 H KQ4 D KQ3 C K2"));
    // With none, partner has them all.
    assert_eq!(Some(0), count("S KQJ95 H KQ4 D KQ3 C K2"));
}

#[test]
fn bounds_that_no_hand_fits_are_none() {
    // Partner cannot have all four aces when I have one.
    let mine = values("S AKQJ5 H KQ4 D K53 C 72");
    let all = (
        HandValuation::MIN.with_aces(4),
        HandValuation::MAX.with_aces(4),
    );
    assert_eq!(
        None,
        fewest_quick_losers(&mine, &all.0, &all.1, Some(Suit::Spades))
    );
}

/// Over random deals: a hand shown card for card counts as it does when it is
/// seen, and showing less of it, but for its voids, never counts more.
#[test]
fn what_partner_shows_never_counts_more_than_partners_hand() {
    use rand::{seq::SliceRandom, Rng, SeedableRng};
    let mut rng = rand::rngs::StdRng::seed_from_u64(84);
    let mut deck: Vec<bridge_deck::Card> = Cards::ALL.into_iter().collect();
    for _ in 0..2000 {
        deck.shuffle(&mut rng);
        let hand = |cards: &[bridge_deck::Card]| {
            cards
                .iter()
                .fold(Cards::EMPTY, |hand, &card| hand + Cards::singleton(card))
                .values()
        };
        let (mine, partner) = (hand(&deck[..13]), hand(&deck[13..26]));
        for strain in Suit::ALL.map(Some).into_iter().chain([None]) {
            let seen = quick_losers(&mine, &partner, strain);
            assert_eq!(
                Some(seen),
                fewest_quick_losers(&mine, &partner, &partner, strain)
            );
            let (mut min, mut max) = (partner, partner);
            for suit in Suit::ALL {
                if rng.gen_bool(0.5) {
                    if partner.length[suit] > 0 {
                        (min.length[suit], max.length[suit]) = (0, 13);
                    }
                    (min.hcp_in_suit[suit], max.hcp_in_suit[suit]) = (0, 10);
                    (min.ace_in_suit[suit], max.ace_in_suit[suit]) = (0, 1);
                    (min.king_in_suit[suit], max.king_in_suit[suit]) = (0, 1);
                    (min.queen_in_suit[suit], max.queen_in_suit[suit]) = (0, 1);
                    (min.first_round_control[suit], max.first_round_control[suit]) = (0, 1);
                    (
                        min.second_round_control[suit],
                        max.second_round_control[suit],
                    ) = (0, 1);
                }
            }
            if rng.gen_bool(0.5) {
                (min.aces, max.aces, min.kings, max.kings) = (0, 4, 0, 4);
                (min.keycards, max.keycards) =
                    (HandValuation::MIN.keycards, HandValuation::MAX.keycards);
            }
            assert!(fewest_quick_losers(&mine, &min, &max, strain).unwrap() <= seen);
        }
    }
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
            let Some(tricks) = record.solved(seat) else {
                continue;
            };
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
            let best = 13
                - bridge_solver::DoubleDummy::new(strain)
                    .tricks(std::array::from_fn(|n| record.hands[leader + n]));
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
        for &&&(record, seat, strain, cap, _, best) in
            wrong.iter().filter(|x| x.5 > x.3 + 1).take(4)
        {
            let hand = |n: usize| crate::ai::datagen::hand_text(record.hands[seat + n]);
            println!("  {strain:?}, count allows {cap}, takes {best}: declarer {} | dummy {} | leader {} | other {}", hand(0), hand(2), hand(1), hand(3));
        }
    }
}
