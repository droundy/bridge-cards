use crate::Tables;
use super::*;
use crate::ai::datagen::parse_call;
use crate::BiddingSystem;
use rand::rngs::StdRng;
use rand::SeedableRng;

#[test]
fn scores_are_the_duplicate_scores() {
    let spades = Some(Suit::Spades);
    assert_eq!(420, score(false, 4, spades, false, 10));
    assert_eq!(450, score(false, 4, spades, false, 11));
    assert_eq!(400, score(false, 3, None, false, 9));
    assert_eq!(110, score(false, 2, spades, false, 8));
    assert_eq!(470, score(false, 2, spades, true, 8));
    assert_eq!(400, score(false, 5, Some(Suit::Clubs), false, 11));
    assert_eq!(980, score(false, 6, spades, false, 12));
    assert_eq!(-50, score(false, 4, spades, false, 9));
    assert_eq!(-500, score(false, 5, Some(Suit::Diamonds), true, 8));
    assert_eq!(-800, score(false, 5, Some(Suit::Diamonds), true, 7));
    assert_eq!([0, 1, 2, 12, -9], [imps(10), imps(20), imps(60), imps(620), imps(-420)]);
}

#[test]
fn vulnerable_scores_are_the_duplicate_scores() {
    let (spades, clubs, diamonds) = (Some(Suit::Spades), Some(Suit::Clubs), Some(Suit::Diamonds));
    // Games and part scores.
    assert_eq!(620, score(true, 4, spades, false, 10));
    assert_eq!(650, score(true, 4, spades, false, 11));
    assert_eq!(600, score(true, 3, None, false, 9));
    assert_eq!(630, score(true, 3, None, false, 10));
    assert_eq!(600, score(true, 5, clubs, false, 11));
    assert_eq!(110, score(true, 2, spades, false, 8));
    assert_eq!(670, score(true, 2, spades, true, 8));
    // Slams.
    assert_eq!(1430, score(true, 6, spades, false, 12));
    assert_eq!(1440, score(true, 6, None, false, 12));
    assert_eq!(2210, score(true, 7, spades, false, 13));
    assert_eq!(2220, score(true, 7, None, false, 13));
    // Undertricks, undoubled: 100 each.
    assert_eq!(-100, score(true, 4, spades, false, 9));
    assert_eq!(-300, score(true, 4, spades, false, 7));
    // Doubled: 200, then 300 each.
    assert_eq!([-200, -500, -800, -1100], [9, 8, 7, 6].map(|tricks| score(true, 4, spades, true, tricks)));
    assert_eq!(-1400, score(true, 4, spades, true, 5));
    assert_eq!(-2600, score(true, 5, diamonds, true, 2));
    // Redoubled: twice the doubled.
    assert_eq!([-400, -1000, -1600], [9, 8, 7].map(|tricks| score_times(true, 4, spades, 4, tricks)));
    // Doubled and made: the game bonus, 200 an overtrick, and 50 for the insult.
    assert_eq!(670 + 200, score(true, 2, spades, true, 9));
    // Not vulnerable, doubled: 100, 300, 500, 800.
    assert_eq!([-100, -300, -500, -800], [9, 8, 7, 6].map(|tricks| score(false, 4, spades, true, tricks)));
    // A part score made undoubled is the same either way.
    for tricks in 7..=10 {
        assert_eq!(score(false, 1, spades, false, tricks), score(true, 1, spades, false, tricks));
    }
}

/// A seat's knowledge, by the hand and the calls before.
fn knowledge(hand: &str, history: &str, seat: Seat) -> Knowledge {
    let bids: Vec<Bid> = history.split_whitespace().map(|c| parse_call(c).unwrap()).collect();
    Knowledge::new(&BiddingSystem::Sayc.convention(), Seat::South, &bids, seat, hand.parse().unwrap())
}

#[test]
fn knowledge_comes_from_the_calls_before() {
    // North hears South open 1N and East pass.
    let north = knowledge("S KQ852 H 93 D K74 C 852", "1N P", Seat::North);
    assert!(north.partner.0.hcp >= 15 && north.partner.1.hcp <= 17, "{:?}", north.partner);
    // Nothing is known before any call.
    let first = knowledge("S KQ852 H 93 D K74 C 852", "", Seat::South);
    assert_eq!((0, 37), (first.partner.0.hcp, first.partner.1.hcp));
}

#[test]
fn points_are_shown_in_their_own_count() {
    // SAYC shows an opening of one of a suit in points with long cards, and
    // a raise in points with short cards; each bound stays in its own count,
    // so that hands dealt to fit them are counted as the calls showed.
    let north = knowledge("S KQ852 H 93 D K74 C 852", "1H P", Seat::North);
    assert_eq!((0, 37), (north.partner.0.hcp, north.partner.1.hcp));
    assert_eq!(13, north.partner.0.lhcp);
    let south = knowledge("S A852 H AKJ93 D K4 C 85", "1H P 2H P", Seat::South);
    let hearts = bridge_deck::Suit::Hearts;
    assert_eq!((6, 10), (south.partner.0.shcp_in[hearts], south.partner.1.shcp_in[hearts]));
    let east = knowledge("S A852 H AKJ93 D K4 C 85", "1N", Seat::East);
    assert_eq!((15, 17), (east.left.0.hcp, east.left.1.hcp));
}

#[test]
fn dealt_hands_fit_the_calls_and_come_again_from_a_seed() {
    // North hears South open 1N and East pass.
    let north = knowledge("S KQ852 H 93 D K74 C 852", "1N P", Seat::North);
    let deals = north.deals(&mut StdRng::seed_from_u64(3), 50);
    assert_eq!(50, deals.len());
    for deal in &deals {
        assert_eq!(north.hand, deal[0]);
        assert_eq!(Cards::ALL, deal.iter().fold(Cards::EMPTY, |all, &hand| all + hand));
        assert!(deal.iter().all(|hand| hand.len() == 13));
        let shown = [north.left, north.partner, north.right];
        assert!(shown.iter().zip(&deal[1..]).all(|((least, most), hand)| !least.exceeds(hand.values()) && !hand.values().exceeds(*most)));
        assert!((15..=17).contains(&deal[2].values().hcp), "partner opened 1N: {}", deal[2]);
    }
    assert_eq!(deals, north.deals(&mut StdRng::seed_from_u64(3), 50));
}

#[test]
fn redoubled_scores() {
    let redoubled = |level, strain, tricks| score_times(false, level, strain, 4, tricks);
    assert_eq!(230, redoubled(1, Some(Suit::Clubs), 7));
    assert_eq!(560, redoubled(1, None, 7));
    assert_eq!(760, redoubled(1, None, 8));
    assert_eq!(-200, redoubled(1, None, 6));
    assert_eq!(-600, redoubled(1, None, 5));
    assert_eq!(1380, redoubled(6, Some(Suit::Clubs), 12));
}
