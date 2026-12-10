use super::*;
use crate::datagen::deal;

/// The deal of `seed`, bid by `bids` and played to the end with the lowest
/// legal card each time.
fn finished(seed: u64, bids: &[Bid]) -> GameState<()> {
    let (hands, dealer) = deal(seed);
    let mut game = GameState {
        dealer,
        hands,
        original_hands: hands,
        ..GameState::new()
    };
    game = deal_of(&game, game.system, bids);
    while !game.hand_done {
        let card = game.could_be_played().next().unwrap();
        game.play(card);
    }
    game
}

fn one_notrump() -> [Bid; 4] {
    [Bid::NT(1), Bid::Pass, Bid::Pass, Bid::Pass]
}

#[test]
fn redoubled_scores() {
    assert_eq!(230, redoubled_score(1, Some(Suit::Clubs), 7));
    assert_eq!(560, redoubled_score(1, None, 7));
    assert_eq!(760, redoubled_score(1, None, 8));
    assert_eq!(-200, redoubled_score(1, None, 6));
    assert_eq!(-600, redoubled_score(1, None, 5));
    assert_eq!(1380, redoubled_score(6, Some(Suit::Clubs), 12));
}

#[test]
fn an_unfinished_hand_has_nothing_to_compare() {
    assert!(Comparison::new(GameState::new(), Seat::South).is_none());
}

#[test]
fn the_table_comes_first_and_every_system_once() {
    for seed in 0..10 {
        let game = finished(seed, &one_notrump());
        let comparison = Comparison::new(game, Seat::South).unwrap();
        assert_eq!(Who::Table, comparison.rows[0].who);
        assert_eq!(52, comparison.rows[0].plays.len());
        assert_eq!(Who::TableAuction, comparison.rows.last().unwrap().who);
        let mut systems: Vec<BiddingSystem> = comparison
            .rows
            .iter()
            .filter_map(|row| match &row.who {
                Who::Robots(systems) => Some(systems.clone()),
                _ => None,
            })
            .flatten()
            .collect();
        systems.sort_by_key(|s| s.slug());
        let mut all = BiddingSystem::ALL.to_vec();
        all.sort_by_key(|s| s.slug());
        assert_eq!(all, systems, "seed {seed}");
        // The table's own system leads the first row of robots.
        match &comparison.rows[1].who {
            Who::Robots(systems) => assert_eq!(BiddingSystem::default(), systems[0]),
            who => panic!("{who:?}"),
        }
    }
}

#[test]
fn the_table_row_is_what_the_table_did() {
    let game = finished(3, &one_notrump());
    let (declarer, ns, ew) = (
        game.find_declarer().unwrap(),
        game.ns_tricks,
        game.ew_tricks,
    );
    let comparison = Comparison::new(game, Seat::South).unwrap();
    let contract = comparison.contract(&comparison.rows[0]).unwrap();
    assert_eq!(Bid::NT(1), contract.bid);
    assert_eq!(declarer, contract.declarer);
    assert_eq!(None, contract.doubling);
    assert_eq!(
        if is_north_south(declarer) { ns } else { ew },
        contract.tricks
    );
}

#[test]
fn the_two_sides_see_opposite_results() {
    let game = finished(5, &one_notrump());
    let south = Comparison::new(game.without_connections(), Seat::South).unwrap();
    let west = Comparison::new(game, Seat::West).unwrap();
    for (a, b) in south.rows.iter().zip(&west.rows) {
        assert_eq!(south.my_score(a), -west.my_score(b));
        assert_eq!(south.my_imps(a), -west.my_imps(b));
    }
}

#[test]
fn a_passed_out_table_has_no_auction_to_play() {
    let game = finished(7, &[Bid::Pass; 4]);
    let comparison = Comparison::new(game, Seat::North).unwrap();
    assert!(comparison
        .rows
        .iter()
        .all(|row| row.who != Who::TableAuction));
    assert_eq!(None, comparison.contract(&comparison.rows[0]));
    assert!(comparison.html(Some(0), None).contains("Passed out"));
    assert!(!comparison.html(Some(0), None).contains("Step through"));
}

#[test]
fn a_doubled_contract_says_so() {
    let bids = [
        Bid::NT(1),
        Bid::Double,
        Bid::Redouble,
        Bid::Pass,
        Bid::Pass,
        Bid::Pass,
    ];
    let comparison = Comparison::new(finished(2, &bids), Seat::South).unwrap();
    let contract = comparison.contract(&comparison.rows[0]).unwrap();
    assert_eq!(Some(Bid::Redouble), contract.doubling);
}

/// What the player's page does: it sends the JSON the server made, and steps
/// through a row.
#[test]
fn it_reads_the_pages_json_and_steps_through_the_play() {
    let game = finished(14, &one_notrump());
    let json = serde_json::to_string(&game).unwrap();
    let seat = serde_json::to_string(&Seat::East).unwrap();
    let comparison = Comparison::of(&json, &seat).unwrap();

    let html = comparison.html(None, None);
    assert!(html.contains("Your table"), "{html}");
    assert!(html.contains("Robots play your auction"));
    assert!(html.contains("E–W"));
    assert!(html.contains("Step through the play"));
    // Nothing here may send an action to the server.
    assert!(!html.contains("send_message"));

    let start = comparison.html(Some(1), Some(0));
    assert!(start.contains("Next card"));
    let end = comparison.html(Some(1), Some(1000));
    assert!(end.contains("show_robots(1, 51)"), "{end}");
    assert!(!end.contains("send_message"));
    // A row that is not there, as after a stale click, is the last one.
    comparison.html(Some(99), Some(3));
}

/// Everyone at the table is shown the same results.
#[test]
fn the_robots_always_do_the_same() {
    let game = finished(36, &one_notrump());
    let first = Comparison::new(game.without_connections(), Seat::South).unwrap();
    let again = Comparison::new(game, Seat::South).unwrap();
    assert_eq!(first.html(None, None), again.html(None, None));
}
