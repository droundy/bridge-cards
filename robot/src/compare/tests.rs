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
fn an_unfinished_hand_has_nothing_to_compare() {
    assert!(Comparison::new(GameState::new(), Seat::South).is_none());
}

#[test]
fn the_table_comes_first_and_every_system_once() {
    for seed in 0..10 {
        let game = finished(seed, &one_notrump());
        let comparison = Comparison::new(game, Seat::South).unwrap();
        assert_eq!(Who::Table, comparison.rows[0].who);
        assert_eq!(52, comparison.rows[0].plays().len());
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
    let declarer = game.find_declarer().unwrap();
    let tricks = game.declarer_tricks().unwrap();
    let comparison = Comparison::new(game, Seat::South).unwrap();
    let contract = comparison.rows[0].contract().unwrap();
    assert_eq!(Bid::NT(1), contract.bid);
    assert_eq!(declarer, contract.declarer);
    assert_eq!(None, contract.doubling);
    assert_eq!(tricks, contract.tricks);
}

/// Both sides read the same rows, with their scores and IMPs the other way
/// round.  The rows are made once and the seat changed, because without the
/// play model (which is not kept in git, so a fresh checkout builds without
/// it) the robots play by sampling and two comparisons of one game may
/// differ.
#[test]
fn the_two_sides_see_opposite_results() {
    let game = finished(5, &one_notrump());
    let south = Comparison::new(game, Seat::South).unwrap();
    let west = Comparison {
        seat: Seat::West,
        rows: south
            .rows
            .iter()
            .map(|row| Row {
                who: row.who.clone(),
                end: row.end.without_connections(),
            })
            .collect(),
    };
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
    assert_eq!(None, comparison.rows[0].contract());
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
    let contract = comparison.rows[0].contract().unwrap();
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
    for name in ["North", "South"] {
        let class = format!("class=\"hand {}", name.to_lowercase());
        assert!(start.contains(&class), "{start}");
        assert!(start.contains(&format!(">{name}</span>")), "{start}");
    }
    let end = comparison.html(Some(1), Some(1000));
    assert!(end.contains("show_robots(1, 51)"), "{end}");
    assert!(!end.contains("send_message"));
    // A row that is not there, as after a stale click, is the last one.
    comparison.html(Some(99), Some(3));
}

/// Everyone at the table is shown the same results.  Without the play model
/// the robots search random deals, so this holds only with it.
#[test]
fn the_robots_always_do_the_same() {
    if crate::ai::fitted_play::model().is_none() {
        return;
    }
    let game = finished(36, &one_notrump());
    let first = Comparison::new(game.without_connections(), Seat::South).unwrap();
    let again = Comparison::new(game, Seat::South).unwrap();
    assert_eq!(first.html(None, None), again.html(None, None));
}

/// The tables of people come one at a time after the other rows, the same
/// for everyone, and everybody sits once each way.
#[test]
fn tables_of_people_come_one_at_a_time() {
    if crate::ai::fitted_play::model().is_none() {
        return;
    }
    let game = finished(4, &one_notrump());
    let mut south = Comparison::new(game.without_connections(), Seat::South).unwrap();
    let mut again = Comparison::new(game, Seat::South).unwrap();
    let others = south.rows.len();
    while south.another_table() {
        assert!(again.another_table());
    }
    assert_eq!(others + people::TABLES, south.rows.len());
    assert_eq!(south.html(Some(others), None), again.html(Some(others), None));
    for sides in [[Seat::North, Seat::South], [Seat::East, Seat::West]] {
        let mut names: Vec<String> = Vec::new();
        for row in &south.rows[others..] {
            let Who::People(players) = &row.who else { panic!("{:?}", row.who) };
            names.extend(sides.map(|seat| format!("{:?}", players[seat])));
        }
        names.sort();
        names.dedup();
        assert_eq!(2 * people::TABLES, names.len());
    }
}

#[test]
fn a_vulnerable_declarer_scores_the_vulnerable_amounts() {
    let made = |vulnerable| Contract {
        bid: Bid::Suit(4, bridge_deck::Suit::Spades),
        doubling: None,
        declarer: Seat::South,
        tricks: 10,
        vulnerable,
    };
    assert_eq!(420, made(false).score_for(Seat::North));
    assert_eq!(620, made(true).score_for(Seat::North));
    assert_eq!(-620, made(true).score_for(Seat::East));
    let doubled_down_two = Contract {
        doubling: Some(Bid::Double),
        tricks: 8,
        ..made(true)
    };
    assert_eq!(-500, doubled_down_two.score_for(Seat::South));
    assert_eq!(500, doubled_down_two.score_for(Seat::West));
    let redoubled_down_two = Contract {
        doubling: Some(Bid::Redouble),
        ..doubled_down_two
    };
    assert_eq!(-1000, redoubled_down_two.score_for(Seat::South));
}

#[test]
fn every_row_is_scored_by_the_boards_vulnerability() {
    for board in [1, 2, 3, 4] {
        let mut game = finished(5, &one_notrump());
        game.board = board;
        let vulnerability = game.vulnerability();
        let comparison = Comparison::new(game, Seat::South).unwrap();
        for row in &comparison.rows {
            if let Some(contract) = row.contract() {
                assert_eq!(vulnerability.is_vulnerable(contract.declarer), contract.vulnerable, "board {board}");
            }
        }
    }
}
