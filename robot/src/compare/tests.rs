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
/// round.
#[test]
fn the_two_sides_see_opposite_results() {
    let mut comparison = Comparison::new(finished(5, &one_notrump()), Seat::South).unwrap();
    comparison.another_table();
    let results = |comparison: &Comparison| -> Vec<(i32, i32)> { comparison.rows.iter().map(|row| (comparison.my_score(row), comparison.my_imps(row))).collect() };
    let south = results(&comparison);
    comparison.seat = Seat::West;
    assert_eq!(south, results(&comparison).into_iter().map(|(score, imps)| (-score, -imps)).collect::<Vec<_>>());
}

#[test]
fn a_passed_out_table_has_no_play_to_step_through() {
    let game = finished(7, &[Bid::Pass; 4]);
    let comparison = Comparison::new(game, Seat::North).unwrap();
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
    let mut comparison = Comparison::of(&json, &seat).unwrap();
    comparison.another_table();

    let html = comparison.html(None, None);
    assert!(html.contains("Your table"), "{html}");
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

/// The tables of people come one at a time, the same for everyone, and
/// everybody sits once each way.
/// Without the play model the robots search random deals, so this holds only
/// with it.
#[test]
fn tables_of_people_come_one_at_a_time() {
    if crate::ai::fitted_play::model().is_none() {
        return;
    }
    let game = finished(4, &one_notrump());
    let mut south = Comparison::new(game.without_connections(), Seat::South).unwrap();
    let mut again = Comparison::new(game, Seat::South).unwrap();
    while south.another_table() {
        assert!(again.another_table());
    }
    assert_eq!(1 + people::TABLES, south.rows.len());
    assert_eq!(south.html(Some(1), None), again.html(Some(1), None));
    for sides in [[Seat::North, Seat::South], [Seat::East, Seat::West]] {
        let mut names: Vec<String> = Vec::new();
        for row in &south.rows[1..] {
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
        let mut comparison = Comparison::new(game, Seat::South).unwrap();
        comparison.another_table();
        for row in &comparison.rows {
            if let Some(contract) = row.contract() {
                assert_eq!(vulnerability.is_vulnerable(contract.declarer), contract.vulnerable, "board {board}");
            }
        }
    }
}
