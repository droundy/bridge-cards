use super::*;
use crate::datagen::deal;
use crate::{Action, BridgeAi, PlayerName};

/// The deal of `seed`, bid by `bids` and played to the end with the lowest
/// legal card each time.
fn finished(seed: u64, bids: &[Bid]) -> GameState<()> {
    // The board of the deal, whose dealer is the deal's.
    let (hands, _) = deal(seed);
    let mut game = GameState {
        hands,
        original_hands: hands,
        ..GameState::on_board(crate::datagen::board_of_deal(seed))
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

/// Both sides read the same rows, with their scores the other way round.
#[test]
fn the_two_sides_see_opposite_results() {
    let mut comparison = Comparison::new(finished(5, &one_notrump()), Seat::South).unwrap();
    comparison.another_table();
    let scores = |comparison: &Comparison| -> Vec<i32> { comparison.rows.iter().map(|row| comparison.my_score(row)).collect() };
    let south = scores(&comparison);
    comparison.seat = Seat::West;
    assert_eq!(south, scores(&comparison).into_iter().map(|score| -score).collect::<Vec<_>>());
}

#[test]
fn a_passed_out_table_has_no_play_to_step_through() {
    let game = finished(7, &[Bid::Pass; 4]);
    let comparison = Comparison::new(game, Seat::North).unwrap();
    assert_eq!(None, comparison.rows[0].contract());
    assert!(comparison.html(Some(0), None, "").contains("Passed out"));
    assert!(!comparison.html(Some(0), None, "").contains("Step through"));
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

    let html = comparison.html(None, None, "");
    assert!(html.contains("Your table"), "{html}");
    assert!(html.contains("E–W"));
    assert!(html.contains("Step through the play"));
    // Nothing here may send an action to the server.
    assert!(!html.contains("send_message"));

    let start = comparison.html(Some(1), Some(0), "");
    assert!(start.contains("Next card"));
    for name in ["North", "South"] {
        let class = format!("class=\"hand {}", name.to_lowercase());
        assert!(start.contains(&class), "{start}");
        assert!(start.contains(&format!(">{name}</span>")), "{start}");
    }
    let end = comparison.html(Some(1), Some(1000), "");
    assert!(end.contains("show_robots(1, 51)"), "{end}");
    assert!(!end.contains("send_message"));
    // A row that is not there, as after a stale click, is the last one.
    comparison.html(Some(99), Some(3), "");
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
    assert_eq!(south.html(Some(1), None, ""), again.html(Some(1), None, ""));
    for sides in [[Seat::North, Seat::South], [Seat::East, Seat::West]] {
        let mut names: Vec<String> = Vec::new();
        for row in &south.rows[1..] {
            let players = row.players.as_ref().unwrap();
            names.extend(sides.map(|seat| format!("{:?}", players[seat])));
        }
        names.sort();
        names.dedup();
        assert_eq!(2 * people::TABLES, names.len());
    }
    // The running score counts the hand once, and says nothing of one hand
    // alone.  A second hand makes two.
    let one = south.scored("");
    assert_eq!(one, south.scored(&one));
    assert!(!south.html(None, None, &one).contains("Over"));
    let mut next = Comparison::new(finished(5, &one_notrump()), Seat::South).unwrap();
    assert_eq!(one, next.scored(&one), "a hand is scored once its tables have played");
    while next.another_table() {}
    let two = next.scored(&one);
    assert!(next.html(None, None, &two).contains("Over 2 hands here"));
}

#[test]
fn the_running_score_adds_up_the_hands_once_each() {
    use running::Running;
    assert_eq!(Running::of(""), Running::default());
    assert_eq!(Running::of("not a blob"), Running::default());
    let mut running = Running::default();
    // 7 of 12 matchpoints and 1 IMP lost, then 12 of 12 and 6 IMPs won.
    running.add(1, &people::Standing::of(140, &[-50, 110, 120, 140, 330, 430]).unwrap());
    assert_eq!(running.text(), None, "one hand's standing says it all");
    running.add(2, &people::Standing::of(420, &[170; 6]).unwrap());
    running.add(2, &people::Standing::of(420, &[170; 6]).unwrap());
    assert_eq!(Running::of(&serde_json::to_string(&running).unwrap()), running);
    assert_eq!(
        running.text().as_deref(),
        Some("Over 2 hands here, you score 79% of the matchpoints against the other tables, and win 5 IMPs against their averages.")
    );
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

#[test]
fn the_standing_counts_matchpoints_and_imps_against_the_average() {
    let standing = |mine, others: &[i32]| people::Standing::of(mine, others).map(|standing| standing.text());
    assert_eq!(standing(420, &[]), None);
    // Beat one of one: all the matchpoints, and 420 more than 170 is 6 IMPs.
    assert_eq!(
        standing(420, &[170]).as_deref(),
        Some("You beat 1 of 1 other table, for 100% of the matchpoints, and win 6 IMPs against their average.")
    );
    // A tie is one matchpoint of two, and level with the average.
    assert_eq!(
        standing(420, &[420]).as_deref(),
        Some("You beat 0 and tied 1 of 1 other table, for 50% of the matchpoints, and break even against their average.")
    );
    // 3 beaten and 1 tied of 6 is 7 of 12 matchpoints.  The average is
    // 180, so 140 is 40 below it, which is 1 IMP.
    assert_eq!(
        standing(140, &[-50, 110, 120, 140, 330, 430]).as_deref(),
        Some("You beat 3 and tied 1 of 6 other tables, for 58% of the matchpoints, and lose 1 IMP against their average.")
    );
}

#[test]
fn a_cast_seats_four_different_personas_the_same_each_time() {
    let cast = Persona::cast(7);
    assert_eq!(Seat::ALL.map(|seat| cast[seat].name()), Seat::ALL.map(|seat| Persona::cast(7)[seat].name()));
    let mut names: Vec<&str> = Seat::ALL.map(|seat| cast[seat].name()).to_vec();
    names.sort();
    names.dedup();
    assert_eq!(4, names.len());
    // Percy, the robot itself, sits at some tables too.
    assert!((0..100).any(|seed| Seat::ALL.iter().any(|&seat| Persona::cast(seed)[seat].name() == "Perfect Percy")));
}

/// Each chosen persona sits where it was chosen, the others where the cast
/// has them, and a seat whose persona was chosen for another gets someone
/// else, so that the four are still different.
#[test]
fn chosen_personas_sit_where_they_were_chosen() {
    let cast = Persona::cast(7);
    let mut chosen = Seated::<Option<&'static Persona>>::default();
    // West is chosen to be North's persona, and South someone not at the table.
    let outsider = Persona::everyone().find(|&p| Seat::ALL.iter().all(|&seat| !std::ptr::eq(cast[seat], p))).unwrap();
    chosen[Seat::West] = Some(cast[Seat::North]);
    chosen[Seat::South] = Some(outsider);
    let seated = Persona::cast_choosing(7, chosen);
    assert_eq!(seated[Seat::West].name(), cast[Seat::North].name());
    assert_eq!(seated[Seat::South].name(), outsider.name());
    assert_eq!(seated[Seat::East].name(), cast[Seat::East].name());
    let mut names: Vec<&str> = Seat::ALL.map(|seat| seated[seat].name()).to_vec();
    names.sort();
    names.dedup();
    assert_eq!(4, names.len(), "{names:?}");
    // With nothing chosen, it is the cast.
    let unchosen = Persona::cast_choosing(7, Seated::default());
    assert_eq!(Seat::ALL.map(|seat| unchosen[seat].name()), Seat::ALL.map(|seat| cast[seat].name()));
}

#[test]
fn a_persona_is_found_by_its_whole_name_or_its_first() {
    assert_eq!("Daring Dana", Persona::named("dana").unwrap().name());
    assert_eq!("Daring Dana", Persona::named("Daring Dana").unwrap().name());
    assert_eq!("Dana", Persona::named("Daring Dana").unwrap().first_name());
    assert_eq!("Suit-shy Sid", Persona::named("sid").unwrap().name());
    assert!(Persona::named("Bob").is_err());
}

/// A robot seat bids as the persona it is named for: Percy as the plain
/// robot, and Reckless Rex, who counts his hand for more, opens a hand that
/// the plain robot passes.
#[test]
fn a_robot_seat_plays_as_its_persona() {
    let mut game = GameState::<()>::on_board(1);
    game.set_system(BiddingSystem::Sayc);
    game.dealer = Seat::South;
    game.hands[Seat::South] = "S KQ32 H K32 D QJ2 C 432".parse().unwrap();
    let plain = BridgeAi::with_system(game.system).play(&game);
    game.names[Seat::South] = PlayerName::Robot("Perfect Percy".to_string());
    assert_eq!(plain, Persona::robot_to_act(&game).play(&game));
    game.names[Seat::South] = PlayerName::Robot("Reckless Rex".to_string());
    let rex = Persona::robot_to_act(&game).play(&game);
    assert_eq!(Action::Bid(Seat::South, Bid::Pass), plain);
    assert_ne!(plain, rex, "Rex opens");
}

