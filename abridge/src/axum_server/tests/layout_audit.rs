//! The layout audit: tables in a range of states, served for a browser to
//! sweep over window sizes with `layout-audit.html`, which looks for
//! overlapping words and pictures, pages and boxes that scroll, and content
//! that is cut off, and posts back a report.
//!
//! ```bash
//! cargo test -p abridge layout_audit -- --ignored --nocapture
//! ```
//!
//! then open <http://localhost:8099/layout-audit> in a browser (the port is
//! `LAYOUT_AUDIT_PORT`).  The report is written to
//! `target/layout-audit/report.md`, and the page shows it with a button to
//! look at each finding; the server runs until it is stopped.

use super::*;
use axum::routing::{get as route_get, post};
use bridge_game::{Persona, PlayerName, Seated};

/// A table to sweep: its name, what it shows, the seat it is seen from
/// (always South, the player), and its game.
struct Fixture {
    name: &'static str,
    about: &'static str,
    game: GameState<WsSender>,
}

/// A deal with every suit split across the hands.
const DEAL: [&str; 4] = [
    // South, West, North, East.
    "S9876HJ432DQ8CAKJ",
    "ST32HT9D7643CT754",
    "SAK5HKQ76DA92C863",
    "SQJ4HA85DKJT5CQ92",
];

/// An opponent's dummy, East, with a void and a long suit, so that its
/// suits wrap into several columns on a phone held upright.
const VOIDS: [&str; 4] = [
    "SQT3HAQ9752D9CK94",
    "SAKJ975HKDQJCAQT8",
    "HJT8643DT854C762",
    "S8642DAK7632CJ53",
];

/// A deal with a ten-card suit in South's hand and in North's, for the
/// longest rows of cards.
const LONG_SUITS: [&str; 4] = [
    "SAKQJT98765H2D2C2",
    "D87654CJT987654",
    "S4HAKQJT98765D3C3",
    "S32H43DAKQJT9CAKQ",
];

fn deal(hands: [&str; 4]) -> Seated<Cards> {
    let cards = hands.map(|hand| hand.parse::<Cards>().unwrap());
    assert_eq!(cards.iter().fold(Cards::EMPTY, |all, &hand| all + hand), Cards::ALL);
    cards.into()
}

/// The calls of `auction`, written as in `bids_string` (`1S P 2H X`).
fn calls(auction: &str) -> Vec<Bid> {
    auction
        .split_whitespace()
        .map(|call| match call {
            "P" => Bid::Pass,
            "X" => Bid::Double,
            "XX" => Bid::Redouble,
            _ => {
                let level = call[..1].parse().unwrap();
                match &call[1..] {
                    "N" => Bid::NT(level),
                    "C" => Bid::Suit(level, Suit::Clubs),
                    "D" => Bid::Suit(level, Suit::Diamonds),
                    "H" => Bid::Suit(level, Suit::Hearts),
                    "S" => Bid::Suit(level, Suit::Spades),
                    _ => panic!("no call {call}"),
                }
            }
        })
        .collect()
}

/// A game on board 3, where South deals, with these hands, calls (each one
/// checked as the server would) and then `cards` played, each the lowest
/// legal card.
fn game(hands: [&str; 4], auction: &str, cards: usize) -> GameState<WsSender> {
    let mut g = GameState::on_board(3);
    g.hands = deal(hands);
    g.original_hands = g.hands;
    for call in calls(auction) {
        let seat = g.bidder().unwrap();
        assert!(g.bid_is_legal(seat, call), "{seat:?} may not call {call:?} in {auction}");
        g.bids.push(call);
        if g.bids.len() > 3 && g.bids[g.bids.len() - 3..] == [Bid::Pass, Bid::Pass, Bid::Pass] {
            g.start_play();
        }
    }
    for _ in 0..cards {
        let seat = g.hand_playing().unwrap();
        let hand = g.hands[seat];
        let led = g.played.first().filter(|_| g.played.len() < 4).map(|card| card.suit());
        let following = led.map(|suit| hand.in_suit(suit)).filter(|cards| !cards.is_empty());
        g.play(following.unwrap_or(hand).next().unwrap());
    }
    g
}

/// Seats the other three: partner (North), then the left and right
/// opponents (West, East), as robots by the names of personas, people, or
/// nobody.
fn seat(mut g: GameState<WsSender>, others: [PlayerName; 3]) -> GameState<WsSender> {
    let [north, west, east] = others;
    g.names[Seat::North] = north;
    g.names[Seat::West] = west;
    g.names[Seat::East] = east;
    g
}

fn robot(n: usize) -> PlayerName {
    PlayerName::Robot(Persona::everyone().nth(n).unwrap().name().to_string())
}

fn person(name: &str) -> PlayerName {
    PlayerName::Human(name.to_string())
}

/// Three robots.
fn robots() -> [PlayerName; 3] {
    [robot(0), robot(1), robot(2)]
}

/// Three people with long names, one of them a single long word.
fn long_names() -> [PlayerName; 3] {
    [person("Bartholomew Featherstone"), person("Wolfeschlegelsteinhausen"), person("Mary Elizabeth Ann Smith")]
}

fn fixtures() -> Vec<Fixture> {
    let fixture = |name, about, game| Fixture { name, about, game };
    let mut claimed = seat(game(DEAL, "P P P 1S P 2S P 4S P P P", 13), robots());
    claimed.claimed = true;
    vec![
        fixture("first-call", "South's first call, the others robots", seat(game(DEAL, "", 0), robots())),
        fixture("empty-seats", "South's first call, nobody else at the table", game(DEAL, "", 0)),
        fixture(
            "long-auction",
            "A long auction to the five level, South to call, long names",
            seat(game(DEAL, "1S 2H 2S 3H 3S 4H 4S 5H", 0), long_names()),
        ),
        fixture(
            "partner-to-call",
            "North to call, South waiting",
            seat(game(DEAL, "1S P", 0), robots()),
        ),
        fixture(
            "opening-lead",
            "South to lead against 3NT, the dummy not yet down",
            seat(game(DEAL, "P P P 1N P 3N P P P", 0), robots()),
        ),
        fixture(
            "declarer",
            "South declares 4S, five tricks played and two cards of the sixth",
            seat(game(DEAL, "1S P 3S P 4S P P P", 22), robots()),
        ),
        fixture(
            "dummy",
            "South is the dummy in 4H, two tricks and a card played",
            seat(game(DEAL, "P P 1H P 2H P 4H P P P", 9), long_names()),
        ),
        fixture(
            "defending-dummy-left",
            "South defends 4S with the dummy on the left, three tricks and a card played",
            seat(game(DEAL, "P P P 1S P 2S P 4S P P P", 13), robots()),
        ),
        fixture(
            "defending-dummy-right",
            "South defends 4H with the dummy on the right, a trick and two cards played",
            seat(game(DEAL, "P 1H P 3H P 4H P P P", 6), robots()),
        ),
        fixture(
            "dummy-voids",
            "South defends 6S with the dummy on the right, which is void in hearts, the lead made",
            seat(game(VOIDS, "P 1S P 3S P 4N P 5H P 6S P P P", 1), robots()),
        ),
        fixture(
            "claimed",
            "East has claimed in 4S, so South sees every hand",
            claimed,
        ),
        fixture(
            "long-suits",
            "South declares 7S with ten spades opposite ten hearts, the lead made",
            seat(game(LONG_SUITS, "1S P 2H P 7S P P P", 1), robots()),
        ),
        fixture(
            "finished",
            "The hand is over: the result, the next hand and the other tables",
            seat(game(DEAL, "1S P 3S P 4S P P P", 52), robots()),
        ),
        fixture(
            "passed-out",
            "Everyone passed",
            seat(game(DEAL, "P P P P", 0), robots()),
        ),
    ]
}

#[tokio::test(flavor = "multi_thread")]
#[ignore = "serves the layout audit to a browser until it is stopped"]
async fn layout_audit() {
    let (table_updates, _) = tokio::sync::broadcast::channel(1);
    let app = AppState {
        tables: TableMap::default(),
        table_updates,
        relay: None,
    };
    let fixtures = fixtures();
    let list = serde_json::Value::Array(
        fixtures
            .iter()
            .map(|f| serde_json::json!({ "name": f.name, "about": f.about, "url": format!("/audit-{}/south", f.name) }))
            .collect(),
    )
    .to_string();
    for f in fixtures {
        *app.tables.entry(format!("audit-{}", f.name)).try_write().unwrap() = f.game;
    }
    let out = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../target/layout-audit");
    std::fs::create_dir_all(&out).unwrap();
    let harness = axum::Router::new()
        .route(
            "/layout-audit",
            // Read on each request, so that a change to it needs no rebuild.
            route_get(|| async {
                let file = concat!(env!("CARGO_MANIFEST_DIR"), "/src/axum_server/tests/layout-audit.html");
                axum::response::Html(std::fs::read_to_string(file).unwrap())
            }),
        )
        .route("/layout-audit/fixtures.json", route_get(move || std::future::ready(list.clone())))
        .route(
            "/layout-audit/report",
            post(move |report: String| {
                let file = out.join("report.md");
                std::fs::write(&file, &report).unwrap();
                println!("{report}\nThe report is in {}", file.display());
                std::future::ready(())
            }),
        );
    let port = std::env::var("LAYOUT_AUDIT_PORT").unwrap_or_else(|_| "8099".to_string());
    let listener = tokio::net::TcpListener::bind(format!("127.0.0.1:{port}")).await.unwrap();
    println!("Open http://localhost:{port}/layout-audit in a browser");
    axum::serve(listener, harness.merge(router(app))).await.unwrap();
}
