use super::*;
use bridge_game::PlayerName;
use crate::{clean_name, close_idle_tables, WsSender, DO_NOT_RECONNECT};
use bridge_deck::{Card, Cards, Suit};
use futures::{SinkExt, StreamExt};
use bridge_game::{Action, Bid, GameState, RobotTask};
use std::future::IntoFuture;
use std::time::{Duration, Instant};
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::sync::RwLock;
use tokio_tungstenite::tungstenite;

mod layout_audit;

/// Serves the site on a free port.
async fn serve() -> (SocketAddr, AppState) {
    let app = AppState {
        tables: TableMap::default(),
        lobby: Lobby::default(),
        relay: None,
    };
    let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
    let addr = listener.local_addr().unwrap();
    tokio::spawn(axum::serve(listener, router(app.clone())).into_future());
    (addr, app)
}

/// The game of the new table `name`, made as board 3 so that South deals,
/// whatever board a new table starts at.  A table that players have already
/// reached is not new: look it up with `app.tables.entry` instead.
fn table(app: &AppState, name: &str) -> Arc<RwLock<GameState<WsSender>>> {
    let game = app.tables.entry(name);
    *game.try_write().unwrap() = GameState::on_board(3);
    game
}

/// The head (status line and headers) and body of the response to a GET with
/// these extra header lines.
async fn get_with(addr: SocketAddr, path: &str, extra: &str) -> (String, String) {
    let mut tcp = tokio::net::TcpStream::connect(addr).await.unwrap();
    tcp.write_all(
        format!("GET {path} HTTP/1.1\r\nHost: localhost\r\n{extra}Connection: close\r\n\r\n")
            .as_bytes(),
    )
    .await
    .unwrap();
    let mut response = String::new();
    tcp.read_to_string(&mut response).await.unwrap();
    let (head, body) = response.split_once("\r\n\r\n").unwrap();
    (head.to_string(), body.to_string())
}

async fn get(addr: SocketAddr, path: &str) -> (String, String) {
    get_with(addr, path, "").await
}

/// Whether `ready` becomes true of the game within a few seconds.
async fn eventually(
    game: &RwLock<GameState<WsSender>>,
    ready: impl Fn(&GameState<WsSender>) -> bool,
) -> bool {
    for _ in 0..300 {
        if ready(&*game.read().await) {
            return true;
        }
        tokio::time::sleep(Duration::from_millis(10)).await;
    }
    false
}

fn header<'a>(head: &'a str, name: &str) -> Option<&'a str> {
    head.lines().find_map(|l| {
        let (n, v) = l.split_once(':')?;
        n.eq_ignore_ascii_case(name).then(|| v.trim())
    })
}

fn ws_url(addr: SocketAddr, path: &str) -> String {
    format!("ws://{addr}/{path}")
}

#[tokio::test]
async fn serves_the_pages() {
    let (addr, app) = serve().await;
    for path in [
        "/",
        "/index.html",
        "/anything/else/at/all",
        "/?utm_source=club",
        "/index.html?since=oops",
    ] {
        let (head, body) = tokio::time::timeout(Duration::from_secs(3), get(addr, path))
            .await
            .expect("a lobby link waited for a change");
        assert!(head.starts_with("HTTP/1.1 200"), "{path}: {head}");
        assert!(body.contains("<script>"), "{path} is not the index");
        assert!(body.contains(r#"href="/new""#));
    }
    let (head, _) = get(addr, "/").await;
    assert!(
        header(&head, "content-type").is_some_and(|t| t.starts_with("text/html")),
        "{head}"
    );
    let (head, _) = get(addr, "/style.css").await;
    assert_eq!(header(&head, "content-type"), Some("text/css"));

    // Each bidding system has a booklet, which is one HTML page.
    for system in bridge_game::BiddingSystem::ALL {
        let path = format!("/booklet/{}", system.slug());
        let (head, body) = get(addr, &path).await;
        assert!(head.starts_with("HTTP/1.1 200"), "{path}: {head}");
        assert!(
            header(&head, "content-type").is_some_and(|t| t.starts_with("text/html")),
            "{head}"
        );
        assert!(body.contains(" bidding booklet</title>"), "{path}");
        assert!(
            body.contains("<section class=\"page\" id=\"opening-bids\">"),
            "{path} has no opening bids"
        );
    }
    // In the colours the player chose, if they chose.
    let path = format!("/booklet/{}", bridge_game::BiddingSystem::ALL[0].slug());
    let (_, body) = get(addr, &path).await;
    assert!(body.contains("<html lang=\"en\">"), "{path}");
    let (_, body) = get_with(addr, &path, "Cookie: preferences=scheme=Dark\r\n").await;
    assert!(body.contains("<html lang=\"en\" data-scheme=\"dark\">"), "{path}");
    // So are the lobby and a table's page, before the table is drawn.
    for path in ["/", "/t/south"] {
        let (_, body) = get_with(addr, path, "Cookie: preferences=scheme=Dark\r\n").await;
        assert!(body.contains("<html data-scheme=\"dark\">"), "{path}: {body}");
    }
    let (head, _) = get(addr, "/booklet/no-such-system").await;
    assert!(head.starts_with("HTTP/1.1 404"), "{head}");

    let (head, body) = get(addr, "/a%20table/south").await;
    assert!(head.starts_with("HTTP/1.1 200"), "{head}");
    assert!(body.contains("/ws"), "this is not a player's page");
    assert!(app.tables.get("a table").is_none());

    // A bad seat is a 404, with a way back to the home page.
    let (head, body) = get(addr, "/a%20table/sideways").await;
    assert!(head.starts_with("HTTP/1.1 404"), "{head}");
    assert!(body.contains(r#"href="/""#), "the 404 has no link home");
    // Nor does a websocket to a bad seat get upgraded.
    for path in ["a%20table/sideways/ws", "a%20table/sideways/robot/ws"] {
        match tokio_tungstenite::connect_async(ws_url(addr, path)).await {
            Err(tungstenite::Error::Http(response)) => {
                assert_eq!(response.status(), 404, "{path}")
            }
            other => panic!("{path} should be refused, but got {other:?}"),
        }
    }
}

#[tokio::test]
async fn fetching_a_page_cannot_rename_a_connected_player() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let mut north = connect_with_cookie(addr, "t/north/ws", "name=Ada").await;
    recv(&mut north).await;
    get_with(addr, "/t/north", "Cookie: name=Bob\r\n").await;
    assert_eq!(game.read().await.names[Seat::North], PlayerName::Human("Ada".to_string()));
}

#[test]
fn names_are_trimmed_and_kept_short() {
    assert_eq!(clean_name("  Ada \n"), Some("Ada".to_string()));
    assert_eq!(clean_name("   "), None);
    assert_eq!(clean_name(""), None);
    let long = "é".repeat(100);
    assert_eq!(clean_name(&long).unwrap().chars().count(), crate::MAX_NAME);
}

#[tokio::test]
async fn a_player_changes_their_name_but_not_to_nothing() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    // The page's field takes as many characters as the server keeps.
    let (_, page) = get(addr, "/t/north").await;
    assert!(
        page.contains(&format!("maxlength=\"{}\"", crate::MAX_NAME)),
        "{page}"
    );
    let mut north = connect(addr, "t/north/ws").await;
    send(&mut north, &Action::Name("  Ada  ".to_string())).await;
    handled(&mut north).await;
    assert_eq!(
        game.read().await.names[Seat::North],
        PlayerName::Human("Ada".to_string())
    );
    // A blank name is not taken, and a long one is cut.
    send(&mut north, &Action::Name("   ".to_string())).await;
    handled(&mut north).await;
    assert_eq!(
        game.read().await.names[Seat::North],
        PlayerName::Human("Ada".to_string())
    );
    send(&mut north, &Action::Name("x".repeat(100))).await;
    handled(&mut north).await;
    assert_eq!(
        game.read().await.names[Seat::North],
        PlayerName::Human("x".repeat(crate::MAX_NAME))
    );
}

#[tokio::test]
async fn new_table_skips_open_seats_and_waits_for_a_player() {
    let (addr, app) = serve().await;
    let _north = connect(addr, "t/north/ws").await;
    let (head, _) = get(addr, "/new").await;
    assert!(head.starts_with("HTTP/1.1 307"), "{head}");
    let location = header(&head, "location").unwrap();
    let (name, seat) = location.strip_prefix('/').unwrap().split_once('/').unwrap();
    assert!(!name.is_empty() && name != "t");
    assert!(parse_seat(seat).is_ok());
    let (head, _) = get(addr, location).await;
    assert!(head.starts_with("HTTP/1.1 200"), "{head}");
    assert_eq!(app.tables.0.len(), 1);
    let _player = connect(addr, &format!("{name}/{seat}/ws")).await;
    assert_eq!(app.tables.0.len(), 2);
}

#[tokio::test]
async fn random_seats_redirect_to_a_free_seat() {
    let (addr, app) = serve().await;
    // A table with a funny name, which has to survive the round trip.
    let (head, _) = get(addr, "/caf%C3%A9%20%2B%20x/random").await;
    assert!(head.starts_with("HTTP/1.1 307"), "{head}");
    let location = header(&head, "location").unwrap();
    assert!(
        location.starts_with("/caf%C3%A9%20%2B%20x/"),
        "bad redirect {location}"
    );
    let (head, _) = get(addr, location).await;
    assert!(head.starts_with("HTTP/1.1 200"), "{head}");

    assert!(app.tables.0.is_empty(), "a link created a table");

    // Once someone actually sits down, /random finds the table.
    let path = format!("{}/ws", location.trim_start_matches('/'));
    let _player = connect(addr, &path).await;
    let (head, _) = get(addr, "/random").await;
    assert_ne!(header(&head, "location"), Some(location));
    assert!(head.starts_with("HTTP/1.1 307"), "{head}");
    assert!(header(&head, "location")
        .unwrap()
        .starts_with("/caf%C3%A9%20%2B%20x/"));
}

/// An attribute's value as a browser reads it, with the escapes that
/// `display-as` writes undone.
fn unescape(value: &str) -> String {
    [
        ("&#x2f;", "/"),
        ("&#x27;", "'"),
        ("&quot;", "\""),
        ("&lt;", "<"),
        ("&gt;", ">"),
        ("&amp;", "&"),
    ]
    .iter()
    .fold(value.to_string(), |value, (escaped, c)| {
        value.replace(escaped, c)
    })
}

/// Every link on a page, as a browser reads it.
fn links(body: &str) -> Vec<String> {
    body.split("href=\"")
        .skip(1)
        .map(|rest| unescape(rest.split('"').next().unwrap()))
        .collect()
}

#[tokio::test]
async fn the_home_page_links_to_every_table_whatever_its_name() {
    use percent_encoding::{utf8_percent_encode, NON_ALPHANUMERIC};
    let (addr, app) = serve().await;
    // A name that would make a link run a script, and names with characters
    // that end a path or start a query, a fragment or an escape.
    let names = ["javascript:alert(1)//", "50% off", "who? me#1", "a/b"];
    let encoded = |name| utf8_percent_encode(name, NON_ALPHANUMERIC).to_string();
    let mut players = Vec::new();
    for name in names {
        players.push(connect(addr, &format!("{}/north/ws", encoded(name))).await);
    }
    // The home page is shown at any path that names nothing, so its links
    // must not depend on where it is.
    for page in ["/", "/no/such/page/here"] {
        let (_, body) = get(addr, page).await;
        let links = links(&body);
        for link in &links {
            assert!(link.starts_with('/'), "{page} links to {link}");
        }
        for name in names {
            for to in ["random", "west", "east", "south"] {
                let link = format!("/{}/{to}", encoded(name));
                assert!(links.contains(&link), "{page} has no link {link}");
            }
        }
    }
    // A seat's link takes that seat at that table.
    for name in names {
        let _west = connect(addr, &format!("{}/west/ws", encoded(name))).await;
        let game = Arc::clone(&app.tables.get(name).expect("no such table"));
        assert!(matches!(
            game.read().await.names[Seat::West],
            PlayerName::Human(_)
        ));
    }
}

#[tokio::test]
async fn a_full_table_sends_a_random_sitter_home() {
    let (addr, _app) = serve().await;
    let mut players = Vec::new();
    for seat in ["south", "west", "north"] {
        players.push(connect(addr, &format!("t/{seat}/ws")).await);
    }
    let (head, _) = get(addr, "/t/random").await;
    assert_eq!(Some("/t/east"), header(&head, "location"));

    players.push(connect(addr, "t/east/ws").await);
    let (head, _) = get(addr, "/t/random").await;
    assert!(head.starts_with("HTTP/1.1 307"), "{head}");
    assert_eq!(Some("/"), header(&head, "location"));
}

#[tokio::test]
async fn a_lobby_from_before_versions_waits_for_a_change() {
    let (addr, _app) = serve().await;
    let poll = tokio::spawn(async move { get(addr, "/index.html?update=true").await });
    tokio::time::sleep(Duration::from_millis(200)).await;
    assert!(!poll.is_finished(), "the long poll returned immediately");
    // Sitting down changes the tables.
    let _south = connect(addr, "t/south/ws").await;
    let (head, body) = tokio::time::timeout(Duration::from_secs(5), poll)
        .await
        .expect("the long poll never returned")
        .unwrap();
    assert!(head.starts_with("HTTP/1.1 200"), "{head}");
    assert!(links(&body).contains(&"/t/random".to_string()));
    assert!(!body.contains("<script>"));
}

#[tokio::test]
async fn a_websocket_sits_and_gives_up_its_seat() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let (mut south, _) = tokio_tungstenite::connect_async(ws_url(addr, "t/south/ws"))
        .await
        .unwrap();
    let first = south.next().await.unwrap().unwrap();
    assert!(first.is_text(), "expected the page, got {first:?}");
    assert!(eventually(&game, |g| g.connections[Seat::South].is_some()).await);

    // Pings are not actions, and neither is junk.
    south
        .send(tungstenite::Message::Ping(vec![1]))
        .await
        .unwrap();
    south
        .send(tungstenite::Message::text("not json"))
        .await
        .unwrap();
    // The connection survives, and a real message still works.
    count_for_me(&mut south).await;
    assert!(eventually(&game, |g| counting(g, Seat::South)).await);

    // Hang up without the closing handshake, as when a connection drops.
    drop(south);
    assert!(
        eventually(&game, |g| g.connections[Seat::South].is_none()).await,
        "a dead connection kept its seat"
    );
}

async fn expect_retired(mut old: Client, reason: &str) {
    let message = recv(&mut old).await;
    let tungstenite::Message::Close(Some(frame)) = message else {
        panic!("expected the old tab to close, got {message:?}");
    };
    assert_eq!(u16::from(frame.code), DO_NOT_RECONNECT);
    assert!(frame.reason.contains(reason));
    old.flush().await.unwrap();
}

#[tokio::test]
async fn a_replaced_connection_cannot_act_for_the_new_player() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let mut old = connect(addr, "t/south/ws").await;
    let mut new = connect(addr, "t/south/ws").await;
    // A bid still in flight from the old tab cannot take South's turn.
    send(&mut old, &Action::Bid(Seat::South, Bid::NT(1))).await;
    expect_retired(old, "seat").await;
    send(&mut new, &Action::Bid(Seat::South, Bid::Pass)).await;
    recv(&mut new).await;
    assert_eq!(game.read().await.bids, [Bid::Pass]);
}

#[tokio::test]
async fn a_replaced_robot_is_told_to_stop() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let (old, _) = robot_tab(addr).await;
    let (mut new, asked) = robot_tab(addr).await;
    expect_retired(old, "robots").await;
    answer(&mut new, asked, &Action::Bid(Seat::South, Bid::Pass)).await;
    assert!(eventually(&game, |g| g.bids == [Bid::Pass]).await);
}

#[tokio::test]
async fn an_idle_table_tells_its_tabs_why_it_closed() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let (robot, _) = robot_tab(addr).await;
    let south = connect(addr, "t/south/ws").await;

    close_idle_tables(&app.tables, &app.lobby, Instant::now() + Duration::from_mins(59));
    assert!(app.tables.get("t").is_some(), "a table closed while in use");
    close_idle_tables(&app.tables, &app.lobby, Instant::now() + Duration::from_mins(61));
    assert!(app.tables.get("t").is_none(), "an idle table stayed open");
    {
        let g = game.read().await;
        assert!(g.connections[Seat::South].is_none() && g.ai.is_none());
    }
    expect_retired(south, "nobody was playing").await;
    expect_retired(robot, "nobody was playing").await;
}

#[tokio::test]
async fn a_silent_tab_cannot_keep_an_expired_table_alive() {
    let (addr, app) = serve().await;
    let mut south = connect(addr, "t/south/ws").await;
    let game = Arc::downgrade(&app.tables.get("t").unwrap());

    close_idle_tables(&app.tables, &app.lobby, Instant::now() + crate::IDLE_TABLE);
    assert!(recv(&mut south).await.is_close());

    // Read the TCP stream directly so the websocket never sends its reply.
    let mut byte = [0];
    let n = tokio::time::timeout(Duration::from_secs(5), south.get_mut().read(&mut byte))
        .await
        .expect("the server waited for the tab forever")
        .unwrap();
    assert_eq!(n, 0);
    assert!(game.upgrade().is_none());
}

type Client =
    tokio_tungstenite::WebSocketStream<tokio_tungstenite::MaybeTlsStream<tokio::net::TcpStream>>;

/// Connects to the websocket at `path`, and waits for the first thing it sends.
async fn connect(addr: SocketAddr, path: &str) -> Client {
    let (mut client, _) = tokio_tungstenite::connect_async(ws_url(addr, path))
        .await
        .unwrap();
    recv(&mut client).await;
    client
}

/// The next message to `client`, which has to arrive within a few seconds.
async fn recv(client: &mut Client) -> tungstenite::Message {
    tokio::time::timeout(Duration::from_secs(5), client.next())
        .await
        .expect("the server sent nothing")
        .expect("the connection closed")
        .unwrap()
}

/// Turns on Count for me, which also redraws the player's page.
async fn count_for_me(client: &mut Client) {
    send_text(client, r#"{"Preference":{"CountForMe":true}}"#).await;
}

/// Whether the player at `seat` counts the points.
fn counting(g: &GameState<WsSender>, seat: Seat) -> bool {
    g.connections[seat].as_ref().is_some_and(|c| c.preferences.count_for_me)
}

async fn send(client: &mut Client, action: &Action) {
    client
        .send(tungstenite::Message::text(
            serde_json::to_string(action).unwrap(),
        ))
        .await
        .unwrap();
}

async fn send_text(client: &mut Client, text: &str) {
    client.send(tungstenite::Message::text(text.to_string())).await.unwrap();
}

// A pong follows whatever was sent before it on the same connection.
async fn handled(client: &mut Client) {
    client.send(tungstenite::Message::Ping(vec![1])).await.unwrap();
    while !recv(client).await.is_pong() {}
}

#[tokio::test]
async fn connecting_again_does_not_renew_a_seats_chat_allowance() {
    let (addr, app) = serve().await;
    let _game = table(&app, "t");
    let mut north = connect(addr, "t/north/ws").await;
    let mut south = connect(addr, "t/south/ws").await;
    for i in 0..crate::CHAT_BURST {
        send(&mut south, &Action::Chat(format!("line {i}"))).await;
    }
    handled(&mut south).await;
    // A new connection takes South's seat, and says one line more.
    let mut south = connect(addr, "t/south/ws").await;
    send(&mut south, &Action::Chat("one too many".to_string())).await;
    handled(&mut south).await;
    // North heard every line of the allowance, and not the one after it.
    let mut heard = Vec::new();
    while let Ok(Some(Ok(message))) = tokio::time::timeout(Duration::from_millis(300), north.next()).await {
        let text = message.to_text().unwrap_or("").to_string();
        if text.starts_with(r#"{"chat""#) {
            heard.push(text);
        }
    }
    assert_eq!(crate::CHAT_BURST, heard.len(), "{heard:?}");
    assert!(heard.iter().all(|line| !line.contains("one too many")), "{heard:?}");
}

#[tokio::test]
async fn standing_up_opens_the_seat_and_keeps_the_hand() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let mut south = connect(addr, "t/south/ws").await;
    send(&mut south, &Action::Bid(Seat::South, Bid::Pass)).await;
    recv(&mut south).await;
    let seat = "/t/south".to_string();
    assert!(!links(&get(addr, "/").await.1).contains(&seat));

    south.close(None).await.unwrap();
    assert!(eventually(&game, |g| g.connections[Seat::South].is_none()).await);
    assert!(links(&get(addr, "/").await.1).contains(&seat));
    let _west = connect(addr, "t/west/ws").await;
    assert_eq!(game.read().await.bids, [Bid::Pass]);
}

#[tokio::test]
async fn the_lobby_drops_empty_tables_after_the_rejoin_period() {
    let (addr, app) = serve().await;
    let mut south = connect(addr, "t/south/ws").await;
    let game = Arc::clone(&app.tables.get("t").unwrap());
    south.close(None).await.unwrap();
    assert!(eventually(&game, |g| g.connections[Seat::South].is_none()).await);
    let left = game.read().await.last_action.unwrap();
    let expires = left + crate::EMPTY_TABLE;
    let _active = connect(addr, "other/north/ws").await;
    let (_, body) = get(addr, "/").await;
    let seen = version(&body);

    close_idle_tables(&app.tables, &app.lobby, left + Duration::from_mins(9));
    assert!(app.tables.get("t").is_some());
    assert_eq!(app.lobby.version(), seen);

    // The table closes before the lobby asks again, which the lobby hears
    // at once.
    close_idle_tables(&app.tables, &app.lobby, expires);
    let since = format!("/index.html?since={seen}");
    let (_, body) = tokio::time::timeout(Duration::from_secs(3), get(addr, &since)).await.unwrap();
    assert!(app.tables.get("t").is_none());
    assert!(!links(&body).contains(&"/t/south".to_string()));
    assert!(links(&body).contains(&"/other/south".to_string()));
    assert!(!body.contains("No tables are open"));
    assert!(!links(&body).contains(&"/new".to_string()));

    // A lobby that has the latest list waits for the next change.
    let since = format!("/index.html?since={}", version(&body));
    let poll = tokio::spawn(async move { get(addr, &since).await });
    tokio::time::sleep(Duration::from_millis(100)).await;
    assert!(!poll.is_finished());
    let _third = connect(addr, "third/north/ws").await;
    let (_, body) = tokio::time::timeout(Duration::from_secs(3), poll).await.unwrap().unwrap();
    assert!(links(&body).contains(&"/third/south".to_string()));
}

/// The lobby's version in a page of the lobby.
fn version(body: &str) -> u64 {
    let (_, rest) = body.split_once(r#"id="lobby-version" value=""#).unwrap();
    rest.split('"').next().unwrap().parse().unwrap()
}

#[tokio::test]
async fn expiring_several_tables_wakes_the_lobby_once() {
    let (addr, app) = serve().await;
    for name in ["one", "two", "three"] {
        table(&app, name);
    }
    let before = app.lobby.version();
    close_idle_tables(&app.tables, &app.lobby, Instant::now() + crate::EMPTY_TABLE);
    assert_eq!(app.lobby.version(), before.wrapping_add(1));
    let (_, body) = get(addr, "/").await;
    assert!(body.contains("No tables are open") && body.contains("New table"));
}

#[tokio::test]
async fn playing_after_a_long_pause_keeps_the_table() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let mut south = connect(addr, "t/south/ws").await;
    // A clock that started under two hours ago can't go back that far.
    let Some(long_ago) = Instant::now().checked_sub(Duration::from_hours(2)) else {
        return;
    };
    game.write().await.last_action = Some(long_ago);

    count_for_me(&mut south).await;
    assert!(
        eventually(&game, |g| counting(g, Seat::South)).await,
        "the table was reset"
    );
    assert!(game.read().await.connections[Seat::South].is_some());
}

#[tokio::test]
async fn players_act_only_for_their_own_seat() {
    let (addr, app) = serve().await;
    let game: Arc<RwLock<GameState<WsSender>>> = table(&app, "t");
    let mut south = connect(addr, "t/south/ws").await;

    // South passes, and then tries to bid for West too.
    send(&mut south, &Action::Bid(Seat::South, Bid::Pass)).await;
    recv(&mut south).await;
    send(
        &mut south,
        &Action::Bid(Seat::West, Bid::Suit(1, Suit::Clubs)),
    )
    .await;
    handled(&mut south).await;
    assert_eq!(vec![Bid::Pass], game.read().await.bids);

    // South declares 1NT, so West leads, and South can't lead for West.
    let west_card = {
        let mut g = game.write().await;
        g.bids = vec![Bid::NT(1), Bid::Pass, Bid::Pass, Bid::Pass];
        g.lead = Some(Seat::West);
        g.hands[Seat::West].min().unwrap()
    };
    send(&mut south, &Action::Play(Seat::West, west_card)).await;
    handled(&mut south).await;
    assert!(game.read().await.played.is_empty());

    // Once West has led, South plays dummy's cards.
    let north_card = {
        let mut g = game.write().await;
        g.played = vec![west_card];
        g.hands[Seat::West] -= Cards::singleton(west_card);
        g.playable_cards(Seat::North, Seat::South)
            .playable
            .min()
            .unwrap()
    };
    send(&mut south, &Action::Play(Seat::North, north_card)).await;
    recv(&mut south).await;
    assert_eq!(vec![west_card, north_card], game.read().await.played);
}

#[tokio::test]
async fn only_legal_bids_count() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let mut south = connect(addr, "t/south/ws").await;

    // South opens the bidding, so there is nothing to redouble, and there is
    // no eighth level.
    send(&mut south, &Action::Bid(Seat::South, Bid::Redouble)).await;
    handled(&mut south).await;
    send(
        &mut south,
        &Action::Bid(Seat::South, Bid::Suit(8, Suit::Clubs)),
    )
    .await;
    handled(&mut south).await;
    assert!(game.read().await.bids.is_empty());

    // East declares 1NT, and South, on lead, can't reopen the bidding.
    {
        let mut g = game.write().await;
        g.dealer = Seat::East;
        g.bids = vec![Bid::NT(1), Bid::Pass, Bid::Pass, Bid::Pass];
        g.lead = Some(Seat::South);
    }
    send(&mut south, &Action::Bid(Seat::South, Bid::NT(7))).await;
    handled(&mut south).await;
    assert_eq!(4, game.read().await.bids.len());
}

/// The number of the question that `message`, the table as the robot sees it,
/// asks the robot.
fn question(message: tungstenite::Message) -> u64 {
    let table: serde_json::Value = serde_json::from_str(message.to_text().unwrap()).unwrap();
    table["robot_asked"]
        .as_u64()
        .expect("a question has a number")
}

/// Sends the robot's answer to the question numbered `asked`, as its tab does.
async fn answer(robot: &mut Client, asked: u64, action: &Action) {
    let answer = serde_json::json!({ "asked": asked, "action": action });
    robot
        .send(tungstenite::Message::text(answer.to_string()))
        .await
        .unwrap();
}

/// Connects a robot tab at `t`, and returns it with the number of the first
/// question it is asked, which comes at once when a seat nobody is at is to
/// call or play.
async fn robot_tab(addr: SocketAddr) -> (Client, u64) {
    let (mut robot, _) = tokio_tungstenite::connect_async(ws_url(addr, "t/south/robot/ws"))
        .await
        .unwrap();
    let asked = question(recv(&mut robot).await);
    (robot, asked)
}

#[tokio::test]
async fn the_robot_acts_only_for_seats_nobody_is_at() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let (mut robot, asked) = robot_tab(addr).await;
    let mut south = connect(addr, "t/south/ws").await;

    // South is here, so the robot can't bid for South.
    answer(&mut robot, asked, &Action::Bid(Seat::South, Bid::Pass)).await;
    handled(&mut robot).await;
    assert!(game.read().await.bids.is_empty());

    // Nobody is at West, so the robot bids for West.
    send(&mut south, &Action::Bid(Seat::South, Bid::Pass)).await;
    recv(&mut south).await;
    let asked = question(recv(&mut robot).await);
    // A second tap on Pass arrives while West is thinking. It should
    // neither redraw the table nor invalidate West's pending answer.
    let last = game.read().await.last_action;
    send(&mut south, &Action::Bid(Seat::South, Bid::Pass)).await;
    south.send(tungstenite::Message::Ping(vec![1])).await.unwrap();
    assert!(recv(&mut south).await.is_pong());
    assert_eq!(game.read().await.last_action, last);
    assert_eq!(game.read().await.robot_asked, asked);
    answer(&mut robot, asked, &Action::Bid(Seat::West, Bid::Pass)).await;
    recv(&mut south).await;
    assert_eq!(vec![Bid::Pass, Bid::Pass], game.read().await.bids);
}

/// South declares 1NT, and North, dummy, led the ♠3 to a trick to which East
/// played the ♠4 and South the ♠5.  West, the robot's, plays last, and wins
/// with either the ♠A or the ♠K.
async fn west_to_play_last(game: &RwLock<GameState<WsSender>>) {
    let mut g = game.write().await;
    g.bids = vec![Bid::NT(1), Bid::Pass, Bid::Pass, Bid::Pass];
    g.hands = ["H 4 D 4 C 4", "S AK H 5 D 5", "H 2 D 2 C 2", "H 3 D 3 C 3"]
        .map(|hand| hand.parse().unwrap())
        .into();
    g.lead = Some(Seat::North);
    g.played = vec![Card::S3, Card::S4, Card::S5];
}

#[tokio::test]
async fn the_robot_answers_only_the_latest_question() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let (mut robot, _) = robot_tab(addr).await;
    west_to_play_last(&game).await;

    // Each new player changes the seating while West is thinking.
    let _south = connect(addr, "t/south/ws").await;
    let first = question(recv(&mut robot).await);
    let _north = connect(addr, "t/north/ws").await;
    let second = question(recv(&mut robot).await);
    // Its tab answers each question, with one winning spade and then the
    // other.  Only the answer to the latest question is West's play.
    answer(&mut robot, first, &Action::Play(Seat::West, Card::SK)).await;
    answer(&mut robot, second, &Action::Play(Seat::West, Card::SA)).await;
    // West won the trick, and the robot is asked what West leads to the next.
    // The other spade, chosen to win the last trick, is not the lead.
    let lead = question(recv(&mut robot).await);
    answer(&mut robot, lead, &Action::Play(Seat::West, Card::H5)).await;
    assert!(
        eventually(&game, |g| g.played == [Card::H5]).await,
        "West led {:?}",
        game.read().await.played
    );
    assert!(game.read().await.hands[Seat::West].contains(Card::SK));
}

#[tokio::test]
async fn the_robot_bids_in_a_new_deal_only_for_the_new_hand() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let mut south = connect(addr, "t/south/ws").await;
    send(&mut south, &Action::Bid(Seat::South, Bid::Pass)).await;
    recv(&mut south).await;
    // The robot is asked what West bids, and while it thinks South redeals.
    // West deals the new hand, so the robot is asked again.
    let (mut robot, old_hand) = robot_tab(addr).await;
    send(&mut south, &Action::Redeal).await;
    let new_hand = question(recv(&mut robot).await);
    // The bid it chose with West's old hand is not West's opening bid.
    let opening = Action::Bid(Seat::West, Bid::Suit(1, Suit::Clubs));
    answer(&mut robot, old_hand, &opening).await;
    answer(&mut robot, new_hand, &Action::Bid(Seat::West, Bid::Pass)).await;
    assert!(eventually(&game, |g| !g.bids.is_empty()).await);
    assert_eq!(vec![Bid::Pass], game.read().await.bids);
}

#[tokio::test]
async fn a_seat_whose_page_never_connected_is_shown_as_a_robot() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    // West's page is loaded, but its websocket never connects.
    get(addr, "/t/west").await;
    assert_eq!(game.read().await.names[Seat::West], PlayerName::None);
    let _robot = connect(addr, "t/south/robot/ws").await;
    let mut south = connect(addr, "t/south/ws").await;
    count_for_me(&mut south).await;
    recv(&mut south).await;
    // The robot plays West, so West is named as a robot.
    let g = game.read().await;
    assert!(
        matches!(g.names[Seat::West], PlayerName::Robot(_)),
        "{:?}",
        g.names[Seat::West]
    );
    assert!(matches!(g.names[Seat::South], PlayerName::Human(_)));
}

/// The robots' seats are named for the personas of the robot tab's cast, and
/// a seat that a player leaves gets its persona back.
#[tokio::test]
async fn robot_seats_are_named_for_the_personas_of_the_cast() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let _robot = connect(addr, "t/south/robot/ws?cast=7").await;
    let mut south = connect(addr, "t/south/ws").await;
    count_for_me(&mut south).await;
    let cast = bridge_game::Persona::cast(7);
    // Each robot's tile shows its persona's picture, once the robot tab has
    // named the seats, which it may do after South's first page.  (The page
    // writes the slashes of addresses as `&#x2f;`.)
    let pictures: Vec<String> = [Seat::West, Seat::North, Seat::East].map(|seat| format!("people&#x2f;{}.webp", cast[seat].file_name())).to_vec();
    let mut page = String::new();
    for _ in 0..10 {
        page = drawn(&recv(&mut south).await);
        if pictures.iter().all(|picture| page.contains(picture)) {
            break;
        }
        count_for_me(&mut south).await;
    }
    assert!(pictures.iter().all(|picture| page.contains(picture)), "not all of {pictures:?} in {page}");
    let persona = |seat: Seat| PlayerName::Robot(cast[seat].name().to_string());
    {
        let g = game.read().await;
        for seat in [Seat::West, Seat::North, Seat::East] {
            assert_eq!(persona(seat), g.names[seat]);
        }
        assert!(matches!(g.names[Seat::South], PlayerName::Human(_)));
    }
    drop(south);
    let mut north = connect(addr, "t/north/ws").await;
    // South's seat is the robot's again once its websocket has closed.
    for _ in 0..50 {
        count_for_me(&mut north).await;
        recv(&mut north).await;
        if game.read().await.names[Seat::South] == persona(Seat::South) {
            return;
        }
        tokio::time::sleep(std::time::Duration::from_millis(20)).await;
    }
    panic!("South is {:?}", game.read().await.names[Seat::South]);
}

/// A player chooses who each robot is, from every persona.  One already at
/// another seat changes places with the one chosen over, the seating outlasts
/// the robots being turned off and on, and the four are never the same.
/// Neither the robot tab nor anyone can choose for a player's seat.
#[tokio::test]
async fn a_player_chooses_who_the_robots_are() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let robot = connect(addr, "t/south/robot/ws?cast=7").await;
    let mut south = connect(addr, "t/south/ws").await;
    let cast = bridge_game::Persona::cast(7);
    let name = |persona: &bridge_game::Persona| PlayerName::Robot(persona.name().to_string());
    assert!(eventually(&game, |g| g.names[Seat::West] == name(cast[Seat::West])).await);
    // Each robot's tile, picture and name, opens a choice of every persona.
    count_for_me(&mut south).await;
    let page = page_with(&mut south, "class=\"board\"").await;
    assert_eq!(3, page.matches("<details id=\"persona-").count(), "{page}");
    assert_eq!(3 * bridge_game::Persona::everyone().count(), page.matches("&quot;ChoosePersona&quot;").count(), "{page}");
    // Each robot's persona is pressed among its choices, as the look of
    // the robots is in the settings.
    assert_eq!(3 + 1, page.matches("aria-pressed=\"true\"><img").count(), "{page}");
    // West is chosen to be North's persona, so the two change places.
    let choose = |seat: Seat, persona: &bridge_game::Persona| Action::ChoosePersona(seat, persona.name().to_string());
    send(&mut south, &choose(Seat::West, cast[Seat::North])).await;
    assert!(eventually(&game, |g| g.names[Seat::West] == name(cast[Seat::North]) && g.names[Seat::North] == name(cast[Seat::West])).await, "{:?}", game.read().await.names);
    // Someone who was not at the table can be chosen too.
    let outsider = bridge_game::Persona::everyone().find(|&p| Seat::ALL.iter().all(|&seat| cast[seat] != p)).unwrap();
    send(&mut south, &choose(Seat::East, outsider)).await;
    assert!(eventually(&game, |g| g.names[Seat::East] == name(outsider)).await, "{:?}", game.read().await.names);
    // A player's seat is not the robots' to have, nor is a name anyone's
    // that is no persona's.
    send(&mut south, &choose(Seat::South, outsider)).await;
    send_text(&mut south, r#"{"ChoosePersona":["East","Nobody At All"]}"#).await;
    handled(&mut south).await;
    // The seating outlasts the robots, and a new cast.
    drop(robot);
    assert!(eventually(&game, |g| !g.names[Seat::West].is_robot()).await);
    // (A robot tab is sent nothing until a robot is to act, which South may be.)
    let (mut robot, _) = tokio_tungstenite::connect_async(ws_url(addr, "t/south/robot/ws?cast=8")).await.unwrap();
    assert!(eventually(&game, |g| g.names[Seat::East] == name(outsider) && g.names[Seat::West] == name(cast[Seat::North]) && g.names[Seat::North] == name(cast[Seat::West])).await, "{:?}", game.read().await.names);
    assert!(matches!(game.read().await.names[Seat::South], PlayerName::Human(_)));
    // The robot tab chooses nothing.
    let asked = game.read().await.robot_asked;
    send_text(&mut robot, &format!(r#"{{"asked":{asked},"action":{}}}"#, serde_json::to_string(&choose(Seat::East, cast[Seat::South])).unwrap())).await;
    handled(&mut robot).await;
    assert_eq!(game.read().await.names[Seat::East], name(outsider));
    // A seat that a player has taken since keeps its persona in the seating,
    // so choosing it for another seat changes the two over, and it does not
    // sit twice when the player leaves.
    let mut east = connect(addr, "t/east/ws").await;
    assert!(eventually(&game, |g| matches!(g.names[Seat::East], PlayerName::Human(_))).await);
    send(&mut south, &choose(Seat::West, outsider)).await;
    assert!(eventually(&game, |g| g.names[Seat::West] == name(outsider)).await, "{:?}", game.read().await.names);
    east.close(None).await.unwrap();
    assert!(eventually(&game, |g| g.names[Seat::East].is_robot()).await, "{:?}", game.read().await.names);
    let g = game.read().await;
    assert_eq!(g.names[Seat::West], name(outsider));
    let mut names: Vec<_> = Seat::ALL.iter().map(|&seat| format!("{:?}", g.names[seat])).collect();
    names.sort();
    names.dedup();
    assert_eq!(4, names.len(), "{names:?}");
}

#[tokio::test]
async fn every_persona_has_a_picture() {
    let (addr, _app) = serve().await;
    // The head of the response to a GET of `path`, which has a picture after it.
    let head = |path: String| async move {
        let mut tcp = tokio::net::TcpStream::connect(addr).await.unwrap();
        tcp.write_all(format!("GET {path} HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n").as_bytes()).await.unwrap();
        let mut response = Vec::new();
        tokio::io::AsyncReadExt::read_to_end(&mut tcp, &mut response).await.unwrap();
        let end = response.windows(4).position(|w| w == b"\r\n\r\n").unwrap();
        (String::from_utf8(response[..end].to_vec()).unwrap(), response.len() - end - 4)
    };
    for theme in &AVATAR_THEMES {
        for persona in bridge_game::Persona::everyone() {
            let (head, size) = head(format!("/avatars/{}/{}.webp", theme.slug, persona.file_name())).await;
            assert!(head.starts_with("HTTP/1.1 200") && head.contains("image/webp") && size > 1000, "{} {}: {head}", theme.slug, persona.name());
        }
        assert_eq!(bridge_game::Persona::everyone().count(), theme.avatars.len());
    }
    for nobody in ["/avatars/people/nobody.webp", "/avatars/dogs/timid_tim.webp", "/avatars/timid_tim.webp"] {
        let (head, _) = get(addr, nobody).await;
        assert!(head.starts_with("HTTP/1.1 404"), "{nobody}: {head}");
    }
}

#[tokio::test]
async fn a_websocket_takes_its_seat_with_its_name() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    // With a name cookie, that name.
    let mut south = connect_with_cookie(addr, "t/south/ws", "name=Ada").await;
    recv(&mut south).await;
    assert_eq!(
        PlayerName::Human("Ada".to_string()),
        game.read().await.names[Seat::South]
    );
    // Without one the socket chooses a name.
    let _east = connect(addr, "t/east/ws").await;
    let PlayerName::Human(chosen) = game.read().await.names[Seat::East].clone() else {
        panic!("East has no name");
    };
    // A connection that replaces it, before it has closed, keeps that name.
    let _replacement = connect(addr, "t/east/ws").await;
    assert_eq!(PlayerName::Human(chosen), game.read().await.names[Seat::East]);
}

#[tokio::test]
async fn the_robots_files_are_sent_only_when_they_change() {
    let (addr, _) = serve().await;
    for path in [
        "/bridge_player.js",
        "/compare-worker.js",
        "/table-worker.js",
        "/video.js",
        "/robot-worker.js",
    ] {
        let (head, body) = get(addr, path).await;
        assert!(head.starts_with("HTTP/1.1 200"), "{path}: {head}");
        assert!(!body.is_empty(), "{path}");
        let tag = header(&head, "etag").expect("no etag").to_string();
        for kept in [tag.clone(), format!("\"old\", W/{tag}")] {
            let (head, body) = get_with(addr, path, &format!("If-None-Match: {kept}\r\n")).await;
            assert!(head.starts_with("HTTP/1.1 304"), "{path}: {head}");
            assert!(body.is_empty(), "{path}");
        }
        let (head, _) = get_with(addr, path, "If-None-Match: \"old\"\r\n").await;
        assert!(head.starts_with("HTTP/1.1 200"), "{path}: {head}");
    }
}

/// The page of a finished hand holds what the browser needs to compare it
/// with what the robots would do, whatever the players are called.
#[tokio::test]
async fn a_finished_hand_is_in_the_page() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let body = first_table(addr, "/t/south", "").await;
    assert!(!body.contains("class=\"finished-hand\""), "{body}");
    {
        let mut g = game.write().await;
        g.hand_done = true;
        g.names[Seat::North] = bridge_game::PlayerName::Human("\"><b>'".into());
    }
    let body = first_table(addr, "/t/south", "").await;
    let attribute = |name: &str| {
        let (_, rest) = body.split_once(&format!("{name}=\"")).expect(name);
        unescape(rest.split_once('"').unwrap().0)
    };
    assert!(body.contains("class=\"finished-hand\""));
    let sent = attribute("data-game");
    let comparison = bridge_player::Comparison::of(&sent, &attribute("data-seat"));
    assert!(comparison.is_some());
    // The page's script tells one hand from another by this text, so what
    // changes at the table after the hand must not change it.
    {
        let mut g = game.write().await;
        g.names[Seat::East] = bridge_game::PlayerName::Human("Eve".into());
    }
    let body = first_table(addr, "/t/south", "").await;
    let again = body.split_once("data-game=\"").expect("data-game").1;
    assert_eq!(sent, unescape(again.split_once('"').unwrap().0));
}

/// The next message to `client` that is about video, passing over the pages
/// of the table, which are redrawn as the call changes.
async fn video_message(client: &mut Client) -> serde_json::Value {
    loop {
        let message = recv(client).await;
        let text = message.to_text().unwrap();
        // The page's script tells video from the table by this.
        if text.starts_with('{') && !text.starts_with(TABLE) {
            return serde_json::from_str(text).unwrap();
        }
    }
}

/// How a message with the table in it starts, which the page sends its
/// worker to draw.
const TABLE: &str = "{\"table\":";

/// The table that `message` sends, drawn as the page's worker draws it, or
/// else the message.
fn drawn(message: &tungstenite::Message) -> String {
    let text = message.to_text().unwrap();
    if text.starts_with(TABLE) {
        bridge_player::page::table_page(text).expect("the worker draws the table")
    } else {
        text.to_string()
    }
}

/// A websocket opened at `path` (with no leading slash) with `cookie`, as a
/// browser with that cookie opens it.
async fn connect_with_cookie(addr: SocketAddr, path: &str, cookie: &str) -> Client {
    use tungstenite::client::IntoClientRequest;
    let mut request = ws_url(addr, path).into_client_request().unwrap();
    request.headers_mut().insert("Cookie", cookie.parse().unwrap());
    tokio_tungstenite::connect_async(request).await.unwrap().0
}

/// The table as the page at `path` first draws it: what the server sends its
/// websocket, opened with `cookie`, drawn as the page's worker draws it.  The
/// websocket closes again.
async fn first_table(addr: SocketAddr, path: &str, cookie: &str) -> String {
    let mut client = connect_with_cookie(addr, &format!("{}/ws", path.trim_start_matches('/')), cookie).await;
    let page = page_with(&mut client, "").await;
    client.close(None).await.ok();
    page
}

/// The next page of the table sent to `client` that has `needle` in it.
async fn page_with(client: &mut Client, needle: &str) -> String {
    for _ in 0..20 {
        let message = recv(client).await;
        if message.to_text().unwrap().starts_with(TABLE) {
            let page = drawn(&message);
            if page.contains(needle) {
                return page;
            }
        }
    }
    panic!("no page with {needle}");
}

async fn ask(client: &mut Client, request: serde_json::Value) {
    let request = serde_json::json!({ "Video": request });
    client
        .send(tungstenite::Message::text(request.to_string()))
        .await
        .unwrap();
}

/// Joins the call, and returns the number the server gives `client`.
async fn join(client: &mut Client, secret: &str) -> u64 {
    let call = format!("{secret}'s call");
    ask(
        client,
        serde_json::json!({ "Join": { "secret": secret, "call": call } }),
    )
    .await;
    let joined = video_message(client).await;
    assert_eq!("joined", joined["video"]);
    joined["id"].as_u64().unwrap()
}

/// The seats in the call, as `client` is told next.
async fn in_call(client: &mut Client) -> Vec<String> {
    let message = video_message(client).await;
    assert_eq!("peers", message["video"], "{message}");
    message["peers"]
        .as_array()
        .unwrap()
        .iter()
        .map(|p| p["seat"].as_str().unwrap().to_string())
        .collect()
}

#[tokio::test]
async fn players_in_a_call_can_reach_each_other() {
    let (addr, _app) = serve().await;
    let mut south = connect(addr, "t/south/ws").await;
    let mut north = connect(addr, "t/north/ws").await;
    // North's arrival redrew South's table.
    recv(&mut south).await;

    let south_id = join(&mut south, "south's secret").await;
    assert_eq!(vec!["south"], in_call(&mut south).await);
    // Those not in the call hear who is.
    assert_eq!(vec!["south"], in_call(&mut north).await);
    let north_id = join(&mut north, "north's secret").await;
    assert!(south_id < north_id, "a later joiner has a larger number");
    assert_eq!(vec!["south", "north"], in_call(&mut north).await);
    assert_eq!(vec!["south", "north"], in_call(&mut south).await);

    let data = serde_json::json!({ "candidate": "anything at all" });
    ask(
        &mut north,
        serde_json::json!({ "Signal": { "to": south_id, "data": data } }),
    )
    .await;
    let signal = video_message(&mut south).await;
    assert_eq!("signal", signal["video"]);
    assert_eq!(north_id, signal["from"].as_u64().unwrap());
    assert_eq!(data, signal["data"]);

    ask(&mut north, serde_json::json!("Leave")).await;
    assert_eq!(vec!["south"], in_call(&mut north).await);
    assert_eq!(vec!["south"], in_call(&mut south).await);
}

#[tokio::test]
async fn taking_a_seat_does_not_take_its_place_in_the_call() {
    let (addr, _app) = serve().await;
    let mut south = connect(addr, "t/south/ws").await;
    let mut north = connect(addr, "t/north/ws").await;
    recv(&mut south).await;
    let south_id = join(&mut south, "south's secret").await;
    in_call(&mut south).await;
    in_call(&mut north).await;
    join(&mut north, "north's secret").await;
    in_call(&mut south).await;
    let message = video_message(&mut north).await;
    let known_by = |message: &serde_json::Value| {
        let south = message["peers"]
            .as_array()
            .unwrap()
            .iter()
            .find(|p| p["seat"] == "south")
            .expect("South is not in the call");
        ["person", "call"].map(|key| south[key].as_str().unwrap().to_string())
    };
    let first = known_by(&message);
    for known in &first {
        assert!(!known.contains("secret"), "a secret was passed on: {known}");
    }

    // Someone else takes South's seat, and is not in the call.
    let mut other = connect(addr, "t/south/ws").await;
    recv(&mut north).await;
    assert_eq!(vec!["north"], in_call(&mut north).await);
    assert_eq!(vec!["north"], in_call(&mut other).await);
    // The connection that was there can no longer say anything.
    ask(
        &mut south,
        serde_json::json!({ "Signal": { "to": south_id + 1, "data": 1 } }),
    )
    .await;
    ask(
        &mut south,
        serde_json::json!({ "Join": { "secret": "south's secret", "call": "x" } }),
    )
    .await;

    // Joining, the newcomer is told apart from who was there before.
    join(&mut other, "another secret").await;
    let message = video_message(&mut north).await;
    assert_eq!("peers", message["video"], "{message}");
    let theirs = known_by(&message);
    assert_ne!(first[0], theirs[0]);
    assert_ne!(first[1], theirs[1]);

    // Hanging up leaves the call.
    drop(other);
    recv(&mut north).await;
    assert_eq!(vec!["north"], in_call(&mut north).await);

    // The tab that was there at first, back on a new socket, is known as the
    // same person in the same call, so that North keeps its connection.
    let mut back = connect(addr, "t/south/ws").await;
    recv(&mut north).await;
    // Everyone is told again who is in the call, since someone came.
    assert_eq!(vec!["north"], in_call(&mut north).await);
    in_call(&mut back).await;
    join(&mut back, "south's secret").await;
    assert_eq!(first, known_by(&video_message(&mut north).await));
}

#[tokio::test]
async fn setting_up_video_is_not_a_move_in_the_game() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let (mut robot, asked) = robot_tab(addr).await;
    let mut south = connect(addr, "t/south/ws").await;
    let id = join(&mut south, "secret").await;
    in_call(&mut south).await;
    ask(
        &mut south,
        serde_json::json!({ "Signal": { "to": id, "data": 1 } }),
    )
    .await;
    assert_eq!("signal", video_message(&mut south).await["video"]);
    // The robot was asked nothing for any of that.
    assert_eq!(asked, game.read().await.robot_asked);
    count_for_me(&mut south).await;
    page_with(&mut south, "class=\"board\"").await;
    drop(robot.close(None).await);
}

/// Each seat has a tile in its hand that the page's script puts a picture
/// in, whether or not the player is in the call.
#[tokio::test]
async fn the_table_is_drawn_with_a_tile_for_each_seat() {
    let (addr, _app) = serve().await;
    // The server draws no table: the page's worker does.
    let (_, page) = get(addr, "/t/south").await;
    assert!(page.contains("Dealing…") && !page.contains("class=\"board"), "{page}");
    let body = first_table(addr, "/t/south", "").await;
    // Everyone has a tile of their own to join from, and one for each seat.
    assert!(body.contains("class=\"seattile mine\""), "{body}");
    assert_eq!(4, body.matches("class=\"seattile ").count());
    // The player chooses how the robots look from every theme there is.
    for theme in &bridge_game::THEMES {
        let choose = format!("{{&quot;Preference&quot;:{{&quot;Robots&quot;:&quot;{}&quot;}}}}", theme.slug);
        assert!(body.contains(&choose), "no {choose} in {body}");
        // Each shows one persona's picture in it, named for the theme.
        assert!(body.contains(&format!("aria-label=\"{}\"", theme.name)), "{body}");
        assert!(body.contains(&format!("src=\"/avatars/{}/", theme.slug)), "{body}");
    }
    // The one that is chosen is pressed, and the pictures wait until the
    // settings are opened.
    assert_eq!(1, body.matches("aria-pressed=\"true\"><img").count(), "{body}");
    assert_eq!(bridge_game::THEMES.len(), body.matches("loading=\"lazy\"").count(), "{body}");
    // The server has the pictures of each of them.
    assert_eq!(bridge_game::THEMES.each_ref().map(|t| t.slug), AVATAR_THEMES.each_ref().map(|t| t.slug));

    let mut south = connect(addr, "t/south/ws").await;
    let mut north = connect(addr, "t/north/ws").await;
    join(&mut south, "south's secret").await;
    let page = page_with(&mut south, "seattile absent\" data-seat=\"north\"").await;
    assert_eq!(4, page.matches("class=\"seattile ").count(), "{page}");
    // The name is on the tile, and the cards are in a box beside it.
    assert!(page.contains("</figure><div class=\"cards\">"), "{page}");
    in_call(&mut north).await;
    join(&mut north, "north's secret").await;
    page_with(&mut south, "seattile peer\" data-seat=\"north\"").await;
    page_with(&mut north, "seattile peer\" data-seat=\"south\"").await;
    // Not being in the call, North sees South as not in it either.
    ask(&mut north, serde_json::json!("Leave")).await;
    let page = page_with(&mut north, "seattile absent\" data-seat=\"south\"").await;
    assert_eq!(4, page.matches("class=\"seattile ").count(), "{page}");
}

/// Counting is in Settings; the bidding system is chosen alongside the auction.
#[tokio::test]
async fn counting_is_in_settings_and_the_system_is_with_the_auction() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    // The settings, and the rest of the page.
    let split = |page: &str| {
        let start = page.find("<details id=\"settings\"").expect("no settings");
        let end = start + page[start..].find("</details>").unwrap();
        (page[start..end].to_string(), format!("{}{}", &page[..start], &page[end..]))
    };
    let body = first_table(addr, "/t/south", "").await;
    let (settings, rest) = split(&body);
    assert!(settings.contains("CountForMe") && !settings.contains("SetSystem"), "{settings}");
    assert_eq!(2, rest.matches("<summary>Bidding system</summary>").count(), "{rest}");
    assert!(rest.contains("SetSystem") && !rest.contains("CountForMe"), "{rest}");
    // Once the bidding has started the system is only named.
    game.write().await.bids = vec![Bid::Pass];
    let body = first_table(addr, "/t/south", "").await;
    assert!(!body.contains("SetSystem") && body.contains("SAYC booklet"), "{body}");
}

/// A player's preferences come from their cookie, are drawn into their page,
/// and are changed one at a time over the websocket, which sends back the
/// cookie that keeps them, as it does when they change their name.
#[tokio::test]
async fn preferences_are_kept_in_a_cookie_and_change_the_page() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    // The page as first sent.
    let body = first_table(addr, "/t/south", "preferences=robots=cats&bell=false").await;
    assert!(!body.contains("data-bell") && body.contains("data-notices"), "{body}");
    assert!(!body.contains("data-red-black"), "{body}");
    // The robots' pictures are in the theme chosen.
    let _robot = connect(addr, "t/south/robot/ws?cast=3").await;
    let mut south = connect_with_cookie(addr, "t/south/ws", "preferences=robots=cats&bell=false").await;
    let west = format!("cats&#x2f;{}.webp", bridge_game::Persona::cast(3)[Seat::West].file_name());
    let page = page_with(&mut south, &west).await;
    assert!(!page.contains("people&#x2f;"), "{page}");
    // A change is kept and sent back, and the page is drawn with it.
    let keeps = |text: &str| -> Option<String> {
        let message: serde_json::Value = serde_json::from_str(text).ok()?;
        Some(message["preferences"].as_str()?.to_string())
    };
    let next_kept = async |client: &mut Client| loop {
        if let Some(cookie) = keeps(recv(client).await.to_text().unwrap()) {
            return cookie;
        }
    };
    send_text(&mut south, r#"{"Preference":{"Bell":true}}"#).await;
    assert_eq!("robots=cats&bell=true&notices=true&red_black=false&scheme=System&count_for_me=false", next_kept(&mut south).await);
    page_with(&mut south, "data-bell").await;
    send_text(&mut south, r#"{"Preference":{"Robots":"people"}}"#).await;
    assert_eq!("robots=people&bell=true&notices=true&red_black=false&scheme=System&count_for_me=false", next_kept(&mut south).await);
    page_with(&mut south, "people&#x2f;").await;
    // Red and black suits mark the board, for the style sheet.
    send_text(&mut south, r#"{"Preference":{"RedBlack":true}}"#).await;
    assert_eq!("robots=people&bell=true&notices=true&red_black=true&scheme=System&count_for_me=false", next_kept(&mut south).await);
    page_with(&mut south, "data-red-black").await;
    // So does the colour scheme.
    send_text(&mut south, r#"{"Preference":{"Scheme":"Dark"}}"#).await;
    assert_eq!("robots=people&bell=true&notices=true&red_black=true&scheme=Dark&count_for_me=false", next_kept(&mut south).await);
    page_with(&mut south, "data-scheme=\"dark\"").await;
    // As is a new name.
    send(&mut south, &Action::Name("Ada Lovelace".to_string())).await;
    assert_eq!("name=Ada+Lovelace&robots=people&bell=true&notices=true&red_black=true&scheme=Dark&count_for_me=false", next_kept(&mut south).await);
    assert_eq!(PlayerName::Human("Ada Lovelace".to_string()), game.read().await.names[Seat::South]);
}

#[tokio::test]
async fn counting_follows_the_player_to_another_table() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let mut north = connect(addr, "t/north/ws").await;
    let mut south = connect(addr, "t/south/ws").await;
    send_text(&mut south, r#"{"Preference":{"CountForMe":true}}"#).await;
    let saved = video_message(&mut south).await;
    assert_eq!(saved["key"], "count_for_me");
    let cookie = format!("preferences={}", saved["preferences"].as_str().unwrap());
    page_with(&mut north, ">Counting</span>").await;

    let body = first_table(addr, "/new/east", &cookie).await;
    assert!(body.contains(">Counting</span>") && body.contains(" HCP"), "{body}");
    let mut east = connect_with_cookie(addr, "new/east/ws", &cookie).await;
    page_with(&mut east, ">Counting</span>").await;

    let _replacement = connect(addr, "t/south/ws").await;
    assert!(eventually(&game, |g| g.connections[Seat::South].as_ref().is_some_and(|c| !c.preferences.count_for_me)).await);
    drop(south);
    drop(east);
    let next = table(&app, "new");
    assert!(eventually(&next, |g| g.connections[Seat::East].is_none()).await);
}

/// The page says, for the script that tells the player, whether it is their
/// turn and to do what.
#[tokio::test]
async fn the_page_says_when_it_is_your_turn() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let turn = game.read().await.turn().expect("somebody is to bid");
    let page_of = |seat: Seat| format!("/t/{}", seat.long_name());
    let body_of_turn = first_table(addr, &page_of(turn), "").await;
    assert!(
        body_of_turn.contains("data-my-turn=\"bid\""),
        "{body_of_turn}"
    );
    let other = first_table(addr, &page_of(turn.next()), "").await;
    assert!(!other.contains("data-my-turn"), "{other}");
}

#[tokio::test]
async fn a_photo_is_passed_on_and_not_kept() {
    const PHOTO: &str = "data:image/jpeg;base64,/9j/4AAQSkZJRg==";
    // The next photo passed on to `client`.
    async fn photo_message(client: &mut Client) -> serde_json::Value {
        loop {
            let message = video_message(client).await;
            if message["video"] == "photo" {
                return message;
            }
        }
    }
    let (addr, _app) = serve().await;
    let mut south = connect(addr, "t/south/ws").await;
    let mut north = connect(addr, "t/north/ws").await;
    join(&mut south, "south's secret").await;
    // North is not in the call, and is passed the picture, for the tile that
    // its page has for South.
    ask(&mut south, serde_json::json!({ "Photo": PHOTO })).await;
    let message = photo_message(&mut north).await;
    assert_eq!("south", message["seat"]);
    assert_eq!(PHOTO, message["photo"]);
    // Someone who arrives later is not sent it, but South is asked to send it again.
    let mut east = connect(addr, "t/east/ws").await;
    loop {
        if video_message(&mut south).await["video"] == "resend" {
            break;
        }
    }
    ask(&mut south, serde_json::json!({ "Photo": PHOTO })).await;
    assert_eq!(PHOTO, photo_message(&mut east).await["photo"]);
    // What is not a small JPEG clears the picture.
    ask(
        &mut south,
        serde_json::json!({ "Photo": "javascript:alert(1)" }),
    )
    .await;
    assert_eq!(
        serde_json::Value::Null,
        photo_message(&mut east).await["photo"]
    );
}

/// Each player sees their own hand at the bottom, partner at the top, and
/// the opponents at the sides, the next to call on the left.
#[tokio::test]
async fn each_player_sits_at_the_bottom_of_their_own_page() {
    let (addr, _app) = serve().await;
    let body = first_table(addr, "/t/north", "").await;
    let place = |id: &str| -> String {
        let start = body.find(&format!("id=\"{id}\"")).unwrap_or_else(|| panic!("no {id} in {body}"));
        let seat = body[start..].find("data-seat=\"").expect("a tile in each hand") + start + "data-seat=\"".len();
        body[seat..seat + body[seat..].find('"').unwrap()].to_string()
    };
    assert_eq!("north", place("bottom"));
    assert_eq!("south", place("top"));
    assert_eq!("east", place("left"));
    assert_eq!("west", place("right"));
}

/// Count for me counts the cards each hand was dealt. A completed trick
/// stays on the table until the next lead, then moves to the strip.
#[tokio::test]
async fn played_cards_are_left_to_the_strip_of_tricks() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let dealt = {
        let mut g = game.write().await;
        g.bids = vec![Bid::Suit(1, Suit::Clubs), Bid::Pass, Bid::Pass, Bid::Pass];
        g.start_play();
        for _ in 0..4 {
            let (turn, playing) = (g.turn().unwrap(), g.hand_playing().unwrap());
            let card = g.playable_cards(playing, turn).playable.into_iter().next().unwrap();
            g.play(card);
        }
        g.original_hands[Seat::South].high_card_points()
    };
    let cookie = "preferences=count_for_me=true";
    let body = first_table(addr, "/t/south", cookie).await;
    assert!(!body.contains("playedalready"), "{body}");
    assert_eq!(4, body.matches("<td class=\"trick-pending\"").count(), "{body}");
    assert!(body.contains(&format!("{dealt} HCP")), "{body}");
    let strip = body.split_once("<table class=\"trickstrip\">").unwrap().1.split_once("</table>").unwrap().0;
    assert!(strip.split("</tr>").take(4).all(|row| row.matches("<td").count() == 13), "{strip}");

    let transition_name = {
        let mut g = game.write().await;
        let last_card = g.past_plays(Seat::South).next().unwrap().0;
        let (turn, playing) = (g.turn().unwrap(), g.hand_playing().unwrap());
        let lead = g.playable_cards(playing, turn).playable.into_iter().next().unwrap();
        g.play(lead);
        format!("--play-transition: played-{last_card:?}")
    };
    assert_eq!(1, body.matches(&transition_name).count(), "{body}");
    let body = first_table(addr, "/t/south", cookie).await;
    assert!(!body.contains("trick-pending"), "{body}");
    // The trick that left the table flies to the strip on a phone, and to
    // the last trick beside the table in a wide window, whose styles name
    // only one of them.
    assert_eq!(2, body.matches(&transition_name).count(), "{body}");
    let (strip, rest) = body.split_once("<table class=\"trickstrip\">").unwrap().1.split_once("</table>").unwrap();
    assert!(strip.contains(&transition_name), "{strip}");
    let beside = rest.split_once("<div id=\"history-previous\">").unwrap().1;
    assert!(beside.contains(&transition_name), "{beside}");
}

#[tokio::test]
async fn the_robot_bids_for_a_player_who_asks_until_the_auction_is_over() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let (mut robot, asked) = robot_tab(addr).await;
    let mut south = tokio_tungstenite::connect_async(ws_url(addr, "t/south/ws")).await.unwrap().0;
    assert!(page_with(&mut south, r#"data-act-for-me="Bid for me""#).await.contains("data-my-turn"));

    // South is here, so the robot can't bid for South until South asks it to.
    answer(&mut robot, asked, &Action::Bid(Seat::South, Bid::Pass)).await;
    handled(&mut robot).await;
    assert!(game.read().await.bids.is_empty());
    send(&mut south, &Action::ActForMe { task: RobotTask::Bid(3), on: true }).await;
    // While the robot bids for South, South's page doesn't ring for its turn.
    assert!(!page_with(&mut south, "Stop bidding for me").await.contains("data-my-turn"));
    let asked = question(recv(&mut robot).await);
    answer(&mut robot, asked, &Action::Bid(Seat::South, Bid::NT(1))).await;
    for seat in [Seat::West, Seat::North, Seat::East] {
        let asked = question(recv(&mut robot).await);
        answer(&mut robot, asked, &Action::Bid(seat, Bid::Pass)).await;
    }
    // The auction is over, and South plays the cards.
    assert!(eventually(&game, |g| g.bids.len() == 4).await);
    let g = game.read().await;
    assert!(!crate::acting_for(&g, Seat::South));
    assert_eq!(g.bids[0], Bid::NT(1));
}

#[tokio::test]
async fn a_robot_only_acts_for_the_task_the_player_saw() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let mut south = connect(addr, "t/south/ws").await;
    let ask = |task| Action::ActForMe { task, on: true };
    // A request with no robot must not take away South's turn.
    send(&mut south, &ask(RobotTask::Bid(3))).await;
    send(&mut south, &Action::Name("Bidder".to_string())).await;
    assert!(page_with(&mut south, ">Bidder<").await.contains("data-my-turn"));
    // South is still to act, so only South receives a page on connection.
    let (robot, _) = tokio_tungstenite::connect_async(ws_url(addr, "t/south/robot/ws")).await.unwrap();
    page_with(&mut south, " data-robots").await;

    {
        let mut g = game.write().await;
        g.bids = vec![Bid::NT(1), Bid::Pass, Bid::Pass, Bid::Pass];
        g.start_play();
    }
    send(&mut south, &ask(RobotTask::Bid(3))).await;
    send(&mut south, &ask(RobotTask::Play(2))).await;
    send(&mut south, &Action::Name("Declarer".to_string())).await;
    let page = page_with(&mut south, ">Declarer<").await;
    assert!(page.contains(r#"data-act-for-me="Play for me""#));
    assert!(!first_table(addr, "/t/north", "").await.contains("data-act-for-me"));

    // West is thinking about the opening lead.
    assert!(eventually(&game, |g| g.connections[Seat::North].is_none()).await);
    let asked = game.read().await.robot_asked;
    send(&mut south, &ask(RobotTask::Play(3))).await;
    page_with(&mut south, "Stop playing for me").await;
    assert_eq!(game.read().await.robot_asked, asked);
    drop(robot);
    page_with(&mut south, r#"data-act-for-me="Play for me""#).await;
    assert!(game.read().await.connections[Seat::South].as_ref().unwrap().act_for_me.is_none());
}

#[tokio::test]
async fn declarer_claims_and_the_defenders_see_every_hand() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    west_to_play_last(&game).await;
    let mut south = connect(addr, "t/south/ws").await;
    let mut west = tokio_tungstenite::connect_async(ws_url(addr, "t/west/ws")).await.unwrap().0;
    let south_hand = game.read().await.hands[Seat::South];
    assert!(game.read().await.playable_cards(Seat::South, Seat::West).hand.is_empty());

    // A defender may not claim, and South, declarer, may.
    assert!(!page_with(&mut west, "Us 0").await.contains("data-may-claim"));
    send(&mut west, &Action::Claim).await;
    handled(&mut west).await;
    assert!(!game.read().await.claimed);
    assert!(page_with(&mut south, "Us 0").await.contains("data-may-claim"));
    send(&mut south, &Action::Claim).await;
    page_with(&mut west, "Claimed").await;
    assert!(!page_with(&mut south, "Claimed").await.contains("data-may-claim"));
    let last = game.read().await.last_action;
    send(&mut south, &Action::Claim).await;
    handled(&mut south).await;
    assert_eq!(game.read().await.last_action, last);
    // The defenders see every hand, and declarer and dummy still see only
    // their own.
    let g = game.read().await;
    assert_eq!(g.playable_cards(Seat::South, Seat::West).hand, south_hand);
    for defender in [Seat::West, Seat::East] {
        assert!(Seat::ALL.iter().all(|&seat| g.hand_visible_to(seat, defender)));
    }
    for player in [Seat::South, Seat::North] {
        assert!(!g.hand_visible_to(Seat::West, player) && !g.hand_visible_to(Seat::East, player));
    }
}

/// The server sends each player what they see of the table, for their page
/// to draw, which holds no hand that they may not see.
#[tokio::test]
async fn a_player_is_sent_only_the_hands_they_see() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    let hands = game.read().await.hands;
    let mut south = connect(addr, "t/south/ws").await;
    send(&mut south, &Action::Bid(Seat::South, Bid::Pass)).await;
    let message = recv(&mut south).await;
    let text = message.to_text().unwrap();
    assert!(text.starts_with(TABLE), "{text}");
    let view: serde_json::Value = serde_json::from_str(text).unwrap();
    let seen: GameState<()> = serde_json::from_value(view["table"]["game"].clone()).unwrap();
    assert_eq!(seen.bids, vec![Bid::Pass]);
    assert_eq!(seen.hands[Seat::South], hands[Seat::South]);
    for seat in [Seat::West, Seat::North, Seat::East] {
        assert_eq!(seen.hands[seat], Cards::EMPTY);
        assert_eq!(seen.original_hands[seat], Cards::EMPTY);
    }
}

#[tokio::test]
async fn a_page_says_whether_anyone_else_is_sitting() {
    let (addr, app) = serve().await;
    let game = table(&app, "t");
    // Alone at a table, a player whose browser uses robots gets them.
    let page = first_table(addr, "/t/south", "").await;
    assert!(!page.contains(" data-others-seated data-act-for-me"));
    let _south = connect(addr, "t/south/ws").await;
    assert!(eventually(&game, |g| !g.names[Seat::South].not_human()).await);
    // Someone who joins South doesn't start robots of their own.
    let page = first_table(addr, "/t/north", "").await;
    assert!(page.contains(" data-others-seated data-act-for-me"));
}
