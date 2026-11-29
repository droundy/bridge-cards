//! A seat of a team in the fast-training contest, played on abridge's own
//! page.
//!
//! ```text
//! contest-seat-page DIR ROLE [--port 8090] [--host 127.0.0.1] [--name You]
//! ```
//!
//! serves `http://HOST:PORT/`, which shows the game that `contest-seat` writes
//! to `DIR/ROLE/game.json` as abridge's player page does, and writes the card
//! clicked to `DIR/ROLE/answer.txt`.  ROLE is `declarer`, `left` or `right`.
//! The team's other seats are named "Partner" and the other side's "big".
//! `--host 0.0.0.0` lets a phone on the same network play, if the firewall
//! lets the port in.

use axum::extract::State;
use axum::http::header;
use axum::response::{Html, IntoResponse};
use axum::routing::{get, post};
use axum::Router;
use clap::Parser;
use display_as::{format_as, HTML};
use robot::{Action, GameState, PlayerName, Seat};
use std::path::PathBuf;
use std::sync::{Arc, Mutex};

#[derive(Parser)]
struct Args {
    /// The directory that `contest-seat` was given.
    dir: PathBuf,
    /// `declarer`, `left` or `right`.
    role: String,
    #[arg(long, default_value_t = 8090)]
    port: u16,
    #[arg(long, default_value = "127.0.0.1")]
    host: String,
    /// The player's name, as the page shows it.
    #[arg(long, default_value = "You")]
    name: String,
}

/// What the page remembers between questions.
#[derive(Default)]
struct Seen {
    /// The question last answered, as `game.json` gave it.
    answered: String,
    /// Who answered, and that game after the card was played, shown until
    /// the next question.
    after: Option<(Seat, GameState<()>)>,
    /// Whether the player asked abridge to count the cards played.
    count_for_me: bool,
}

#[derive(Clone)]
struct Page {
    dir: PathBuf,
    here: PathBuf,
    name: String,
    seen: Arc<Mutex<Seen>>,
}

impl Page {
    /// The question waiting for an answer: its text and its game.
    fn question(&self) -> Option<(String, GameState<()>)> {
        if self.here.join("answer.txt").exists() {
            return None;
        }
        let text = std::fs::read_to_string(self.here.join("game.json")).ok()?;
        let game = serde_json::from_str(&text).ok()?;
        Some((text, game))
    }

    /// Names the seats as `viewer` sees them.
    fn name(&self, viewer: Seat, game: &mut GameState<()>) {
        for seat in [Seat::South, Seat::West, Seat::North, Seat::East] {
            game.names[seat] = if seat == viewer {
                PlayerName::Human(self.name.clone())
            } else if seat == viewer + 2 {
                PlayerName::Human("Partner".to_string())
            } else {
                PlayerName::Robot("big".to_string())
            };
        }
    }
}

async fn page() -> Html<&'static str> {
    Html(PAGE)
}

async fn main_html(State(seat): State<Page>) -> Html<String> {
    let mut seen = seat.seen.lock().unwrap();
    let count = seen.count_for_me;
    if let Some((_, mut game)) = seat.question().filter(|(text, _)| *text != seen.answered) {
        // The seat to play, which for the declarer is also the dummy's turn.
        let viewer = game.turn().unwrap();
        seat.name(viewer, &mut game);
        game.count_for_me[viewer] = count;
        return Html(abridge::seat_html(viewer, &game));
    }
    if seat.dir.join("finished").exists() {
        return Html("<p class=\"waiting\">The games are over.  Thank you!</p>".to_string());
    }
    match &mut seen.after {
        Some((viewer, game)) => {
            let viewer = *viewer;
            game.count_for_me[viewer] = count;
            Html(format!(
                "<p class=\"waiting\">Waiting for the other players…</p>{}",
                abridge::seat_html(viewer, game)
            ))
        }
        None => Html("<p class=\"waiting\">Waiting for the deal…</p>".to_string()),
    }
}

async fn action(State(seat): State<Page>, body: String) -> &'static str {
    let Ok(action) = serde_json::from_str::<Action>(&body) else {
        return "?";
    };
    let mut seen = seat.seen.lock().unwrap();
    match action {
        Action::ToggleCountForMe => seen.count_for_me = !seen.count_for_me,
        Action::Play(_, card) => {
            let Some((text, mut game)) = seat.question().filter(|(text, _)| *text != seen.answered)
            else {
                return "no question";
            };
            if !game.could_be_played().contains(card) {
                return "not legal";
            }
            let answer = seat.here.join("answer.txt");
            std::fs::write(
                seat.here.join("answer.tmp"),
                robot::contest::card_text(card),
            )
            .unwrap();
            std::fs::rename(seat.here.join("answer.tmp"), answer).unwrap();
            let viewer = game.turn().unwrap();
            seat.name(viewer, &mut game);
            game.play(card);
            seen.answered = text;
            seen.after = Some((viewer, game));
        }
        _ => {}
    }
    "ok"
}

async fn style_css() -> impl IntoResponse {
    (
        [(header::CONTENT_TYPE, "text/css")],
        include_str!("../style.css"),
    )
}

async fn audio() -> impl IntoResponse {
    (
        [(header::CONTENT_TYPE, "audio/mpeg")],
        include_bytes!("../your-play.mp3").as_slice(),
    )
}

async fn booklet() -> Html<String> {
    let page = tokio::task::spawn_blocking(|| {
        format_as!(HTML, robot::Booklet::new(robot::BiddingSystem::Sayc)).into_string()
    });
    Html(page.await.unwrap())
}

#[tokio::main]
async fn main() {
    let args = Args::parse();
    let here = args.dir.join(&args.role);
    std::fs::create_dir_all(&here).unwrap();
    let seat = Page {
        dir: args.dir.clone(),
        here,
        name: args.name,
        seen: Default::default(),
    };
    let app = Router::new()
        .route("/", get(page))
        .route("/main", get(main_html))
        .route("/action", post(action))
        .route("/style.css", get(style_css))
        .route("/your-play.mp3", get(audio))
        .route("/booklet/{system}", get(booklet))
        .with_state(seat);
    let listener = tokio::net::TcpListener::bind((args.host.as_str(), args.port))
        .await
        .unwrap();
    let shown = match args.host.as_str() {
        "127.0.0.1" => "localhost",
        "0.0.0.0" => "THIS-MACHINE'S-ADDRESS",
        host => host,
    };
    println!(
        "Seat {} of {}: open http://{shown}:{}/",
        args.role,
        args.dir.display(),
        args.port
    );
    axum::serve(listener, app).await.unwrap();
}

/// abridge's player page, with the websocket replaced by asking for the view
/// twice a second and sending actions as posts.
const PAGE: &str = r#"<!DOCTYPE html>
<html>
<head>
    <title>Contest seat</title>
    <link rel="stylesheet" href="/style.css">
    <link rel="preconnect" href="https://fonts.gstatic.com">
    <link href="https://fonts.googleapis.com/css2?family=Roboto&display=swap" rel="stylesheet">
    <meta name="viewport" content="width=device-width, initial-scale=1">
    <style>.waiting { font-style: italic; margin: 0.5em; }</style>
</head>
<script type="text/javascript">
    var open_sections = {};
    document.addEventListener('toggle', function (event) {
        if (event.target.id) {
            open_sections[event.target.id] = event.target.open;
        }
    }, true);
    var shown = null;
    function show(html) {
        if (html == shown) { return; }
        shown = html;
        document.getElementById('main').innerHTML = html;
        for (let section of document.querySelectorAll('details[id]')) {
            section.open = open_sections[section.id] || false;
        }
        document.title = html.includes('class="playable') ? '▶ Your turn' : 'Contest seat';
    }
    async function poll() {
        try {
            let response = await fetch('/main', { cache: 'no-store' });
            show(await response.text());
        } catch (e) {
            show('<p class="waiting">Lost the seat server; trying again…</p>');
        }
        setTimeout(poll, 500);
    }
    async function send_message(action) {
        await fetch('/action', { method: 'POST', body: action });
        shown = null;
        let response = await fetch('/main', { cache: 'no-store' });
        show(await response.text());
    }
    function sendname() {}
</script>
<body onload="poll()">
    <main id="main"><p class="waiting">Connecting…</p></main>
</body>
</html>
"#;
