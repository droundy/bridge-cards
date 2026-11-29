//! A seat of a team in the fast-training contest, played on abridge's own
//! page.
//!
//! ```text
//! contest-seat-page DIR ROLE [--port 8090] [--host 127.0.0.1] [--name You]
//!     [--games FILE]
//! ```
//!
//! serves `http://HOST:PORT/`, which shows the game that `contest-seat` writes
//! to `DIR/ROLE/game.json` as abridge's player page does, and writes the card
//! clicked to `DIR/ROLE/answer.txt`.  ROLE is `declarer`, `left` or `right`.
//! The team's other seats are named "Partner" and the other side's "big".
//!
//! The page shows the cards played since the player's last card one at a
//! time, each when the player asks for the next card with a button.  The last
//! cards of a deal, played after the player's last card, come from `--games`,
//! the file that `contest-referee --games` adds each finished table to.
//!
//! `--host 0.0.0.0` lets a phone on the same network play, if the firewall
//! lets the port in.

use axum::extract::{Query, State};
use axum::http::header;
use axum::response::{Html, IntoResponse, Json};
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
    /// The finished games, from `contest-referee --games`.
    #[arg(long)]
    games: Option<PathBuf>,
}

/// A view that the page shows: the game as `viewer` sees it, with a line
/// above it.
struct Frame {
    viewer: Seat,
    game: GameState<()>,
    banner: &'static str,
}

/// A deal, as the auction and the viewer's cards tell it apart from others.
type DealId = (Vec<robot::Bid>, Seat, bridge_deck::Cards);

/// What the page knows.
#[derive(Default)]
struct Seen {
    /// Every view so far, in order.
    frames: Vec<Frame>,
    /// The question last seen, as `game.json` gave it, and whether it was
    /// answered.
    question: String,
    answered: bool,
    /// The deal of the last frame, and how many cards had been played in it.
    deal: Option<DealId>,
    cards: usize,
    /// Whether the deal of the last frame has been shown to its end.
    ended: bool,
    /// Whether the player asked abridge to count the cards played.
    count_for_me: bool,
    /// Whether the games are over.
    over: bool,
}

#[derive(Clone)]
struct Page {
    dir: PathBuf,
    here: PathBuf,
    name: String,
    games: Option<PathBuf>,
    seen: Arc<Mutex<Seen>>,
}

/// A copy of `game`.
fn copy(game: &GameState<()>) -> GameState<()> {
    serde_json::from_str(&serde_json::to_string(game).unwrap()).unwrap()
}

/// The cards played in `game`, in order.
fn cards_played(game: &GameState<()>) -> Vec<bridge_deck::Card> {
    let mut cards: Vec<_> = game
        .tricks
        .iter()
        .flat_map(|(_, trick)| trick.iter().copied())
        .collect();
    if game.played.len() < 4 {
        cards.extend(&game.played);
    }
    cards
}

/// `game` as it was when the first `count` of its cards had been played.
fn replayed(game: &GameState<()>, count: usize) -> GameState<()> {
    let cards = cards_played(game);
    let mut start = copy(game);
    start.hands = start.original_hands;
    start.played.clear();
    start.tricks.clear();
    start.ns_tricks = 0;
    start.ew_tricks = 0;
    start.hand_done = false;
    start.shown_out = [bridge_deck::Cards::EMPTY; 4].into();
    start.lead = Some(start.find_declarer().unwrap().next());
    for &card in &cards[..count] {
        start.play(card);
    }
    start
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

    /// Adds `game` to the views, as `viewer` sees it.
    fn push(&self, seen: &mut Seen, viewer: Seat, mut game: GameState<()>, banner: &'static str) {
        self.name(viewer, &mut game);
        seen.frames.push(Frame {
            viewer,
            game,
            banner,
        });
    }

    /// Shows the end of the deal of the last frame, from the finished games,
    /// if it is there.
    fn end_the_deal(&self, seen: &mut Seen) {
        let (Some(games), Some(deal)) = (&self.games, seen.deal.clone()) else {
            return;
        };
        if seen.ended {
            return;
        }
        let Ok(text) = std::fs::read_to_string(games) else {
            return;
        };
        let viewer = deal.1;
        let Some(game) = text
            .lines()
            .rev()
            .filter_map(|line| serde_json::from_str::<GameState<()>>(line).ok())
            .find(|g| g.bids == deal.0 && g.original_hands[viewer] == deal.2)
        else {
            return;
        };
        for count in seen.cards + 1..=52 {
            let banner = if count == 52 { "The deal is over." } else { "" };
            self.push(seen, viewer, replayed(&game, count), banner);
        }
        seen.ended = true;
    }

    /// Adds the views since the last frame: the cards played since then, one
    /// at a time, and a question waiting for an answer.
    fn catch_up(&self, seen: &mut Seen) {
        if seen.over {
            return;
        }
        if let Some((text, game)) = self.question() {
            if text == seen.question {
                return;
            }
            // The seat to play, which for the declarer is also the dummy's turn.
            let viewer = game.turn().unwrap();
            let deal = (game.bids.clone(), viewer, game.original_hands[viewer]);
            if seen.deal.as_ref() != Some(&deal) {
                self.end_the_deal(seen);
                seen.deal = Some(deal);
                seen.cards = 0;
                seen.ended = false;
            }
            let count = cards_played(&game).len();
            for k in seen.cards + 1..count {
                self.push(seen, viewer, replayed(&game, k), "");
            }
            self.push(seen, viewer, game, "");
            seen.cards = count;
            seen.question = text;
            seen.answered = false;
        } else if self.dir.join("finished").exists() {
            self.end_the_deal(seen);
            seen.over = true;
        }
    }

    /// The view `k`, as HTML.
    fn html(&self, seen: &mut Seen, k: usize) -> String {
        let count = seen.count_for_me;
        let question =
            k + 1 == seen.frames.len() && !seen.answered && !seen.over && !seen.question.is_empty();
        let frame = &mut seen.frames[k];
        frame.game.count_for_me[frame.viewer] = count;
        let view = abridge::seat_html(frame.viewer, &frame.game);
        // Only the question may be played to.
        let view = if question {
            view
        } else {
            view.replace("class=\"playable cardinhand\"", "class=\"cardinhand\"")
                .replace("onclick=\"send_message('{&quot;Play&quot;", "data-was=\"")
        };
        let banner = if frame.banner.is_empty() {
            String::new()
        } else {
            format!("<p class=\"waiting\">{}</p>", frame.banner)
        };
        format!("{banner}{view}")
    }
}

async fn index() -> Html<&'static str> {
    Html(PAGE)
}

/// The views from `from` on, and the end.
async fn frames(
    State(page): State<Page>,
    Query(query): Query<std::collections::HashMap<String, String>>,
) -> Json<serde_json::Value> {
    let from = query.get("from").and_then(|f| f.parse().ok()).unwrap_or(0);
    let mut seen = page.seen.lock().unwrap();
    page.catch_up(&mut seen);
    if from > seen.frames.len() {
        return Json(serde_json::json!({ "restarted": true }));
    }
    let views: Vec<_> = (from.min(seen.frames.len())..seen.frames.len())
        .map(|k| serde_json::json!({ "html": page.html(&mut seen, k) }))
        .collect();
    let end = if seen.over {
        "<p class=\"waiting\">The games are over.  Thank you!</p>"
    } else {
        ""
    };
    Json(serde_json::json!({ "from": from, "views": views, "over": end }))
}

/// The last view again, as it looks now (after "Count for me", say).
async fn last(State(page): State<Page>) -> Html<String> {
    let mut seen = page.seen.lock().unwrap();
    let k = seen.frames.len().saturating_sub(1);
    Html(if seen.frames.is_empty() {
        String::new()
    } else {
        page.html(&mut seen, k)
    })
}

async fn action(State(page): State<Page>, body: String) -> &'static str {
    let Ok(action) = serde_json::from_str::<Action>(&body) else {
        return "?";
    };
    let mut seen = page.seen.lock().unwrap();
    match action {
        Action::ToggleCountForMe => seen.count_for_me = !seen.count_for_me,
        Action::Play(_, card) => {
            page.catch_up(&mut seen);
            if seen.answered {
                return "no question";
            }
            let Some((_, mut game)) = page.question().filter(|(text, _)| *text == seen.question)
            else {
                return "no question";
            };
            if !game.could_be_played().contains(card) {
                return "not legal";
            }
            std::fs::write(
                page.here.join("answer.tmp"),
                robot::contest::card_text(card),
            )
            .unwrap();
            std::fs::rename(page.here.join("answer.tmp"), page.here.join("answer.txt")).unwrap();
            let viewer = game.turn().unwrap();
            let opening_lead = cards_played(&game).is_empty();
            game.play(card);
            if opening_lead {
                // The dummy, which the question did not show, is not known yet.
                let dummy = game.dummy().unwrap();
                game.hands[dummy] = bridge_deck::Cards::EMPTY;
            }
            seen.answered = true;
            // The deal's last card is shown with the true hands, from the
            // finished games.
            if !game.hand_done {
                seen.cards += 1;
                page.push(&mut seen, viewer, game, "Waiting for the other players…");
            }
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
    let page = Page {
        dir: args.dir.clone(),
        here,
        name: args.name,
        games: args.games,
        seen: Default::default(),
    };
    let app = Router::new()
        .route("/", get(index))
        .route("/frames", get(frames))
        .route("/last", get(last))
        .route("/action", post(action))
        .route("/style.css", get(style_css))
        .route("/your-play.mp3", get(audio))
        .route("/booklet/{system}", get(booklet))
        .with_state(page);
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

/// abridge's player page, with the websocket replaced by asking for new
/// views twice a second, which it shows one at a time when the player asks,
/// and sending actions as posts.
const PAGE: &str = r#"<!DOCTYPE html>
<html>
<head>
    <title>Contest seat</title>
    <link rel="stylesheet" href="/style.css">
    <link rel="preconnect" href="https://fonts.gstatic.com">
    <link href="https://fonts.googleapis.com/css2?family=Roboto&display=swap" rel="stylesheet">
    <meta name="viewport" content="width=device-width, initial-scale=1">
    <style>
        .waiting { font-style: italic; margin: 0.5em; }
        .nextcard { display: block; margin: 0.5em auto; font-size: 1.2em; padding: 0.5em 1em; border-radius: 0.4em; white-space: nowrap; }
    </style>
</head>
<script type="text/javascript">
    var open_sections = {};
    document.addEventListener('toggle', function (event) {
        if (event.target.id) {
            open_sections[event.target.id] = event.target.open;
        }
    }, true);
    // The views not yet shown, the number fetched, and when the view on the
    // page may give way to the next.
    var queue = [], fetched = 0, over_seen = false;
    // The views not yet shown wait for the player to ask for the next card.
    function show(html) {
        document.getElementById('main').innerHTML = html;
        for (let section of document.querySelectorAll('details[id]')) {
            section.open = open_sections[section.id] || false;
        }
        button();
    }
    function button() {
        let old = document.getElementById('nextcard');
        if (old) { old.remove(); }
        let main = document.getElementById('main');
        if (queue.length > 0) {
            let html = '<button id="nextcard" class="nextcard" onclick="next()">Next card ▸</button>';
            let table = main.querySelector('div.table');
            if (table) { table.insertAdjacentHTML('afterend', html); } else { main.insertAdjacentHTML('afterbegin', html); }
            document.title = '▶ Next card';
        } else {
            document.title = main.innerHTML.includes('class="playable') ? '▶ Your turn' : 'Contest seat';
        }
    }
    function next() {
        if (queue.length > 0) { show(queue.shift().html); }
    }
    async function fetch_views() {
        try {
            let response = await fetch('/frames?from=' + fetched, { cache: 'no-store' });
            let got = await response.json();
            if (got.restarted) {
                // The seat's server was started again, and has only the latest view.
                fetched = 0;
                queue = [];
            } else if (got.from == fetched) {
                let first = fetched == 0;
                queue.push(...got.views);
                fetched += got.views.length;
                if (got.over && !over_seen) {
                    over_seen = true;
                    queue.push({ html: got.over });
                }
                if (first && queue.length > 0) {
                    // A page that was just opened starts from the latest view.
                    show(queue.pop().html);
                    queue = [];
                } else if (got.views.length > 0 || got.over) {
                    button();
                }
            }
        } catch (e) {}
    }
    async function poll() {
        await fetch_views();
        setTimeout(poll, 500);
    }
    async function send_message(action) {
        await fetch('/action', { method: 'POST', body: action });
        if (action.includes('Play')) {
            // The player's own card is shown at once.
            await fetch_views();
            next();
        } else {
            let response = await fetch('/last', { cache: 'no-store' });
            if (queue.length == 0) { show(await response.text()); }
        }
    }
    function sendname() {}
</script>
<body onload="poll()">
    <main id="main"><p class="waiting">Waiting for the deal…</p></main>
</body>
</html>
"#;
