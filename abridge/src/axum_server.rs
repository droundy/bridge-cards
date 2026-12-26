//! The routes of the site, and serving them, with the certificate for
//! `--domain` obtained and renewed by `rustls-acme`.

use super::relay::{self, Relay, RelayConfig};
use crate::preferences::Preferences;
use super::{
    clean_tables, random_name, ws_connected, Index, Player, PlayerPage, Room, TableMap,
    TableToJoin,
};
use axum::extract::ws::WebSocketUpgrade;
use axum::extract::{Path, RawQuery, State};
use axum::http::{header, HeaderMap, HeaderValue, StatusCode};
use axum::response::{Html, IntoResponse, Response};
use axum::routing::get;
use axum::Router;
use axum_extra::extract::CookieJar;
use display_as::{display, format_as, DisplayAs, HTML};
use futures::StreamExt;
use robot::{PlayerName, Seat};
use rustls_acme::caches::DirCache;
use rustls_acme::AcmeConfig;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::net::{IpAddr, Ipv4Addr, SocketAddr};
use std::path::PathBuf;
use std::sync::{Arc, OnceLock};
use tokio::sync::broadcast::Sender;

/// The configuration for running the server
#[derive(clap::Parser)]
pub struct Config {
    /// The domain to serve over https, using a certificate from let's encrypt.
    /// This serves https on port 443, and redirects port 80 to it.
    #[arg(long, requires = "email")]
    domain: Option<String>,
    /// The email associated with the domain
    #[arg(long)]
    email: Option<String>,
    /// Get the certificate from let's encrypt's staging server, which browsers
    /// do not trust, but which has generous rate limits for testing.
    #[arg(long)]
    staging: bool,
    /// Where to keep the certificate and account key, so that they survive a
    /// restart.  Let's encrypt limits how often we may ask for a certificate.
    #[arg(long, default_value = "acme-cache")]
    cache_dir: PathBuf,
    /// The port (if not using a domain)
    #[arg(long, default_value = "8087")]
    port: u16,
    /// The address to listen on
    #[arg(long, default_value_t = IpAddr::V4(Ipv4Addr::UNSPECIFIED))]
    bind: IpAddr,
    /// The address that the relay for video is reached at.  With `--domain`
    /// it is the domain's address; without either there is no relay, and
    /// video works only between browsers that can reach each other.  Giving
    /// a private address lets the relay send to private addresses, which is
    /// for trying it out.
    #[arg(long)]
    relay_ip: Option<Ipv4Addr>,
}

/// The public IPv4 address that `domain` has, if it has one.
async fn public_address(domain: &str) -> Option<Ipv4Addr> {
    let mut found = tokio::net::lookup_host((domain, 0)).await.ok()?;
    found.find_map(|address| match address.ip() {
        IpAddr::V4(ip) if relay::is_public(ip) => Some(ip),
        _ => None,
    })
}

/// Starts the STUN and TURN server for video, if we know where we are.  The
/// game goes on without it.
async fn start_relay(config: &Config) -> Option<Arc<Relay>> {
    let (public_ip, allow_private) = match (config.relay_ip, &config.domain) {
        (Some(ip), _) => (ip, !relay::is_public(ip)),
        (None, Some(domain)) => {
            let Some(ip) = public_address(domain).await else {
                eprintln!("No video relay: {domain} has no public address here; use --relay-ip.");
                return None;
            };
            (ip, false)
        }
        (None, None) => return None,
    };
    let url_host = config
        .domain
        .clone()
        .unwrap_or_else(|| public_ip.to_string());
    let started = Relay::start(RelayConfig {
        bind: config.bind,
        public_ip,
        url_host,
        port: relay::PORT,
        allow_private,
    })
    .await;
    match started {
        Ok(relay) => {
            println!("Relaying video at {public_ip}, UDP port {}", relay::PORT);
            Some(Arc::new(relay))
        }
        Err(e) => {
            eprintln!("No video relay: {e}");
            None
        }
    }
}

#[cfg(test)]
mod tests;

#[derive(Clone)]
struct AppState {
    tables: TableMap,
    table_updates: Sender<()>,
    relay: Option<Arc<Relay>>,
}

/// A page that is rendered as html when it is returned from a handler.
struct Page<T>(T);

impl<T: DisplayAs<HTML> + Sync> IntoResponse for Page<T> {
    fn into_response(self) -> Response {
        display(HTML, &self.0).into_response()
    }
}

/// The path on this site to `segments`, each percent-encoded, since a table's
/// name can be anything.  No segments are the home page.  Every link to a
/// table is written by this, so that a name such as `javascript:alert(1)//`
/// or `who? me#1` is a path on this site and not a script or a query.
pub(crate) fn path(segments: &[&str]) -> String {
    use percent_encoding::{utf8_percent_encode, NON_ALPHANUMERIC};
    let mut path = String::new();
    for s in segments {
        path.push('/');
        path.extend(utf8_percent_encode(s, NON_ALPHANUMERIC));
    }
    if path.is_empty() {
        path.push('/');
    }
    path
}

/// Redirect (temporarily) to the path on this site to `segments` (see
/// [`path`]).
fn redirect_to(segments: &[&str]) -> Response {
    let location =
        HeaderValue::try_from(path(segments)).expect("a percent-encoded path is a valid header");
    (
        StatusCode::TEMPORARY_REDIRECT,
        [(header::LOCATION, location)],
    )
        .into_response()
}

/// The response when a path doesn't name anything: a page that links back to
/// the home page.
struct NotFound;

impl IntoResponse for NotFound {
    fn into_response(self) -> Response {
        const PAGE: &str = r#"<!DOCTYPE html>
<html>

<head>
    <title>Not found</title>
    <link rel="stylesheet" href="/style.css">
    <meta name="viewport" content="width=device-width, initial-scale=1">
</head>

<body>
    <p>There is nothing here.</p>
    <p><a href="/">Back to the home page</a></p>
</body>

</html>
"#;
        (StatusCode::NOT_FOUND, Html(PAGE)).into_response()
    }
}

/// The seat that `/<table>/<seat>` names.
fn parse_seat(seat: &str) -> Result<Seat, NotFound> {
    seat.parse().map_err(|_| NotFound)
}

fn router(app: AppState) -> Router {
    Router::new()
        .route("/", get(index))
        .route("/index.html", get(index))
        .route("/style.css", get(style_css))
        .route("/your-play.mp3", get(audio))
        .route("/robot.js", get(robot_js))
        .route("/robot_bg.wasm", get(robot_bg_wasm))
        .route("/compare-worker.js", get(compare_worker_js))
        .route("/video.js", get(video_js))
        .route("/robot-worker.js", get(robot_worker_js))
        .route("/avatars/{theme}/{file}", get(avatar))
        .route("/booklet/{system}", get(booklet))
        .route("/random", get(random_seat))
        .route("/{table}/random", get(table_random_seat))
        .route("/{table}/{seat}", get(table_seat))
        .route("/{table}/{seat}/ws", get(table_sock))
        .route("/{table}/{seat}/robot/ws", get(table_robot_sock))
        // Show the list of tables for any other path, as the site always has.
        .fallback(get(index))
        .with_state(app)
}

async fn style_css() -> impl IntoResponse {
    (
        [(header::CONTENT_TYPE, "text/css")],
        include_str!("style.css"),
    )
}

/// The booklet on the bidding system that `system` names.  It is written from
/// the system's table the first time someone asks for it, and kept.  Writing
/// it takes about a second, so that is done off the threads that serve pages.
/// It is shown in the colours the player chose, light or dark, if they chose.
async fn booklet(
    Path(system): Path<String>,
    jar: CookieJar,
) -> Result<Html<std::borrow::Cow<'static, str>>, NotFound> {
    const SYSTEMS: [robot::BiddingSystem; robot::BiddingSystem::ALL.len()] =
        robot::BiddingSystem::ALL;
    static PAGES: [OnceLock<String>; SYSTEMS.len()] = [const { OnceLock::new() }; SYSTEMS.len()];
    let which = SYSTEMS
        .iter()
        .position(|s| s.slug() == system)
        .ok_or(NotFound)?;
    let write = move || {
        PAGES[which]
            .get_or_init(|| format_as!(HTML, robot::Booklet::new(SYSTEMS[which])).into_string())
            .as_str()
    };
    let page = tokio::task::spawn_blocking(write)
        .await
        .expect("the booklet could not be written");
    let scheme = Preferences::from_cookies(&jar).scheme;
    if scheme == crate::preferences::Scheme::System {
        return Ok(Html(page.into()));
    }
    let marked = format!(r#"<html lang="en" data-scheme="{}">"#, scheme.slug());
    Ok(Html(page.replacen(r#"<html lang="en">"#, &marked, 1).into()))
}

async fn audio() -> impl IntoResponse {
    (
        [(header::CONTENT_TYPE, "audio/mpeg")],
        include_bytes!("your-play.mp3").as_slice(),
    )
}

/// A file built into the server that a browser keeps, and asks each time only
/// whether it has changed, so that it is sent once to a player and again only
/// after a new server is deployed.  `tag` is where its entity tag is kept.
fn built_in(
    request: &HeaderMap,
    content_type: &'static str,
    file: &'static [u8],
    tag: &'static OnceLock<String>,
) -> Response {
    let tag = tag.get_or_init(|| {
        let mut hasher = DefaultHasher::new();
        file.hash(&mut hasher);
        format!("\"{:016x}\"", hasher.finish())
    });
    let headers = [
        (header::CONTENT_TYPE, content_type),
        (header::CACHE_CONTROL, "no-cache"),
        (header::ETAG, tag.as_str()),
    ];
    // The tag is quoted, so it can be looked for in a list of tags.
    let kept = request
        .get(header::IF_NONE_MATCH)
        .and_then(|value| value.to_str().ok())
        .is_some_and(|value| value.contains(tag.as_str()));
    if kept {
        (StatusCode::NOT_MODIFIED, headers).into_response()
    } else {
        (headers, file).into_response()
    }
}

async fn robot_js(request: HeaderMap) -> Response {
    static TAG: OnceLock<String> = OnceLock::new();
    let file = include_bytes!("../../robot/pkg/robot.js");
    built_in(&request, "text/javascript", file, &TAG)
}

async fn robot_bg_wasm(request: HeaderMap) -> Response {
    static TAG: OnceLock<String> = OnceLock::new();
    let file = include_bytes!("../../robot/pkg/robot_bg.wasm");
    built_in(&request, "application/wasm", file, &TAG)
}

async fn compare_worker_js(request: HeaderMap) -> Response {
    static TAG: OnceLock<String> = OnceLock::new();
    let file = include_bytes!("compare-worker.js");
    built_in(&request, "text/javascript", file, &TAG)
}

async fn video_js(request: HeaderMap) -> Response {
    static TAG: OnceLock<String> = OnceLock::new();
    let file = include_bytes!("video.js");
    built_in(&request, "text/javascript", file, &TAG)
}

/// A set of pictures of the personas, one of which each player chooses for
/// how the robots look to them.
pub(crate) struct AvatarTheme {
    /// What its folder and its addresses call it.
    pub(crate) slug: &'static str,
    /// What the player chooses it by.
    pub(crate) name: &'static str,
    /// The picture of each persona, by its file name
    /// (`robot::Persona::file_name`).
    pub(crate) avatars: [(&'static str, &'static [u8]); PERSONAS],
}

/// How many personas there are, each with a picture in every theme.
const PERSONAS: usize = 13;

impl AvatarTheme {
    /// The theme that `slug` names, if there is one.
    pub(crate) fn named(slug: &str) -> Option<&'static AvatarTheme> {
        AVATAR_THEMES.iter().find(|t| t.slug == slug)
    }
}

/// The pictures of every persona in the folder `avatars/{theme}`.
macro_rules! avatars {
    ($theme:literal) => {
        [
            ("breezy_bea", include_bytes!(concat!("avatars/", $theme, "/breezy_bea.webp")).as_slice()),
            ("careful_clara", include_bytes!(concat!("avatars/", $theme, "/careful_clara.webp")).as_slice()),
            ("daring_dana", include_bytes!(concat!("avatars/", $theme, "/daring_dana.webp")).as_slice()),
            ("frugal_fred", include_bytes!(concat!("avatars/", $theme, "/frugal_fred.webp")).as_slice()),
            ("hopeful_hank", include_bytes!(concat!("avatars/", $theme, "/hopeful_hank.webp")).as_slice()),
            ("notrump_nate", include_bytes!(concat!("avatars/", $theme, "/notrump_nate.webp")).as_slice()),
            ("perfect_percy", include_bytes!(concat!("avatars/", $theme, "/perfect_percy.webp")).as_slice()),
            ("reckless_rex", include_bytes!(concat!("avatars/", $theme, "/reckless_rex.webp")).as_slice()),
            ("steady_stella", include_bytes!(concat!("avatars/", $theme, "/steady_stella.webp")).as_slice()),
            ("suit_shy_sid", include_bytes!(concat!("avatars/", $theme, "/suit_shy_sid.webp")).as_slice()),
            ("timid_tim", include_bytes!(concat!("avatars/", $theme, "/timid_tim.webp")).as_slice()),
            ("trumpeting_trudy", include_bytes!(concat!("avatars/", $theme, "/trumpeting_trudy.webp")).as_slice()),
            ("wary_wanda", include_bytes!(concat!("avatars/", $theme, "/wary_wanda.webp")).as_slice()),
        ]
    };
}

/// The themes the players can choose from, the first being the one that they
/// see until they choose.
pub(crate) static AVATAR_THEMES: [AvatarTheme; 8] = [
    AvatarTheme {
        slug: "people",
        name: "People",
        avatars: avatars!("people"),
    },
    AvatarTheme {
        slug: "cats",
        name: "Cats",
        avatars: avatars!("cats"),
    },
    AvatarTheme {
        slug: "chibi",
        name: "Chibi cats",
        avatars: avatars!("chibi"),
    },
    AvatarTheme {
        slug: "beasts",
        name: "Fabulous beasts",
        avatars: avatars!("beasts"),
    },
    AvatarTheme {
        slug: "fairies",
        name: "Fairies",
        avatars: avatars!("fairies"),
    },
    AvatarTheme {
        slug: "merfolk",
        name: "Merfolk",
        avatars: avatars!("merfolk"),
    },
    AvatarTheme {
        slug: "elves",
        name: "Elves",
        avatars: avatars!("elves"),
    },
    AvatarTheme {
        slug: "dragons",
        name: "Dragons",
        avatars: avatars!("dragons"),
    },
];

/// The picture of a persona in `theme`, `file` being its file name and
/// ".webp".
async fn avatar(Path((theme, file)): Path<(String, String)>, request: HeaderMap) -> Response {
    static TAGS: [[OnceLock<String>; PERSONAS]; AVATAR_THEMES.len()] =
        [const { [const { OnceLock::new() }; PERSONAS] }; AVATAR_THEMES.len()];
    let name = file.strip_suffix(".webp");
    let Some(t) = AVATAR_THEMES.iter().position(|t| t.slug == theme) else {
        return StatusCode::NOT_FOUND.into_response();
    };
    let avatars = &AVATAR_THEMES[t].avatars;
    match avatars.iter().position(|&(avatar, _)| Some(avatar) == name) {
        Some(i) => built_in(&request, "image/webp", avatars[i].1, &TAGS[t][i]),
        None => StatusCode::NOT_FOUND.into_response(),
    }
}

async fn robot_worker_js(request: HeaderMap) -> Response {
    static TAG: OnceLock<String> = OnceLock::new();
    let file = include_bytes!("robot-worker.js");
    built_in(&request, "text/javascript", file, &TAG)
}

/// The tables that are open right now.
async fn room(tables: &TableMap) -> Room {
    // Don't hold the map's lock while waiting for the tables'.
    let games = tables
        .0
        .iter()
        .map(|t| (t.key().clone(), Arc::clone(t.value())))
        .collect::<Vec<_>>();
    let mut room = Room { tables: Vec::new() };
    for (name, game) in games {
        room.tables
            .push(TableToJoin::new(name, &*game.read().await));
    }
    room
}

async fn index(State(app): State<AppState>, RawQuery(query): RawQuery) -> Response {
    if query.as_deref().is_none_or(str::is_empty) {
        Page(Index {
            room: room(&app.tables).await,
        })
        .into_response()
    } else {
        // The page asks for this to learn about the next change to a table.
        println!("Someone is long polling");
        app.table_updates.subscribe().recv().await.ok();
        println!("Got a change.");
        Page(room(&app.tables).await).into_response()
    }
}

async fn table_seat(
    State(app): State<AppState>,
    Path((table, seat)): Path<(String, String)>,
    jar: CookieJar,
) -> Result<Response, NotFound> {
    let seat = parse_seat(&seat)?;
    let game = Arc::clone(&app.tables.entry(table));
    let mut g = game.write().await;
    g.touch();
    let preferences = Preferences::from_cookies(&jar);
    g.names[seat] = PlayerName::Human(preferences.name.clone().unwrap_or_else(random_name));
    // Render while `g` is held, since the page borrows from it.
    let page = PlayerPage(Player {
        seat,
        game: &g,
        preferences: &preferences,
    });
    Ok(Page(page).into_response())
}

async fn random_seat(State(app): State<AppState>) -> Response {
    let games = app
        .tables
        .0
        .iter()
        .map(|t| (t.key().clone(), Arc::clone(t.value())))
        .collect::<Vec<_>>();
    for (name, game) in games {
        if let Some(seat) = game.read().await.randomseat() {
            return redirect_to(&[&name, seat.long_name()]);
        }
    }
    redirect_to(&[&random_name(), "random"])
}

async fn table_random_seat(State(app): State<AppState>, Path(table): Path<String>) -> Response {
    println!("random sitting in {table}");
    let game = Arc::clone(&app.tables.entry(table.clone()));
    let seat = game.read().await.randomseat();
    match seat {
        Some(seat) => redirect_to(&[&table, seat.long_name()]),
        None => redirect_to(&[]),
    }
}

async fn table_sock(
    State(app): State<AppState>,
    Path((table, seat)): Path<(String, String)>,
    jar: CookieJar,
    ws: WebSocketUpgrade,
) -> Result<Response, NotFound> {
    let seat = parse_seat(&seat)?;
    let game = Arc::clone(&app.tables.entry(table));
    let preferences = Preferences::from_cookies(&jar);
    Ok(ws.on_upgrade(move |socket| {
        ws_connected(Some(seat), preferences, None, socket, game, app.table_updates, app.relay)
    }))
}

/// The robot tab's websocket.  Its query, `cast=N`, says which personas its
/// robots are, and is the same until the robots are turned off; without one
/// they are drawn at random.
async fn table_robot_sock(
    State(app): State<AppState>,
    Path((table, seat)): Path<(String, String)>,
    RawQuery(query): RawQuery,
    ws: WebSocketUpgrade,
) -> Result<Response, NotFound> {
    parse_seat(&seat)?;
    let game = Arc::clone(&app.tables.entry(table));
    let cast = query.as_deref().and_then(|query| query.strip_prefix("cast=")?.parse().ok()).unwrap_or_else(rand::random);
    Ok(ws.on_upgrade(move |socket| {
        ws_connected(None, Preferences::default(), Some(cast), socket, game, app.table_updates, app.relay)
    }))
}

/// Sends everything on port 80 to the same path on `domain` over https.
async fn redirect_to_https(domain: String, bind: IpAddr) {
    let app = Router::new().fallback(move |uri: axum::http::Uri| async move {
        let path = uri.path_and_query().map_or("/", |p| p.as_str());
        axum::response::Redirect::permanent(&format!("https://{domain}{path}"))
    });
    let listener = match tokio::net::TcpListener::bind((bind, 80)).await {
        Ok(l) => l,
        Err(e) => return eprintln!("Unable to serve redirects on port 80: {e}"),
    };
    println!("Redirecting port 80 to https");
    if let Err(e) = axum::serve(listener, app).await {
        eprintln!("The server on port 80 failed: {e}");
    }
}

pub async fn serve_abridge(config: Config) {
    let (table_updates, _) = tokio::sync::broadcast::channel::<()>(1);
    let tables = TableMap::default();
    tokio::spawn(clean_tables(tables.clone()));
    let app = router(AppState {
        tables,
        table_updates,
        relay: start_relay(&config).await,
    });

    let Some(domain) = config.domain else {
        let listener = tokio::net::TcpListener::bind((config.bind, config.port))
            .await
            .expect("unable to listen");
        axum::serve(listener, app).await.unwrap();
        return;
    };

    let email = config.email.expect("clap requires an email with a domain");
    println!(
        "Using let's encrypt{} for {domain}...",
        if config.staging { " staging" } else { "" }
    );
    let mut acme = AcmeConfig::new([&domain])
        .contact_push(format!("mailto:{email}"))
        .cache(DirCache::new(config.cache_dir))
        .directory_lets_encrypt(!config.staging)
        .state();
    let acceptor = acme.axum_acceptor(acme.default_rustls_config());
    // The certificate is obtained and renewed as this stream is polled.  The
    // certificates are validated on port 443 itself (TLS-ALPN-01), and the
    // acceptor answers those requests without bothering the site.
    tokio::spawn(async move {
        while let Some(event) = acme.next().await {
            match event {
                Ok(ok) => println!("acme event: {ok:?}"),
                Err(err) => eprintln!("acme error: {err:?}"),
            }
        }
    });
    tokio::spawn(redirect_to_https(domain, config.bind));

    axum_server::bind(SocketAddr::new(config.bind, 443))
        .acceptor(acceptor)
        .serve(app.into_make_service())
        .await
        .unwrap();
}
