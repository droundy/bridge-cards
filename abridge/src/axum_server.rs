//! The routes of the site, and serving them, with the certificate for
//! `--domain` obtained and renewed by `rustls-acme`.

use super::relay::{self, Relay, RelayConfig};
use crate::preferences::{Cookie, Preferences};
use super::{
    clean_tables, random_name, ws_connected, Index, Lobby, PlayerPage, Room, TableMap,
    TableToJoin,
};
use axum::extract::ws::WebSocketUpgrade;
use axum::extract::{Path, RawQuery, State};
use axum::http::{header, HeaderMap, HeaderValue, StatusCode};
use axum::response::{Html, IntoResponse, Response};
use axum::routing::get;
use axum::Router;
use axum_extra::extract::CookieJar;
use display_as::{display, DisplayAs, HTML};
use futures::StreamExt;
use bridge_game::Seat;
use rustls_acme::caches::DirCache;
use rustls_acme::AcmeConfig;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::net::{IpAddr, Ipv4Addr, SocketAddr};
use std::path::PathBuf;
use std::sync::{Arc, OnceLock};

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
    lobby: Lobby,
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
        .route("/bridge_player.js", get(bridge_player_js))
        .route("/bridge_player_bg.wasm", get(bridge_player_bg_wasm))
        .route("/compare-worker.js", get(compare_worker_js))
        .route("/table-worker.js", get(table_worker_js))
        .route("/video.js", get(video_js))
        .route("/robot-worker.js", get(robot_worker_js))
        .route("/avatars/{theme}/{file}", get(avatar))
        .route("/booklet/{system}", get(booklet))
        .route("/new", get(new_table))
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

/// Each system's booklet by its slug, written by the build script
/// (`build.rs`), in the order of `BiddingSystem::ALL`.
static BOOKLETS: [(&str, &str); bridge_game::BiddingSystem::ALL.len()] =
    include!(concat!(env!("OUT_DIR"), "/booklets.rs"));

/// The booklet on the bidding system that `system` names, in the colours the
/// player chose, light or dark, if they chose.
async fn booklet(
    Path(system): Path<String>,
    jar: CookieJar,
) -> Result<Html<std::borrow::Cow<'static, str>>, NotFound> {
    let (_, page) = BOOKLETS.iter().find(|(slug, _)| *slug == system).ok_or(NotFound)?;
    let scheme = Preferences::from_cookies(&jar).scheme;
    if scheme == bridge_game::Scheme::System {
        return Ok(Html((*page).into()));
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

async fn bridge_player_js(request: HeaderMap) -> Response {
    static TAG: OnceLock<String> = OnceLock::new();
    let file = include_bytes!("../../bridge-player/pkg/bridge_player.js");
    built_in(&request, "text/javascript", file, &TAG)
}

async fn bridge_player_bg_wasm(request: HeaderMap) -> Response {
    static TAG: OnceLock<String> = OnceLock::new();
    let file = include_bytes!("../../bridge-player/pkg/bridge_player_bg.wasm");
    built_in(&request, "application/wasm", file, &TAG)
}

async fn compare_worker_js(request: HeaderMap) -> Response {
    static TAG: OnceLock<String> = OnceLock::new();
    let file = include_bytes!("compare-worker.js");
    built_in(&request, "text/javascript", file, &TAG)
}

async fn table_worker_js(request: HeaderMap) -> Response {
    static TAG: OnceLock<String> = OnceLock::new();
    let file = include_bytes!("table-worker.js");
    built_in(&request, "text/javascript", file, &TAG)
}

async fn video_js(request: HeaderMap) -> Response {
    static TAG: OnceLock<String> = OnceLock::new();
    let file = include_bytes!("video.js");
    built_in(&request, "text/javascript", file, &TAG)
}

/// The pictures of a set of the personas (`bridge_game::THEMES`), one of
/// which each player chooses for how the robots look to them.
pub(crate) struct AvatarTheme {
    /// What its folder and its addresses call it.
    pub(crate) slug: &'static str,
    /// The picture of each persona, by its file name
    /// (`bridge_game::Persona::file_name`).
    pub(crate) avatars: [(&'static str, &'static [u8]); PERSONAS],
}

/// How many personas there are, each with a picture in every theme.
const PERSONAS: usize = 13;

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
        avatars: avatars!("people"),
    },
    AvatarTheme {
        slug: "cats",
        avatars: avatars!("cats"),
    },
    AvatarTheme {
        slug: "chibi",
        avatars: avatars!("chibi"),
    },
    AvatarTheme {
        slug: "beasts",
        avatars: avatars!("beasts"),
    },
    AvatarTheme {
        slug: "fairies",
        avatars: avatars!("fairies"),
    },
    AvatarTheme {
        slug: "merfolk",
        avatars: avatars!("merfolk"),
    },
    AvatarTheme {
        slug: "elves",
        avatars: avatars!("elves"),
    },
    AvatarTheme {
        slug: "dragons",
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

/// The tables that are open right now, with the lobby's version, read first, so that a
/// change made while the list is being made brings the next list at once.
async fn room(app: &AppState) -> Room {
    let version = app.lobby.version();
    // Don't hold the map's lock while waiting for the tables'.
    let games = app
        .tables
        .0
        .iter()
        .map(|t| (t.key().clone(), Arc::clone(t.value())))
        .collect::<Vec<_>>();
    let mut room = Room { version, tables: Vec::new() };
    for (name, game) in games {
        room.tables
            .push(TableToJoin::new(name, &*game.read().await));
    }
    room
}

async fn index(State(app): State<AppState>, jar: CookieJar, RawQuery(query): RawQuery) -> Response {
    // The lobby asks for the list after the version it has.  Any other
    // query, as on a shared link, is the whole page.
    let seen = match query.as_deref() {
        // A lobby from before versions, should one still be polling, waits
        // for the next change rather than asking again at once.
        Some("update=true") => Some(app.lobby.version()),
        query => query.and_then(|q| q.strip_prefix("since=")?.parse().ok()),
    };
    let Some(seen) = seen else {
        let scheme = Preferences::from_cookies(&jar).scheme;
        return Page(Index { scheme, room: room(&app).await }).into_response();
    };
    app.lobby.changed_since(seen).await;
    Page(room(&app).await).into_response()
}

/// The page is just a shell. Only a connected websocket takes a seat,
/// so fetching a link cannot rename a player or fill an empty place.
async fn table_seat(Path((_, seat)): Path<(String, String)>, jar: CookieJar) -> Result<Response, NotFound> {
    let seat = parse_seat(&seat)?;
    let scheme = Preferences::from_cookies(&jar).scheme;
    Ok(Page(PlayerPage { seat, scheme }).into_response())
}

async fn new_table(State(app): State<AppState>) -> Response {
    loop {
        let name = random_name();
        if app.tables.get(&name).is_none() {
            let seat = Seat::from(rand::random::<usize>());
            return redirect_to(&[&name, seat.long_name()]);
        }
    }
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
    new_table(State(app)).await
}

async fn table_random_seat(State(app): State<AppState>, Path(table): Path<String>) -> Response {
    // Following a link does not deal a board. Until the first socket
    // takes a seat, all four are available.
    let game = app.tables.get(&table).map(|g| Arc::clone(&g));
    let seat = match game {
        Some(game) => game.read().await.randomseat(),
        None => Some(Seat::from(rand::random::<usize>())),
    };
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
    let preferences = Preferences::from_cookies(&jar);
    Ok(ws.on_upgrade(move |socket| async move {
        let game = app.tables.join(&table).await;
        ws_connected(Some(seat), preferences, None, socket, game, app.lobby, app.relay).await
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
    let cast = query.as_deref().and_then(|query| query.strip_prefix("cast=")?.parse().ok()).unwrap_or_else(rand::random);
    Ok(ws.on_upgrade(move |socket| async move {
        let game = app.tables.join(&table).await;
        ws_connected(None, Preferences::default(), Some(cast), socket, game, app.lobby, app.relay).await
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
    let lobby = Lobby::default();
    let tables = TableMap::default();
    tokio::spawn(clean_tables(tables.clone(), lobby.clone()));
    let app = router(AppState {
        tables,
        lobby,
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
