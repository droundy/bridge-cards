//! Setting up the video at a table.  The players' browsers send audio and
//! video to each other, and all the server does is say who is in the call and
//! pass along what the browsers tell each other to connect.  It does that over
//! the socket of each player's seat, so that only whoever holds a seat can
//! take part in the call as that seat.  A place in the call lasts only as long
//! as its connection: a socket that closes, or that another takes the seat
//! from, is no longer in the call.  The browsers keep sending to each other for
//! a while, though, so that a player whose socket was replaced is still heard.

use crate::relay::Relay;
use crate::WsSender;
use axum::extract::ws::Message;
use robot::{GameState, PlayerName, Seat};
use serde::Deserialize;
use serde_json::{json, Value};
use std::sync::atomic::{AtomicU64, Ordering};

/// Longer messages than this are not about setting up video.
const LONGEST: usize = 64 * 1024;

/// A connection that is in the call.
#[derive(Debug, Clone)]
pub(crate) struct Session {
    /// New every time anyone joins, and larger than all before it, which the
    /// browsers use to agree which of two of them calls the other.
    id: u64,
    /// The same each time the same browser tab joins, so that a player has to
    /// agree only once to be seen by it.  Nobody else can claim it.
    person: String,
    /// The same when the tab joins again after losing its socket, but not
    /// once it has left the call, so that the others know whether what they
    /// are connected to is still there.  Nobody else can claim it either.
    call: String,
}

/// What a player's page says about video.
#[derive(Debug, Deserialize)]
pub(crate) enum Request {
    /// Join the call.  `secret` and `call` are what the tab alone knows:
    /// `secret` is kept for as long as the tab lasts, and `call` for as long
    /// as the call does.
    Join { secret: String, call: String },
    /// Leave the call.
    Leave,
    /// Pass `data` along to the session `to`.
    Signal { to: u64, data: Value },
}

#[derive(Deserialize)]
struct Envelope {
    #[serde(rename = "Video")]
    video: Request,
}

/// The request in `text`, if it is about video rather than the game.
pub(crate) fn parse(text: &str) -> Option<Request> {
    // Nearly every message is a game action, so skip the parse for those.
    if text.len() > LONGEST || !text.contains("\"Video\"") {
        return None;
    }
    serde_json::from_str::<Envelope>(text).ok().map(|e| e.video)
}

/// What others know a secret by, which does not give it away.
fn public(secret: &str) -> String {
    let digest = ring::digest::digest(&ring::digest::SHA256, secret.as_bytes());
    digest.as_ref()[..8]
        .iter()
        .map(|byte| format!("{byte:02x}"))
        .collect()
}

fn session(g: &GameState<WsSender>, seat: Seat) -> Option<&Session> {
    g.connections[seat].as_ref()?.video.as_ref()
}

/// Whether the player at `seat` is in the call.
pub(crate) fn in_call(g: &GameState<WsSender>, seat: Seat) -> bool {
    session(g, seat).is_some()
}

/// Whether anyone at the table is in the call.
pub(crate) fn in_use(g: &GameState<WsSender>) -> bool {
    g.connections.iter().flatten().any(|c| c.video.is_some())
}

fn send(to: &WsSender, message: &Value) {
    to.send(Message::Text(message.to_string().into())).ok();
}

/// Who is in the call, as it is told to `to`, with the servers (`ice`) to
/// connect through if `to` is in it too.
fn peers(list: &Value, to: &WsSender, ice: &Value) -> Value {
    let ice_servers = if to.video.is_some() { ice } else { &json!([]) };
    json!({ "video": "peers", "peers": list, "ice_servers": ice_servers })
}

/// Everyone who is in the call.
fn peer_list(g: &GameState<WsSender>) -> Value {
    let peers = [Seat::North, Seat::East, Seat::South, Seat::West]
        .into_iter()
        .filter_map(|seat| {
            let session = session(g, seat)?;
            let name = match &g.names[seat] {
                PlayerName::Human(name) => name.as_str(),
                _ => "",
            };
            Some(json!({
                "seat": seat.long_name(),
                "name": name,
                "id": session.id,
                "person": session.person,
                "call": session.call,
            }))
        })
        .collect::<Vec<_>>();
    Value::Array(peers)
}

fn ice_servers(relay: Option<&Relay>) -> Value {
    relay.map_or_else(|| json!([]), Relay::ice_servers)
}

/// Tells one player who is in the call.
pub(crate) fn send_peers(g: &GameState<WsSender>, seat: Seat, relay: Option<&Relay>) {
    if let Some(to) = &g.connections[seat] {
        send(to, &peers(&peer_list(g), to, &ice_servers(relay)));
    }
}

/// Tells everyone at the table who is in the call.
pub(crate) fn send_peers_to_all(g: &GameState<WsSender>, relay: Option<&Relay>) {
    let list = peer_list(g);
    let ice = ice_servers(relay);
    for to in g.connections.iter().flatten() {
        send(to, &peers(&list, to, &ice));
    }
}

/// Does what the connection that holds `seat` asks.
pub(crate) fn handle(
    g: &mut GameState<WsSender>,
    seat: Seat,
    request: Request,
    relay: Option<&Relay>,
) {
    static NEXT: AtomicU64 = AtomicU64::new(1);
    match request {
        Request::Join { secret, call } => {
            let id = NEXT.fetch_add(1, Ordering::Relaxed);
            let Some(connection) = &mut g.connections[seat] else {
                return;
            };
            connection.video = Some(Session {
                id,
                person: public(&secret),
                call: public(&call),
            });
            send(connection, &json!({ "video": "joined", "id": id }));
            g.touch();
            // Who is in the call is drawn in the pages, as tiles.
            crate::send_player_pages(g);
            send_peers_to_all(g, relay);
        }
        Request::Leave => {
            if let Some(connection) = &mut g.connections[seat] {
                if connection.video.take().is_some() {
                    crate::send_player_pages(g);
                    send_peers_to_all(g, relay);
                }
            }
        }
        Request::Signal { to, data } => signal(g, seat, to, &data),
    }
}

/// Passes `data` from `seat`, if it is in the call, to the session `to`.  It
/// changes nothing, so a lock for reading is enough.
pub(crate) fn signal(g: &GameState<WsSender>, seat: Seat, to: u64, data: &Value) {
    let Some(from) = session(g, seat).map(|s| s.id) else {
        return;
    };
    if let Some(to) = g
        .connections
        .iter()
        .flatten()
        .find(|c| c.video.as_ref().is_some_and(|s| s.id == to))
    {
        send(
            to,
            &json!({ "video": "signal", "from": from, "data": data }),
        );
    }
}
