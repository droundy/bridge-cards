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
use robot::{GameState, Seat};
use serde::Deserialize;
use serde_json::{json, Value};
use sha2::{Digest, Sha256};
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Instant;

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

/// How many bytes of signals a connection may send in one go, and how many
/// more each second.  A call takes under 100 kB to set up with everyone, so
/// this is generous, and it stops a seat from filling another's queue, since
/// signals are dropped when it runs out (the browsers say them again).
const BURST: f64 = 256.0 * 1024.0;
const PER_SECOND: f64 = 64.0 * 1024.0;

#[derive(Debug)]
pub(crate) struct Allowance {
    left: f64,
    at: Instant,
}

impl Allowance {
    pub(crate) fn new() -> Self {
        Allowance {
            left: BURST,
            at: Instant::now(),
        }
    }

    /// Whether `bytes` may be sent at `now`, spending them if so.
    pub(crate) fn spend(&mut self, bytes: usize, now: Instant) -> bool {
        let earned = now.saturating_duration_since(self.at).as_secs_f64() * PER_SECOND;
        self.left = (self.left + earned).min(BURST);
        self.at = now;
        if self.left < bytes as f64 {
            return false;
        }
        self.left -= bytes as f64;
        true
    }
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
    format!("{:x}", Sha256::digest(secret.as_bytes()))[..16].to_string()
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
    let peers = Seat::ALL
        .into_iter()
        .filter_map(|seat| {
            let session = session(g, seat)?;
            let name = g.names[seat].human_name().unwrap_or("");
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
            send_call_pages(g, seat);
            send_peers_to_all(g, relay);
        }
        Request::Leave => {
            if let Some(connection) = &mut g.connections[seat] {
                if connection.video.take().is_some() {
                    send_call_pages(g, seat);
                    send_peers_to_all(g, relay);
                }
            }
        }
        // Signals change nothing, and are passed along by `signal`.
        Request::Signal { .. } => {}
    }
}

/// Redraws the tiles of the pages that show who is in the call: those of the
/// players in it, and of `seat`, who has just joined or left.  The others
/// see only their own tile, which does not change.
fn send_call_pages(g: &GameState<WsSender>, seat: Seat) {
    for s in Seat::ALL {
        if s == seat || in_call(g, s) {
            crate::send_player_page(g, s);
        }
    }
}

/// Passes `data` from `seat`, if it is in the call, to the session `to`.  It
/// changes nothing, so a lock for reading is enough.
pub(crate) fn signal(g: &GameState<WsSender>, seat: Seat, to: u64, data: &Value) {
    #[derive(serde::Serialize)]
    struct Signal<'a> {
        video: &'static str,
        from: u64,
        data: &'a Value,
    }
    let Some(from) = session(g, seat) else {
        return;
    };
    let Some(to) = g
        .connections
        .iter()
        .flatten()
        .find(|c| c.video.as_ref().is_some_and(|s| s.id == to))
    else {
        return;
    };
    let signal = Signal {
        video: "signal",
        from: from.id,
        data,
    };
    if let Ok(text) = serde_json::to_string(&signal) {
        to.send(Message::Text(text.into())).ok();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;

    #[test]
    fn a_session_cannot_send_without_limit_but_earns_more_with_time() {
        let start = Instant::now();
        let mut allowance = Allowance {
            left: BURST,
            at: start,
        };
        // Signals of 64 kB: a burst's worth, and then no more.
        let sent = (0..10)
            .filter(|_| allowance.spend(64 * 1024, start))
            .count();
        assert_eq!(4, sent);
        // A second later there is one more.
        let later = start + Duration::from_secs(1);
        assert!(allowance.spend(64 * 1024, later));
        assert!(!allowance.spend(64 * 1024, later));
        // Waiting a long time earns no more than a burst.
        let much_later = later + Duration::from_secs(3600);
        let sent = (0..10)
            .filter(|_| allowance.spend(64 * 1024, much_later))
            .count();
        assert_eq!(4, sent);
    }
}
