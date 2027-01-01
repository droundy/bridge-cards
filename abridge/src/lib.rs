use axum::extract::ws::{CloseFrame, Message, Utf8Bytes, WebSocket};
use dashmap::DashMap;
use display_as::{with_template, DisplayAs, HTML};
use preferences::{Cookie, Preference, Preferences};
use relay::Relay;
use bridge_game::TableView;
use bridge_game::{Action, Bid, GameState, PlayerName, Seat, Seated};
use std::collections::VecDeque;
use std::sync::Arc;
use std::time::{Duration, Instant};
use tokio::sync::{mpsc, oneshot, watch, RwLock};

mod axum_server;
mod preferences;
mod relay;
mod video;
pub use axum_server::{serve_abridge, Config};

#[derive(Debug, Clone, Default)]
struct TableMap(Arc<DashMap<String, Arc<RwLock<GameState<WsSender>>>>>);

impl TableMap {
    fn get(
        &self,
        table: &str,
    ) -> Option<dashmap::mapref::one::Ref<'_, String, Arc<RwLock<GameState<WsSender>>>>> {
        self.0.get(table)
    }
    /// The table called `name`, opened if there is none.  It is handed
    /// back without the map's lock, which nobody should wait with.
    fn entry(&self, name: &str) -> Arc<RwLock<GameState<WsSender>>> {
        Arc::clone(&self.0.entry(name.to_owned()).or_default())
    }

    /// A connection arriving during cleanup must join the live table. Never
    /// wait for a game's lock while holding the map's lock.
    async fn join(&self, name: &str) -> Arc<RwLock<GameState<WsSender>>> {
        loop {
            let game = self.entry(name);
            let mut g = game.write().await;
            if self.get(name).is_some_and(|current| Arc::ptr_eq(&current, &game)) {
                g.touch();
                drop(g);
                return game;
            }
        }
    }
}

/// A table where nothing has happened for this long is closed, even if some
/// tabs are still connected to it, since nobody is playing there.
const IDLE_TABLE: Duration = Duration::from_hours(1);
/// A table that nobody is sitting at is closed once nothing has happened for
/// this long, which gives a player whose connection dropped time to come back.
const EMPTY_TABLE: Duration = Duration::from_mins(10);
/// The page or robot should not reconnect automatically after this close.
const DO_NOT_RECONNECT: u16 = 4000;

/// How often the tables are swept for those where nobody is playing, so that
/// one is closed, and leaves the lobby, at most this long after its time.
const SWEEP: Duration = Duration::from_mins(1);

async fn clean_tables(tables: TableMap, lobby: Lobby) {
    let mut sweeps = tokio::time::interval(SWEEP);
    loop {
        sweeps.tick().await;
        close_idle_tables(&tables, &lobby, Instant::now());
    }
}

/// Close expired tables and wake the lobby once for the whole batch.
fn close_idle_tables(tables: &TableMap, lobby: &Lobby, now: Instant) {
    let mut expired = false;
    let mut closing = Vec::new();
    // Never wait for a game's lock inside the map. Check busy tables next time.
    tables.0.retain(|_, game| {
        let Ok(mut g) = game.try_write() else { return true };
        let empty = g.connections.iter().all(Option::is_none);
        let timeout = if empty { EMPTY_TABLE } else { IDLE_TABLE };
        if g.last_action.unwrap_or(now) + timeout > now {
            return true;
        }
        // Vacate every seat first, so disconnects can't update a closed table.
        expired = true;
        for seat in Seat::ALL {
            closing.extend(g.connections[seat].take());
        }
        closing.extend(g.ai.take());
        false
    });
    if expired {
        lobby.changed();
    }
    for c in closing {
        c.close("This table closed because nobody was playing.");
    }
}

/// The version of the lobby's list of tables, which goes up whenever a
/// table opens or closes or someone sits down or leaves.  A lobby asks for
/// the list after the version it has, so that it misses no change, whether
/// it came while no request of the lobby's was waiting or while the network
/// was down.
#[derive(Clone)]
struct Lobby(Arc<watch::Sender<u64>>);

impl Default for Lobby {
    /// A server starts at a random version, so that a lobby that was open
    /// before a restart is given the list at once.
    fn default() -> Self {
        Lobby(Arc::new(watch::Sender::new(rand::random())))
    }
}

impl Lobby {
    /// The list of tables has changed.
    fn changed(&self) {
        self.0.send_modify(|version| *version = version.wrapping_add(1));
    }
    fn version(&self) -> u64 {
        *self.0.borrow()
    }
    /// Wait until the version is no longer `seen`.
    async fn changed_since(&self, seen: u64) {
        self.0.subscribe().wait_for(|&v| v != seen).await.ok();
    }
}

/// The most characters a player's name may have.
const MAX_NAME: usize = 24;

/// A name as a player may have it: without control characters or spaces at
/// its ends, and no longer than `MAX_NAME`, or `None` if nothing is left.
fn clean_name(name: &str) -> Option<String> {
    clean_text(name, MAX_NAME)
}

/// Text that a player typed, without control characters or spaces at its
/// ends, and no longer than `most` characters, or `None` if nothing is left.
fn clean_text(text: &str, most: usize) -> Option<String> {
    let text: String = text.trim().chars().filter(|c| !c.is_control()).take(most).collect();
    let text = text.trim();
    (!text.is_empty()).then(|| text.to_string())
}

fn random_name() -> String {
    let name = memorable_wordlist::space_delimited(18);
    let mut out = String::with_capacity(name.len());
    let mut needs_cap = true;
    for c in name.chars() {
        if needs_cap {
            out.extend(c.to_uppercase());
            needs_cap = false;
        } else {
            out.push(c);
            needs_cap = c == ' ';
        }
    }
    out
}

/// How the server reaches a connected tab, and what goes with that connection.
#[derive(Debug)]
struct WsSender {
    /// Closing must be able to interrupt even a blocked write to a slow tab.
    close_tx: oneshot::Sender<CloseFrame>,
    tx: mpsc::UnboundedSender<Message>,
    chat_tx: mpsc::Sender<Message>,
    /// Set while a player's tab is in the video call.
    video: Option<video::Session>,
    /// Whether the player has a picture of themselves, which their page sent
    /// to be shown to the table, in the call or not.  The server does not keep
    /// the picture, only passes it on (see `video::relay_photo`).
    has_photo: bool,
    /// For a robot tab, the cast that its robots were started with, which
    /// says which persona sits in each seat that it plays
    /// (`bridge_game::Persona::cast`).
    cast: Option<u64>,
    /// Whether the robot acts for this player, until the auction or the
    /// play is over (`Action::ActForMe`).
    act_for_me: bool,
    /// The player's personal settings from their cookie (the robot tab's are
    /// the defaults).
    preferences: Preferences,
}

impl WsSender {
    fn close(self, reason: &'static str) {
        self.close_tx.send(CloseFrame {
            code: DO_NOT_RECONNECT,
            reason: reason.into(),
        }).ok();
    }

    fn keep_preferences(&self, key: &str) {
        let keep = self.preferences.keep_message(key);
        self.send(Message::Text(keep.into())).ok();
    }
}

const CHAT_QUEUE_SIZE: usize = 8;
const CHAT_BURST: usize = 6;
const CHAT_WINDOW: Duration = Duration::from_secs(6);

/// Sends a line of chat to every page at the table: what the player at
/// `seat` said, or what the table says of them (`from_table`), as "Dana
/// claims", which only the server writes and the page shows all in bold.
/// The seat tells a page its own lines.
fn send_chat(connections: &Seated<Option<WsSender>>, seat: Seat, name: &str, text: &str, from_table: bool) {
    let mut chat = serde_json::json!({ "seat": seat.long_name(), "name": name, "text": text });
    if from_table {
        chat["table"] = true.into();
    }
    let message = serde_json::json!({ "chat": chat }).to_string();
    for connection in connections.iter().flatten() {
        connection.chat_tx.try_send(Message::Text(message.clone().into())).ok();
    }
}

/// Whether a seat that sent its latest lines of chat at the times in
/// `recent` may send another `now`: at most `CHAT_BURST` in `CHAT_WINDOW`.
/// The times are kept with the table, by seat (`GameState::chat_sent`).
fn allow_chat(recent: &mut VecDeque<Instant>, now: Instant) -> bool {
    while recent.front().is_some_and(|when| now.duration_since(*when) >= CHAT_WINDOW) {
        recent.pop_front();
    }
    if recent.len() >= CHAT_BURST {
        return false;
    }
    recent.push_back(now);
    true
}

#[test]
fn chat_allowance_recovers_after_the_window() {
    let mut recent = VecDeque::new();
    let now = Instant::now();
    for _ in 0..CHAT_BURST {
        assert!(allow_chat(&mut recent, now));
    }
    assert!(!allow_chat(&mut recent, now + CHAT_WINDOW - Duration::from_millis(1)));
    assert!(allow_chat(&mut recent, now + CHAT_WINDOW));
    assert_eq!(recent.len(), 1);
}

impl std::ops::Deref for WsSender {
    type Target = mpsc::UnboundedSender<Message>;
    fn deref(&self) -> &Self::Target {
        &self.tx
    }
}

/// What a robot tab sends: its action, and the number of the question it
/// answers (see `GameState::robot_asked`).
#[derive(serde::Deserialize)]
struct RobotAnswer {
    asked: u64,
    action: Action,
}

/// An action read from a websocket, with the number of the question it
/// answers if a robot tab sent it.
fn read_action(myseat: Option<Seat>, text: &str) -> serde_json::Result<(Option<u64>, Action)> {
    match myseat {
        Some(_) => serde_json::from_str(text).map(|action| (None, action)),
        None => serde_json::from_str(text).map(|a: RobotAnswer| (Some(a.asked), a.action)),
    }
}

/// Only seating changes affect the cast. A bid or card never needs to
/// shuffle personas or allocate names.
fn name_robot_seats(g: &mut GameState<WsSender>) {
    let Some(cast) = g.ai.as_ref().and_then(|ai| ai.cast) else { return };
    let personas = g.chosen_personas.unwrap_or_else(|| bridge_game::Persona::cast(cast));
    for seat in Seat::ALL {
        if g.connections[seat].is_none() {
            g.names[seat] = PlayerName::Robot(personas[seat].name().to_string());
        }
    }
}

/// Makes the robot at `seat` the persona called `name` from now on, if
/// there is a persona of that name, in the seating that the players chose,
/// which starts as the robots' cast.  The seat that had that persona, if one
/// did, a player's included, takes the one at `seat` in its place, so that
/// the two change seats and nobody sits twice. Returns whether the cast changed.
fn choose_persona(g: &mut GameState<WsSender>, seat: Seat, name: &str) -> bool {
    let (Ok(chosen), Some(cast)) = (bridge_game::Persona::named(name), g.ai.as_ref().and_then(|ai| ai.cast)) else {
        return false;
    };
    let seating = g.chosen_personas.get_or_insert_with(|| bridge_game::Persona::cast(cast));
    if seating[seat] == chosen {
        return false;
    }
    if let Some(other) = Seat::ALL.into_iter().find(|&other| seating[other] == chosen) {
        seating[other] = seating[seat];
    }
    seating[seat] = chosen;
    name_robot_seats(g);
    true
}

/// Deliver queued updates while waiting for the next action from this tab.
async fn next_text(
    ws: &mut WebSocket,
    updates: &mut mpsc::UnboundedReceiver<Message>,
    chat: &mut mpsc::Receiver<Message>,
) -> Result<Option<Utf8Bytes>, axum::Error> {
    loop {
        let outgoing = tokio::select! {
            biased;
            Some(message) = updates.recv() => message,
            Some(message) = chat.recv() => message,
            incoming = ws.recv() => match incoming.transpose()? {
                Some(Message::Text(text)) => return Ok(Some(text)),
                Some(Message::Close(_)) | None => return Ok(None),
                _ => continue, // Axum answers pings itself.
            }
        };
        ws.send(outgoing).await?;
    }
}

/// Give the tab time to acknowledge the close, even if it had a message in
/// flight. Bound the whole handshake in case the tab stopped reading too.
async fn close_socket(ws: &mut WebSocket, frame: CloseFrame) {
    let handshake = async {
        ws.send(Message::Close(Some(frame))).await?;
        while let Some(message) = ws.recv().await {
            if matches!(message?, Message::Close(_)) {
                break;
            }
        }
        Ok::<_, axum::Error>(())
    };
    let _ = tokio::time::timeout(Duration::from_secs(2), handshake).await;
}

async fn ws_connected(
    myseat: Option<Seat>,
    preferences: Preferences,
    cast: Option<u64>,
    mut ws: WebSocket,
    game: Arc<RwLock<GameState<WsSender>>>,
    lobby: Lobby,
    relay: Option<Arc<Relay>>,
) {
    let relay = relay.as_deref();
    // Game and video updates use the regular channel. Chat has its own
    // bounded queue so a slow tab cannot accumulate unlimited chat messages.
    let (close_tx, mut close_rx) = oneshot::channel();
    let (tx, mut rx) = mpsc::unbounded_channel();
    let (chat_tx, mut chat_rx) = mpsc::channel(CHAT_QUEUE_SIZE);
    {
        // Save the sender in our list of connected users.
        let mut g = game.write().await;
        let name = preferences.name.clone();
        let connection = WsSender {
            close_tx,
            tx: tx.clone(),
            chat_tx,
            video: None,
            has_photo: false,
            cast,
            act_for_me: false,
            preferences,
        };
        // Taking a seat may drop whoever was there from the call, and a
        // newcomer has to be told who is in it.
        let call_was_on = video::in_use(&g);
        let replaced_photo = myseat.filter(|&seat| video::has_photo(&g, seat));
        if let Some(seat) = myseat {
            g.count_for_me[seat] = connection.preferences.count_for_me;
            if let Some(old) = g.connections[seat].replace(connection) {
                old.close("Someone else took this seat.");
            }
            // The seat is taken under the name from the cookie, or else the
            // name of the player whose connection this one replaces (a
            // reload, or a socket replaced during a call), or a new one.
            g.names[seat] = PlayerName::Human(match (name, &g.names[seat]) {
                (Some(name), _) => name,
                (None, PlayerName::Human(seated)) => seated.clone(),
                (None, _) => random_name(),
            });
        } else if let Some(old) = g.ai.replace(connection) {
            old.close("Another tab is running the robots.");
        }
        g.touch();
        name_robot_seats(&mut g);
        send_player_updates(&mut g);
        if call_was_on {
            video::send_peers_to_all(&g, relay);
        }
        // The picture of whoever was there is no longer anyone's, and the
        // newcomer has not seen those that are.
        if let Some(seat) = replaced_photo {
            video::relay_photo(&g, seat, None);
        }
        video::ask_for_photos(&g);
        lobby.changed();
    }
    // How many signals for video this connection may still send.
    let mut allowance = video::Allowance::new();
    // Whether this connection still holds its seat, which a newer one may have taken.
    let still_seated = |g: &GameState<WsSender>| {
        let current = myseat.map_or(&g.ai, |seat| &g.connections[seat]);
        current.as_ref().is_some_and(|c| c.same_channel(&tx))
    };

    // Ignore stale actions before touching the table or asking the robot
    // to reconsider a position that hasn't changed.
    loop {
        let text = tokio::select! {
            biased;
            frame = &mut close_rx => {
                // Cleanup or a replacement has already taken us out of the game.
                if let Ok(frame) = frame {
                    close_socket(&mut ws, frame).await;
                }
                return;
            }
            incoming = next_text(&mut ws, &mut rx, &mut chat_rx) => match incoming {
                Ok(Some(text)) => text,
                Ok(None) => break,
                Err(e) => {
                    eprintln!("websocket error: {e}");
                    break;
                }
            }
        };
        // Preferences and video use the same socket as game actions, but
        // neither needs a new answer from the robot.
        if let (Some(seat), Some(change)) = (myseat, Preference::parse(text.as_str())) {
            let mut g = game.write().await;
            if let Some(connection) = g.connections[seat].as_mut().filter(|c| c.same_channel(&tx)) {
                let key = change.cookie_key();
                connection.preferences.change(change);
                connection.keep_preferences(key);
                let count_for_me = connection.preferences.count_for_me;
                if g.count_for_me[seat] != count_for_me {
                    g.count_for_me[seat] = count_for_me;
                    g.touch();
                    send_player_pages(&g);
                } else {
                    send_player_page(&g, seat);
                }
            }
            continue;
        }
        if let (Some(seat), Some(request)) = (myseat, video::parse(text.as_str())) {
            match request {
                // Signals only pass along, and there are many of them.
                video::Request::Signal { to, data } => {
                    if allowance.spend(text.len(), Instant::now()) {
                        let g = game.read().await;
                        if still_seated(&g) {
                            video::signal(&g, seat, to, &data);
                        }
                    }
                }
                // Each one can redraw every page, so it is held to the same
                // limit as signals.
                video::Request::Photo(_) if !allowance.spend(text.len(), Instant::now()) => {}
                request => {
                    let mut g = game.write().await;
                    if still_seated(&g) {
                        video::handle(&mut g, seat, request, relay);
                    }
                }
            }
            continue;
        }
        match read_action(myseat, text.as_str()) {
            Err(e) => {
                eprintln!("Bad JSON: {:?}", e);
            }
            Ok((asked, action)) => {
                let mut g = game.write().await;
                // A replacement connection owns the seat immediately.
                // Ignore actions still in flight from the old tab.
                if !still_seated(&g) {
                    continue;
                }
                // The robot's tab answers every question it is asked, so an
                // answer to an earlier one is about a position that has
                // passed, or comes again for the same one.  Played anyway, a
                // card chosen to follow could become a lead, or a bid chosen
                // for the last deal's hand an opening bid.  It is ignored,
                // and asks nothing new.
                if let Some(asked) = asked.filter(|&asked| asked != g.robot_asked) {
                    println!(
                        "Ignoring the robot's answer to question {asked}, since {} is the latest",
                        g.robot_asked
                    );
                    continue;
                }
                match action {
                    Action::ToggleCountForMe => {
                        // Compatibility with pages from before counting was a preference.
                        let Some(seat) = myseat else { continue };
                        let Some(connection) = &mut g.connections[seat] else { continue };
                        connection.preferences.count_for_me = !connection.preferences.count_for_me;
                        connection.keep_preferences("count_for_me");
                        g.count_for_me[seat] = connection.preferences.count_for_me;
                        g.touch();
                        send_player_pages(&g);
                        continue;
                    }
                    Action::SetSystem(system) => {
                        if !g.bids.is_empty() || g.system == system {
                            continue;
                        }
                        g.set_system(system);
                    }
                    Action::ChoosePersona(seat, name) => {
                        if myseat.is_none() || !g.names[seat].is_robot() || !choose_persona(&mut g, seat, &name) {
                            continue;
                        }
                    }
                    Action::ActForMe { task, on } => {
                        let Some(seat) = myseat else { continue };
                        if g.ai.is_none() || g.robot_task(seat) != Some(task) {
                            continue;
                        }
                        let Some(connection) = &mut g.connections[seat] else { continue };
                        if connection.act_for_me == on {
                            continue;
                        }
                        connection.act_for_me = on;
                        g.touch();
                        // Only this seat's button changes. Leave a robot
                        // already thinking for a different seat alone.
                        send_player_page(&g, seat);
                        if on && g.turn() == Some(seat) {
                            ask_robot(&mut g);
                        }
                        continue;
                    }
                    Action::Claim => {
                        let Some(seat) = myseat.filter(|&seat| g.may_claim(seat)) else { continue };
                        g.claimed = true;
                        let name = g.names[seat].human_name().unwrap_or(seat.name());
                        send_chat(&g.connections, seat, name, "claims", true);
                    }
                    Action::Redeal => {
                        g.redeal();
                        // Bid for me and Play for me were for the last hand.
                        stop_acting_for_players(&mut g);
                        lobby.changed();
                    }
                    Action::Bid(seat, b) => {
                        if !may_act_for(&g, myseat, seat) || !g.bid_is_legal(seat, b) {
                            continue;
                        }
                        g.bids.push(b);
                        if g.bidder().is_none() {
                            g.start_play();
                            stop_acting_for_players(&mut g);
                        }
                        lobby.changed();
                    }
                    Action::Play(seat, card) => {
                        let (Some(turn), Some(playing)) = (g.turn(), g.hand_playing()) else { continue };
                        if !may_act_for(&g, myseat, turn)
                            || ![turn, playing].contains(&seat)
                            || !g.could_be_played().contains(card)
                        {
                            continue;
                        }
                        g.play(card);
                    }
                    Action::Chat(text) => {
                        // The server keeps no chat: it passes each message to
                        // every page at the table, which keeps it for the tab.
                        // Nothing at the table changes, so no page is redrawn.
                        let Some(seat) = myseat else {
                            continue;
                        };
                        let Some(text) = clean_text(&text, bridge_game::CHAT_LENGTH) else {
                            continue;
                        };
                        // The allowance is the seat's, so that connecting
                        // again does not renew it.
                        if !allow_chat(&mut g.chat_sent[seat], Instant::now()) {
                            continue;
                        }
                        let name = g.names[seat].human_name().unwrap_or(seat.name());
                        send_chat(&g.connections, seat, name, &text, false);
                        g.touch();
                        continue;
                    }
                    Action::Name(name) => {
                        let (Some(seat), Some(name)) = (myseat, clean_name(&name)) else { continue };
                        g.names[seat] = PlayerName::Human(name.clone());
                        if let Some(connection) = g.connections[seat].as_mut() {
                            connection.preferences.name = Some(name);
                            connection.keep_preferences("name");
                        }
                        if video::in_use(&g) {
                            video::send_peers_to_all(&g, relay);
                        }
                        lobby.changed();
                        g.touch();
                        send_player_pages(&g);
                        continue;
                    }
                }
                g.touch();
                send_player_updates(&mut g);
            }
        }
    }

    // The socket is gone, whether or not it closed cleanly, so give up our
    // place at the table, unless a newer connection has already taken it.
    let mut g = game.write().await;
    if !still_seated(&g) {
        return;
    }
    g.touch();
    let call_was_on = video::in_use(&g);
    let had_photo = myseat.filter(|&seat| video::has_photo(&g, seat));
    if let Some(seat) = myseat {
        println!("A human closed!");
        g.connections[seat] = None;
        g.names[seat] = PlayerName::None;
        g.count_for_me[seat] = false;
        name_robot_seats(&mut g);
    } else {
        println!("An ai closed!");
        g.ai = None;
        // Give players their turn back, including the bell and notices.
        stop_acting_for_players(&mut g);
        for s in Seat::ALL {
            if g.connections[s].is_none() {
                g.names[s] = PlayerName::None;
            }
        }
    }
    lobby.changed();
    send_player_updates(&mut g);
    if call_was_on {
        video::send_peers_to_all(&g, relay);
    }
    if let Some(seat) = had_photo {
        video::relay_photo(&g, seat, None);
    }
}

/// Whether the connection for `myseat` (`None` for the robot) may act for
/// `seat`.  Players act only for their own seat, and the robot only for seats
/// that nobody is connected to.
fn may_act_for(g: &GameState<WsSender>, myseat: Option<Seat>, seat: Seat) -> bool {
    match myseat {
        Some(me) => me == seat,
        None => robot_plays(g, seat),
    }
}

/// Ends every `Action::ActForMe`, once the auction or the hand is over.
fn stop_acting_for_players(g: &mut GameState<WsSender>) {
    for seat in Seat::ALL {
        if let Some(connection) = g.connections[seat].as_mut() {
            connection.act_for_me = false;
        }
    }
}

/// Whether the robot acts for `seat`: nobody is at it, or its player has
/// asked the robot to act for them.
fn robot_plays(g: &GameState<WsSender>, seat: Seat) -> bool {
    g.connections[seat].as_ref().is_none_or(|c| c.act_for_me)
}

/// Sends each player their page.
fn send_player_pages(g: &GameState<WsSender>) {
    for seat in Seat::ALL {
        send_player_page(g, seat);
    }
}

/// What the player at `seat` sees of the table, which their page's worker
/// draws.
fn table_view(g: &GameState<WsSender>, seat: Seat, preferences: &Preferences) -> TableView {
    TableView {
        seat,
        game: g.seen_by(seat),
        preferences: preferences.clone(),
        robots: g.ai.is_some(),
        acting_for_me: g.connections[seat].as_ref().is_some_and(|c| c.act_for_me),
        in_call: Seat::ALL.map(|s| video::in_call(g, s)).into(),
    }
}

/// Sends the player at `seat`, if there is one, what they see of the table,
/// which their page's worker draws.
pub(crate) fn send_player_page(g: &GameState<WsSender>, seat: Seat) {
    if let Some(s) = &g.connections[seat] {
        let view = table_view(g, seat, &s.preferences);
        s.send(Message::Text(view.message().into())).ok();
    }
}

/// Sends each player their page, and when a seat nobody is at is to act,
/// asks the robot what to do, as a new question.
fn send_player_updates(g: &mut GameState<WsSender>) {
    // The robot plays for a player only until the hand is over.
    if g.hand_done {
        stop_acting_for_players(g);
    }
    send_player_pages(g);
    if g.turn().is_some_and(|seat| robot_plays(g, seat)) {
        ask_robot(g);
    }
}

fn ask_robot(g: &mut GameState<WsSender>) {
    if let Some(robot) = &g.ai {
        g.robot_asked += 1;
        let question = serde_json::to_string(&*g).unwrap();
        robot.send(Message::Text(question.into())).ok();
    }
}

struct Index {
    room: Room,
}
#[with_template("[%" "%]" "index.html")]
impl<'a> DisplayAs<HTML> for Index {}

struct Room {
    /// The lobby's version when the list was made.
    version: u64,
    tables: Vec<TableToJoin>,
}
#[with_template("[%" "%]" "room.html")]
impl<'a> DisplayAs<HTML> for Room {}

/// A player's page, without the table, which its worker draws when the
/// websocket opens and the server sends it.
struct PlayerPage {
    seat: Seat,
}
#[with_template("[%" "%]" "player-page.html")]
impl DisplayAs<HTML> for PlayerPage {}

struct TableToJoin {
    table: String,
    dealer: Seat,
    names: Seated<PlayerName>,
    pub bids: Vec<Bid>,
}

#[with_template("[%" "%]" "table-to-join.html")]
impl DisplayAs<HTML> for TableToJoin {}

impl TableToJoin {
    fn new(table: String, game: &GameState<WsSender>) -> Self {
        TableToJoin {
            table,
            dealer: game.dealer,
            names: game.names.clone(),
            bids: game.bids.clone(),
        }
    }
    /// The path to `page` of this table, such as `random` or a seat.  It is
    /// absolute, since the home page is shown at any path that names nothing.
    fn link(&self, page: &str) -> String {
        axum_server::path(&[&self.table, page])
    }
}
