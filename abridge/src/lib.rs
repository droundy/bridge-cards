use axum::extract::ws::{CloseFrame, Message, WebSocket};
use dashmap::DashMap;
use display_as::{with_template, DisplayAs, HTML};
use futures::{SinkExt, StreamExt};
use preferences::{Cookie, Preference, Preferences};
use relay::Relay;
use bridge_game::TableView;
use bridge_game::{Action, Bid, GameState, PlayerName, Seat, Seated};
use std::collections::VecDeque;
use std::sync::Arc;
use std::time::{Duration, Instant};
use tokio::sync::broadcast::Sender;
use tokio::sync::{mpsc, RwLock};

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
    fn entry(
        &self,
        table: String,
    ) -> dashmap::mapref::one::RefMut<'_, String, Arc<RwLock<GameState<WsSender>>>> {
        self.0.entry(table).or_default()
    }

    /// A connection arriving during cleanup must join the live table. Never
    /// wait for a game's lock while holding the map's lock.
    async fn join(&self, name: &str) -> Arc<RwLock<GameState<WsSender>>> {
        loop {
            let game = Arc::clone(&self.entry(name.to_owned()));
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
/// The websocket close code that tells a page its table was closed for
/// inactivity, so that it shouldn't reconnect.
const CLOSED_FOR_INACTIVITY: u16 = 4000;

async fn clean_tables(tables: TableMap, updates: Sender<()>) {
    let mut next = Instant::now() + EMPTY_TABLE;
    loop {
        tokio::time::sleep_until(next.into()).await;
        next = close_idle_tables(&tables, &updates, Instant::now()).await;
    }
}

/// Close expired tables and wake the lobby once for the whole batch.
/// A table can become empty just after a sweep, so never sleep longer
/// than the grace period, even if the next known deadline is later.
async fn close_idle_tables(tables: &TableMap, updates: &Sender<()>, now: Instant) -> Instant {
    let mut next = now + EMPTY_TABLE;
    let mut removed = false;
    let keys = tables.0.iter().map(|r| r.key().clone()).collect::<Vec<_>>();
    for k in keys {
        let Some(game) = tables.get(&k).map(|g| Arc::clone(&g)) else {
            continue;
        };
        // Hold the read lock through removal so nobody can touch the
        // game between the expiry check and removing it from the map.
        let g = game.read().await;
        let empty = g.connections.iter().all(Option::is_none);
        let deadline = g.last_action.unwrap_or(now) + if empty { EMPTY_TABLE } else { IDLE_TABLE };
        if deadline > now {
            next = next.min(deadline);
        } else if tables.0.remove_if(&k, |_, current| Arc::ptr_eq(current, &game)).is_some() {
            removed = true;
            let closed = Message::Close(Some(CloseFrame {
                code: CLOSED_FOR_INACTIVITY,
                reason: "This table closed because nobody was playing.".into(),
            }));
            for c in g.connections.iter().chain([&g.ai]).flatten() {
                c.send(closed.clone()).ok();
            }
        }
    }
    if removed {
        updates.send(()).ok();
    }
    next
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
#[derive(Debug, Clone)]
struct WsSender {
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

/// Give each empty seat its chosen persona or one from the robot tab's
/// cast. The robot plays as the names say. Returns whether a name changed.
fn name_robot_seats(g: &mut GameState<WsSender>) -> bool {
    let mut changed = false;
    if let Some(cast) = g.ai.as_ref().and_then(|ai| ai.cast) {
        let personas = g.chosen_personas.unwrap_or_else(|| bridge_game::Persona::cast(cast));
        for seat in Seat::ALL {
            let name = PlayerName::Robot(personas[seat].name().to_string());
            if g.connections[seat].is_none() && g.names[seat] != name {
                g.names[seat] = name;
                changed = true;
            }
        }
    }
    changed
}

/// Makes the robot at `seat` the persona called `name` from now on, if
/// there is a persona of that name, in the seating that the players chose,
/// which starts as the robots' cast.  The seat that had that persona, if one
/// did, a player's included, takes the one at `seat` in its place, so that
/// the two change seats and nobody sits twice.
fn choose_persona(g: &mut GameState<WsSender>, seat: Seat, name: &str) {
    let (Ok(chosen), Some(cast)) = (bridge_game::Persona::named(name), g.ai.as_ref().and_then(|ai| ai.cast)) else {
        return;
    };
    let mut seating = g.chosen_personas.unwrap_or_else(|| bridge_game::Persona::cast(cast));
    if let Some(other) = Seat::ALL.into_iter().find(|&other| seating[other] == chosen) {
        seating[other] = seating[seat];
    }
    seating[seat] = chosen;
    g.chosen_personas = Some(seating);
}

async fn ws_connected(
    myseat: Option<Seat>,
    preferences: Preferences,
    cast: Option<u64>,
    ws: WebSocket,
    game: Arc<RwLock<GameState<WsSender>>>,
    table_updates: Sender<()>,
    relay: Option<Arc<Relay>>,
) {
    let relay = relay.as_deref();
    // Split the socket into a sender and receive of messages.
    let (mut user_ws_tx, mut user_ws_rx) = ws.split();

    // Game and video updates use the regular channel. Chat has its own
    // bounded queue so a slow tab cannot accumulate unlimited chat messages.
    let (tx, mut rx) = mpsc::unbounded_channel();
    let (chat_tx, mut chat_rx) = mpsc::channel(CHAT_QUEUE_SIZE);
    {
        // Save the sender in our list of connected users.
        let mut g = game.write().await;
        let name = preferences.name.clone();
        let connection = WsSender {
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
            g.connections[seat] = Some(connection);
            // The seat is taken under the name from the cookie, or else the
            // name of the player whose connection this one replaces (a
            // reload, or a socket replaced during a call), or a new one.
            g.names[seat] = PlayerName::Human(match (name, &g.names[seat]) {
                (Some(name), _) => name,
                (None, PlayerName::Human(seated)) => seated.clone(),
                (None, _) => random_name(),
            });
        } else {
            g.ai = Some(connection);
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
        println!("sending table update: {:?}", table_updates.send(()).is_ok());
    }
    tokio::task::spawn(async move {
        loop {
            let next = tokio::select! {
                biased;
                message = rx.recv() => message,
                Some(chat) = chat_rx.recv() => Some(chat),
            };
            let Some(x) = next else { break };
            if let Err(e) = user_ws_tx.send(x).await {
                println!("Got a ws send error: {e}");
            }
        }
    });

    // How many signals for video this connection may still send.
    let mut allowance = video::Allowance::new();
    // Whether this connection still holds its seat, which a newer one may have taken.
    let still_seated = |g: &GameState<WsSender>| {
        let current = myseat.map_or(&g.ai, |seat| &g.connections[seat]);
        current.as_ref().is_some_and(|c| c.same_channel(&tx))
    };

    // Every time the user sends a message, broadcast it to
    // all other users...
    while let Some(result) = user_ws_rx.next().await {
        let msg = match result {
            Ok(msg) => msg,
            Err(e) => {
                eprintln!("websocket error: {}", e);
                break;
            }
        };
        let text = match msg {
            Message::Close(_) => {
                println!("got a close");
                break;
            }
            Message::Text(text) => text,
            // Pings, which axum answers itself, and whatever else.
            _ => continue,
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
                if !matches!(&action, Action::Chat(_)) {
                    println!("Doing {action:?}");
                }
                match action {
                    Action::ToggleCountForMe => {
                        // A page loaded before counting became a preference
                        // may still send the original action.
                        if let Some(seat) = myseat {
                            if let Some(connection) = g.connections[seat].as_mut().filter(|c| c.same_channel(&tx)) {
                                connection.preferences.count_for_me = !connection.preferences.count_for_me;
                                let count_for_me = connection.preferences.count_for_me;
                                connection.keep_preferences("count_for_me");
                                g.count_for_me[seat] = count_for_me;
                            }
                        }
                    }
                    Action::SetSystem(system) => {
                        if g.bids.is_empty() {
                            g.set_system(system);
                            println!("sending table update: {:?}", table_updates.send(()).is_ok());
                        }
                    }
                    Action::ChoosePersona(seat, name) => {
                        if myseat.is_some() && g.names[seat].is_robot() {
                            choose_persona(&mut g, seat, &name);
                        }
                    }
                    Action::ActForMe { task, on } => {
                        let Some(seat) = myseat else { continue };
                        if g.ai.is_none() || g.robot_task(seat) != Some(task) {
                            continue;
                        }
                        let Some(connection) = &mut g.connections[seat] else { continue };
                        if !connection.same_channel(&tx) || connection.act_for_me == on {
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
                        let declarer = g.dummy().map(|dummy| dummy + 2);
                        if let Some(declarer) = myseat.filter(|&seat| Some(seat) == declarer && g.lead.is_some() && !g.hand_done) {
                            g.claimed = true;
                            let name = g.names[declarer].human_name().unwrap_or(declarer.name());
                            send_chat(&g.connections, declarer, name, "claims", true);
                        }
                    }
                    Action::Redeal => {
                        g.redeal();
                        // Bid for me and Play for me were for the last hand.
                        stop_acting_for_players(&mut g);
                        println!("sending table update: {:?}", table_updates.send(()).is_ok());
                    }
                    Action::Bid(seat, b) => {
                        if may_act_for(&g, myseat, seat) && g.bid_is_legal(seat, b) {
                            g.bids.push(b);
                            if g.bidder().is_none() {
                                println!("Bidding is complete");
                                g.start_play();
                                // The robot bid for a player only until the
                                // auction was over.
                                stop_acting_for_players(&mut g);
                            }
                            println!("sending table update: {:?}", table_updates.send(()).is_ok());
                        } else {
                            println!("Ignoring a bid of {b:?} for {seat:?} from {myseat:?}");
                        }
                    }
                    Action::Play(seat, card) => {
                        if let (Some(turn), Some(playing)) = (g.turn(), g.hand_playing()) {
                            if may_act_for(&g, myseat, turn)
                                && [turn, playing].contains(&seat)
                                && g.could_be_played().contains(card)
                            {
                                g.play(card);
                            }
                        }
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
                        if let (Some(myseat), Some(name)) = (myseat, clean_name(&name)) {
                            g.names[myseat] = PlayerName::Human(name.clone());
                            // The name is kept with the player's preferences.
                            if let Some(connection) = g.connections[myseat].as_mut() {
                                connection.preferences.name = Some(name);
                                connection.keep_preferences("name");
                            }
                            if video::in_use(&g) {
                                video::send_peers_to_all(&g, relay);
                            }
                            println!("sending table update: {:?}", table_updates.send(()).is_ok());
                        }
                    }
                }
                g.touch();
                if name_robot_seats(&mut g) {
                    println!("sending table update: {:?}", table_updates.send(()).is_ok());
                }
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
    println!("sending table update: {:?}", table_updates.send(()).is_ok());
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
    tables: Vec<TableToJoin>,
}
#[with_template("[%" "%]" "room.html")]
impl<'a> DisplayAs<HTML> for Room {}

impl Room {
    /// The path that sits at random at a new table.
    fn new_table(&self) -> String {
        axum_server::path(&[&random_name(), "random"])
    }
}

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
