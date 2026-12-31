use axum::extract::ws::{CloseFrame, Message, WebSocket};
use bridge_deck::{Card, Suit};
use dashmap::DashMap;
use display_as::{format_as, with_template, DisplayAs, HTML};
use futures::{SinkExt, StreamExt};
use preferences::{Preference, Preferences};
use relay::Relay;
use robot::{Action, Bid, GameState, PlayerName, Seat, Seated};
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
    fn remove(&self, table: &str) {
        self.0.remove(table);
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

async fn clean_tables(tables: TableMap) {
    loop {
        tokio::time::sleep(EMPTY_TABLE).await;
        close_idle_tables(&tables, Instant::now()).await;
    }
}

/// Closes the tables where nobody is playing at `now`, and tells any tabs
/// still connected to them that their table is gone.
async fn close_idle_tables(tables: &TableMap, now: Instant) {
    let keys = tables.0.iter().map(|r| r.key().clone()).collect::<Vec<_>>();
    for k in keys {
        // Don't hold the map's lock while waiting for the table's.
        let Some(game) = tables.get(&k).map(|g| Arc::clone(&g)) else {
            continue;
        };
        let idle = {
            let g = game.read().await;
            let idle = g
                .last_action
                .map_or(Duration::ZERO, |t| now.saturating_duration_since(t));
            let empty = g.connections.iter().all(Option::is_none);
            idle > IDLE_TABLE || (empty && idle > EMPTY_TABLE)
        };
        if idle {
            println!("Closing table {k}, where nobody is playing.");
            // Remove it first, so that nobody new can join it.
            tables.remove(&k);
            let g = game.read().await;
            let closed = Message::Close(Some(CloseFrame {
                code: CLOSED_FOR_INACTIVITY,
                reason: "This table closed because nobody was playing.".into(),
            }));
            for c in g.connections.iter().chain([&g.ai]).flatten() {
                c.send(closed.clone()).ok();
            }
        }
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

static BIDS: &[Bid] = &[
    Bid::Suit(1, Suit::Clubs),
    Bid::Suit(1, Suit::Diamonds),
    Bid::Suit(1, Suit::Hearts),
    Bid::Suit(1, Suit::Spades),
    Bid::NT(1),
    Bid::Suit(2, Suit::Clubs),
    Bid::Suit(2, Suit::Diamonds),
    Bid::Suit(2, Suit::Hearts),
    Bid::Suit(2, Suit::Spades),
    Bid::NT(2),
    Bid::Suit(3, Suit::Clubs),
    Bid::Suit(3, Suit::Diamonds),
    Bid::Suit(3, Suit::Hearts),
    Bid::Suit(3, Suit::Spades),
    Bid::NT(3),
    Bid::Suit(4, Suit::Clubs),
    Bid::Suit(4, Suit::Diamonds),
    Bid::Suit(4, Suit::Hearts),
    Bid::Suit(4, Suit::Spades),
    Bid::NT(4),
    Bid::Suit(5, Suit::Clubs),
    Bid::Suit(5, Suit::Diamonds),
    Bid::Suit(5, Suit::Hearts),
    Bid::Suit(5, Suit::Spades),
    Bid::NT(5),
    Bid::Suit(6, Suit::Clubs),
    Bid::Suit(6, Suit::Diamonds),
    Bid::Suit(6, Suit::Hearts),
    Bid::Suit(6, Suit::Spades),
    Bid::NT(6),
    Bid::Suit(7, Suit::Clubs),
    Bid::Suit(7, Suit::Diamonds),
    Bid::Suit(7, Suit::Hearts),
    Bid::Suit(7, Suit::Spades),
    Bid::NT(7),
    Bid::Pass,
    Bid::Double,
    Bid::Redouble,
];

enum IsMe<T> {
    Me(T),
    Other(T, Seat),
}

#[with_template("[%" "%]" "player-name.html")]
impl<'a> DisplayAs<HTML> for IsMe<PlayerName> {}

/// A name with each word in a span of its own, so that a tile can break it
/// between words, and with the length of its longest word, by which a tile
/// makes the name smaller to fit.
struct Words<'a>(&'a str);

impl Words<'_> {
    fn longest(&self) -> usize {
        self.0.split_whitespace().map(|word| word.chars().count()).max().unwrap_or(0)
    }
}

#[with_template("[%" "%]" "name-words.html")]
impl<'a> DisplayAs<HTML> for Words<'a> {}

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
    /// (`robot::Persona::cast`).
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

/// Names for their personas the seats the robot plays: every seat nobody is
/// connected to, while a robot tab is, including one whose page was loaded
/// but never connected.  The seating that the players chose says who sits in
/// each, or else the robot tab's cast, so that a seat keeps its persona while
/// the robots play, and the robots play as the names say
/// (`robot::choose_play`).  Returns whether any name changed.
fn name_robot_seats(g: &mut GameState<WsSender>) -> bool {
    let mut changed = false;
    if let Some(cast) = g.ai.as_ref().and_then(|ai| ai.cast) {
        let personas = g.chosen_personas.unwrap_or_else(|| robot::Persona::cast(cast));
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
    let (Ok(chosen), Some(cast)) = (robot::Persona::named(name), g.ai.as_ref().and_then(|ai| ai.cast)) else {
        return;
    };
    let mut seating = g.chosen_personas.unwrap_or_else(|| robot::Persona::cast(cast));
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
            // The seat is taken now, under the name from the cookie, or else
            // the one its page showed.
            g.names[seat] = PlayerName::Human(match (name, &g.names[seat]) {
                (Some(name), _) => name,
                (None, PlayerName::Human(shown)) => shown.clone(),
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
    let mut recent_chat = VecDeque::with_capacity(CHAT_BURST);
    // Whether this connection still holds its seat, which a newer one may have taken.
    let ours = |c: &Option<WsSender>| c.as_ref().is_some_and(|c| c.same_channel(&tx));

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
                        if ours(&g.connections[seat]) {
                            video::signal(&g, seat, to, &data);
                        }
                    }
                }
                // Each one can redraw every page, so it is held to the same
                // limit as signals.
                video::Request::Photo(_) if !allowance.spend(text.len(), Instant::now()) => {}
                request => {
                    let mut g = game.write().await;
                    if ours(&g.connections[seat]) {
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
                    Action::ActForMe(on) => {
                        if let Some(connection) = myseat.and_then(|seat| g.connections[seat].as_mut()) {
                            if connection.same_channel(&tx) {
                                connection.act_for_me = on;
                            }
                        }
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
                            if g.bids.len() > 3
                                && g.bids[g.bids.len() - 3..] == [Bid::Pass, Bid::Pass, Bid::Pass]
                            {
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
                                && g.playable_cards(playing, turn).playable.contains(card)
                            {
                                g.play(card);
                            }
                        }
                    }
                    Action::Chat(text) => {
                        // The server keeps no chat: it passes each message to
                        // every page at the table, which keeps it for the tab.
                        // Nothing at the table changes, so no page is redrawn.
                        let Some(seat) = myseat.filter(|&seat| ours(&g.connections[seat])) else {
                            continue;
                        };
                        let Some(text) = clean_text(&text, robot::CHAT_LENGTH) else {
                            continue;
                        };
                        if !allow_chat(&mut recent_chat, Instant::now()) {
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
    g.touch();
    let call_was_on = video::in_use(&g);
    let had_photo = myseat.filter(|&seat| video::has_photo(&g, seat));
    if let Some(seat) = myseat {
        if !ours(&g.connections[seat]) {
            return;
        }
        println!("A human closed!");
        g.connections[seat] = None;
        g.names[seat] = PlayerName::None;
        g.count_for_me[seat] = false;
        name_robot_seats(&mut g);
    } else {
        if !ours(&g.ai) {
            return;
        }
        println!("An ai closed!");
        g.ai = None;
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

/// Sends each player their page, the page of the player whose turn it is
/// last.  Theirs says what each call they could make would mean, which can
/// take most of a second to work out when the auction is new, and the
/// others, such as the player who has just called, need not wait for it.
fn send_player_pages(g: &GameState<WsSender>) {
    let turn = g.turn();
    for seat in Seat::ALL.into_iter().filter(|&seat| Some(seat) != turn) {
        send_player_page(g, seat);
    }
    if let Some(seat) = turn {
        without_holding_up_others(|| send_player_page(g, seat));
    }
}

/// Does `work`, which may take a while, so that the server's other
/// connections, and the pages already sent, go on meanwhile.  A runtime with
/// one thread, as in the tests, has no other thread to hand them to.
fn without_holding_up_others<R>(work: impl FnOnce() -> R) -> R {
    use tokio::runtime::{Handle, RuntimeFlavor};
    if Handle::try_current().is_ok_and(|h| h.runtime_flavor() == RuntimeFlavor::MultiThread) {
        tokio::task::block_in_place(work)
    } else {
        work()
    }
}

/// Sends the player at `seat`, if there is one, their page.
pub(crate) fn send_player_page(g: &GameState<WsSender>, seat: Seat) {
    if let Some(s) = &g.connections[seat] {
        let pp = Player {
            seat,
            game: g,
            preferences: &s.preferences,
        };
        let msg = format_as!(HTML, "" pp);
        s.send(Message::Text(msg.into_string().into())).ok();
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
    let robot_turn = g.turn().is_some_and(|seat| robot_plays(g, seat));
    if robot_turn && g.ai.is_some() {
        g.robot_asked += 1;
        let question = serde_json::to_string(&*g).unwrap();
        if let Some(s) = &g.ai {
            s.send(Message::Text(question.into())).ok();
        }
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

struct Player<'a> {
    seat: Seat,
    game: &'a GameState<WsSender>,
    preferences: &'a Preferences,
}
#[with_template("[%" "%]" "player.html")]
impl<'a> DisplayAs<HTML> for Player<'a> {}

impl<'a> Player<'a> {
    /// Whether the robot is acting for this player (`Action::ActForMe`).
    fn act_for_me(&self) -> bool {
        self.game.connections[self.seat].as_ref().is_some_and(|c| c.act_for_me)
    }

    /// What the finished hand came to, from the player's side: the tricks
    /// made or the undertricks and the score, or that it was passed out.
    fn result(&self) -> display_as::FormattedString<HTML> {
        let text = match self.game.contract() {
            Some(contract) => {
                let over = contract.over_tricks();
                let tricks = if over >= 0 {
                    format!("Made {}", contract.tricks)
                } else {
                    format!("Down {}", -over)
                };
                format!("{tricks} · <b>{:+}</b>", contract.score_for(self.seat))
            }
            None => "Passed out".to_string(),
        };
        display_as::FormattedString::from_formatted(text)
    }

    /// Whether anyone but the player sits at the table, in which case the
    /// page doesn't start the robots that its browser remembers using.
    fn others_seated(&self) -> bool {
        Seat::ALL.into_iter().any(|seat| seat != self.seat && !self.game.names[seat].not_human())
    }

    /// Whether the player is declarer, playing, and may claim the rest.
    fn may_claim(&self) -> bool {
        let declarer = self.game.dummy().map(|dummy| dummy + 2);
        Some(self.seat) == declarer && self.game.lead.is_some() && !self.game.hand_done && !self.game.claimed
    }

    /// What the menu's button for `Action::ActForMe` says, or nothing once
    /// the hand is over.
    fn act_for_me_label(&self) -> &'static str {
        match (self.game.hand_done, self.game.bidder().is_some(), self.act_for_me()) {
            (true, _, _) => "",
            (_, true, false) => "Bid for me",
            (_, true, true) => "Stop bidding for me",
            (_, false, false) => "Play for me",
            (_, false, true) => "Stop playing for me",
        }
    }

    fn cards_played(&self) -> usize {
        4 * (self.game.ns_tricks + self.game.ew_tricks) + self.game.current_trick().len()
    }

    /// The zero-based trick still on the table, including a completed
    /// trick until the next lead. The final trick goes straight to the strip.
    fn center_trick(&self) -> Option<usize> {
        if self.game.hand_done || self.game.played.is_empty() {
            return None;
        }
        self.cards_played().checked_sub(1).map(|played| played / 4)
    }

    fn auction_system(&self) -> impl DisplayAs<HTML> {
        let current = self.game.system;
        format_as!(HTML,
            "<div class=\"auction-system systems\">"
            if self.game.bids.is_empty() {
                "<details><summary>Bidding system</summary><div class=\"system-options\">"
                for system in robot::BiddingSystem::ALL {
                    "<button" if system == current { " disabled" }
                    else { Action::SetSystem(system) }
                    ">" system.name() "</button>"
                }
                "</div></details>"
            }
            "<a href=\"/booklet/" current.slug() "\" target=\"booklet\">" current.name() " booklet</a>"
            "</div>"
        )
    }

    /// The number, from 0, of the latest trick to leave the table: a
    /// finished trick stays in the middle until the next one is led.
    fn last_trick_number(&self) -> Option<usize> {
        let finished = self.game.tricks.len();
        let on_table = self.center_trick().is_some_and(|trick| trick < finished);
        (finished - usize::from(on_table)).checked_sub(1)
    }

    /// The latest trick to leave the table, if any.  The copy beside the
    /// table (`flying`) is where its cards fly to as they leave it.
    fn last_trick(&self, flying: bool) -> Option<impl DisplayAs<HTML> + '_> {
        let trick = self.last_trick_number()?;
        let me = self.seat;
        Some(format_as!(HTML,
            "<small>Last trick</small>"
            for seat in [me + 2, me + 1, me + 3, me] {
                if let Some((card, _, won)) = self.game.past_plays(seat).nth(trick) {
                    "<span" if won { " class=\"won\"" }
                    if flying { " style=\"--play-transition: " self.play_transition_name(seat, card, trick) "\"" }
                    ">" card "</span>"
                }
            }
        ))
    }

    /// A played card, on the table or in the strip of tricks, named for its
    /// flight, and marked when it may fly from a hand that the player can
    /// see, where it is only its rank.
    fn flight_card(&self, seat: Seat, card: Card, trick: usize) -> impl DisplayAs<HTML> + '_ {
        let from_hand = self.game.hand_visible_to(seat, self.seat);
        format_as!(HTML,
            "<span class=\"flight-card" if from_hand { " from-hand" } "\" style=\"--play-transition: "
            self.play_transition_name(seat, card, trick) "\">" card "</span>")
    }

    fn play_transition_name(&self, seat: Seat, card: Card, trick: usize) -> String {
        if self.game.hand_visible_to(seat, self.seat) {
            format!("played-{card:?}")
        } else {
            format!("played-{}-{trick}", seat.long_name())
        }
    }

    /// The hidden hand's next card starts behind its avatar. Once it is
    /// played, that position takes the name for the following trick.
    fn card_origin(&self, seat: Seat) -> Option<String> {
        let lead = self.game.lead?;
        if self.game.hand_done
            || self.game.hands[seat].is_empty()
            || self.game.hand_visible_to(seat, self.seat)
        {
            return None;
        }
        let already_played = seat - lead < self.game.current_trick().len();
        let next_trick = self.game.ns_tricks + self.game.ew_tricks + usize::from(already_played);
        Some(format!("played-{}-{next_trick}", seat.long_name()))
    }

    fn hand(&self, seat: Seat, place: &'static str) -> Hand<'a, '_> {
        Hand { player: self, seat, place }
    }

    /// What is at the top of the hand of `seat`: the player's name, on a
    /// square tile for their picture, which every seat has, in or out of a
    /// call, so that the table looks the same either way.
    fn tile(&self, seat: Seat) -> SeatTile {
        let kind = if seat == self.seat {
            TileKind::Mine
        } else if video::in_call(self.game, self.seat) && video::in_call(self.game, seat) {
            TileKind::Peer
        } else if self.game.names[seat].is_robot() {
            TileKind::Robot
        } else {
            TileKind::Absent
        };
        SeatTile {
            name: self.get_name(seat),
            seat,
            kind,
            persona: self.game.names[seat].persona(),
            theme: self.preferences.theme().slug,
            card_origin: self.card_origin(seat),
            counts: None,
        }
    }

    /// The picture of the robot's persona at `seat`, if a robot sits there.
    fn persona_picture(&self, seat: Seat) -> Option<String> {
        let persona = self.game.names[seat].persona()?;
        Some(avatar_url(self.preferences.theme().slug, persona))
    }

    /// The persona whose picture stands for each theme in the settings, the
    /// same one in all of them so that they can be compared, and another
    /// for each board.  The page picks another each time the settings are
    /// opened, from [`Player::persona_files`].
    fn theme_sample(&self) -> String {
        let personas: Vec<_> = robot::Persona::everyone().collect();
        personas[self.game.board as usize % personas.len()].file_name()
    }

    /// The file name of every persona's picture, with spaces between.
    fn persona_files(&self) -> String {
        robot::Persona::everyone().map(|p| p.file_name()).collect::<Vec<_>>().join(" ")
    }

    fn get_name(&self, seat: Seat) -> IsMe<PlayerName> {
        if self.seat == seat {
            IsMe::Me(self.game.names[seat].clone())
        } else {
            IsMe::Other(self.game.names[seat].clone(), seat)
        }
    }
}

/// What is at a seat, as a tile for a picture shows it.
#[derive(Clone, Copy)]
enum TileKind {
    /// The player's own.
    Mine,
    /// Someone in the call.
    Peer,
    /// A robot's.
    Robot,
    /// Someone who is not in the call, or nobody.
    Absent,
}

impl TileKind {
    /// What the page's styles and script know it by.
    fn class(self) -> &'static str {
        match self {
            TileKind::Mine => "mine",
            TileKind::Peer => "peer",
            TileKind::Robot => "robot",
            TileKind::Absent => "absent",
        }
    }

    /// The outline of the icon on a tile that has no picture.
    fn avatar(self) -> &'static str {
        match self {
            // Material Symbols "smart_toy".
            TileKind::Robot => "M160-360q-50 0-85-35t-35-85q0-50 35-85t85-35v-80q0-33 23.5-56.5T240-760h120q0-50 35-85t85-35q50 0 85 35t35 85h120q33 0 56.5 23.5T800-680v80q50 0 85 35t35 85q0 50-35 85t-85 35v160q0 33-23.5 56.5T720-120H240q-33 0-56.5-23.5T160-200v-160Zm200-80q25 0 42.5-17.5T420-500q0-25-17.5-42.5T360-560q-25 0-42.5 17.5T300-500q0 25 17.5 42.5T360-440Zm240 0q25 0 42.5-17.5T660-500q0-25-17.5-42.5T600-560q-25 0-42.5 17.5T540-500q0 25 17.5 42.5T600-440ZM360-280h240q17 0 28.5-11.5T640-320q0-17-11.5-28.5T600-360H360q-17 0-28.5 11.5T320-320q0 17 11.5 28.5T360-280Zm-120 80h480v-480H240v480Zm240-240Z",
            // Material Symbols "person".
            _ => "M480-480q-66 0-113-47t-47-113q0-66 47-113t113-47q66 0 113 47t47 113q0 66-47 113t-113 47ZM160-240v-32q0-34 17.5-62.5T224-378q62-31 126-46.5T480-440q66 0 130 15.5T736-378q29 15 46.5 43.5T800-272v32q0 33-23.5 56.5T720-160H240q-33 0-56.5-23.5T160-240Zm80 0h480v-32q0-11-5.5-20T700-306q-54-27-109-40.5T480-360q-56 0-111 13.5T260-306q-9 5-14.5 14t-5.5 20v32Zm240-320q33 0 56.5-23.5T560-640q0-33-23.5-56.5T480-720q-33 0-56.5 23.5T400-640q0 33 23.5 56.5T480-560Zm0-80Zm0 400Z",
        }
    }
}

/// The top of a hand: the name at a seat, on a tile for a picture, and then
/// the opening of the `cards` that the hand goes on to hold, which the hand
/// closes.  The page's script puts the
/// picture and the buttons in the tile, and keeps them across the redrawing
/// that replaces it.
struct SeatTile {
    name: IsMe<PlayerName>,
    seat: Seat,
    kind: TileKind,
    /// The persona that the robot is, whose picture is shown in place of the
    /// icon, and which the player clicks to choose another.
    persona: Option<&'static robot::Persona>,
    /// The theme of the personas' pictures, which the player chose.
    theme: &'static str,
    card_origin: Option<String>,
    /// The hand's points and whether its player is counting, if the player
    /// may see them.
    counts: Option<display_as::FormattedString<HTML>>,
}

impl SeatTile {
    fn with_counts(self, counts: Option<display_as::FormattedString<HTML>>) -> Self {
        SeatTile { counts, ..self }
    }

    /// Where the picture of `persona` is.
    fn avatar(&self, persona: &robot::Persona) -> String {
        avatar_url(self.theme, persona)
    }
}
#[with_template("[%" "%]" "seat-tile.html")]
impl DisplayAs<HTML> for SeatTile {}

/// Where the picture of `persona` is, in the pictures' `theme`.
fn avatar_url(theme: &str, persona: &robot::Persona) -> String {
    format!("/avatars/{theme}/{}.webp", persona.file_name())
}

/// The hand of `seat` at its `place` on the table ("top", "left", "right"
/// or "bottom"), as `player` sees it.
struct Hand<'a, 'b> {
    player: &'b Player<'a>,
    seat: Seat,
    place: &'static str,
}
#[with_template("[%" "%]" "hand.html")]
impl<'a, 'b> DisplayAs<HTML> for Hand<'a, 'b> {}

impl Hand<'_, '_> {
    /// What the hand's tile says of its points as dealt, and of whether its
    /// player is counting: every hand's points once the hand is done, and
    /// while it is played, those that Count for me shows me.
    fn counts(&self) -> Option<display_as::FormattedString<HTML>> {
        let game = self.player.game;
        let seat = self.seat;
        let h = game.original_hands[seat];
        let hcp = h.high_card_points();
        let lhcp = hcp + h.long_card_points();
        let points = || format_as!(HTML,
            "<span>" hcp " HCP</span><span>" lhcp " LHCP</span><span>" game.shcp_text(seat, h) "</span>");
        if game.hand_done {
            return Some(points());
        }
        let count_for_me = self.player.preferences.count_for_me;
        let counting = if seat == self.player.seat { count_for_me } else { game.count_for_me[seat] };
        let shown = count_for_me && !game.playable_cards(seat, self.player.seat).hand.is_empty();
        (counting || shown).then(|| format_as!(HTML,
            if counting { "<span>Counting</span>" } if shown { points() }))
    }
}

struct PlayerPage<'a>(Player<'a>);
#[with_template("[%" "%]" "player-page.html")]
impl<'a> DisplayAs<HTML> for PlayerPage<'a> {}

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
