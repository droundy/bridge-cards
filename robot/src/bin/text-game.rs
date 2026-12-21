//! Plays bridge in a terminal against robots, so that a tester (a person or
//! an AI) exercises the real bidding advice, the bid meanings (the page's
//! tooltips) and the contract play, not a re-implementation of them.  The
//! advice is printed as the HTML snippet that the web page is made of; the
//! rest (auction, hands, tricks, legal calls and cards) is compact text.
//!
//! ```text
//! text-game [play] [--seed N] [--hands N] [--system SYSTEM] [--seat SEAT]
//! text-game new  TABLE [--seed N] [--system SYSTEM] [--humans WHO] [--force]
//! text-game show TABLE --seat SEAT [--wait] [--timeout SECONDS]
//! text-game act  TABLE --seat SEAT [--after MOVES] CALL-OR-CARD
//! text-game result TABLE
//! ```
//!
//! `SYSTEM` is `sheets`, `sayc` or `two-over-one`, and `SEAT` is `north`,
//! `south` and so on (`n` and `s` do too).  `TEXT-GAME.md` is the guide to
//! playing it.
//!
//! **`play`** (the default) is a game at the terminal for one person, South
//! unless `--seat` says otherwise, reading calls and cards from stdin.
//! `--humans none` has the robots play all four seats, `--hands` times.
//!
//! **`new`, `show` and `act`** are for several people who each run one
//! command at a time against a table file, so that they need no pipes or
//! shared terminal.  `--humans` says who they are: `ns` (the default),
//! `ew`, `all`, `none` or seats such as `north,east`; the other seats are
//! robots.  A table is the seed, the system and the moves so far, as JSON,
//! and every command plays them again to find the position; the robots'
//! moves are in the file, so they are not chosen twice.  `act` takes a lock
//! on the table, so that one command at a time changes it.  The file holds
//! every hand, and so does the seed, so the people keep to their own seats on
//! trust.
//!
//! Each deal is that of a seed (`robot::datagen::deal`; random unless
//! `--seed` is given), so that a hand that shows a bug can be played again.
//! The seed deals the hands, so `new` prints it for whoever makes the table
//! and the other commands only when the hand is over.
//!
//! For experiments, `--advice full|short|none` sets how much of the bidding
//! advice is shown, `--player SEAT=LABEL` names who plays a seat in the table
//! file, and `result` prints a finished hand as JSON: the contract, the
//! scores, and what the bidding and the play cost North-South against best
//! play by everyone.
use bridge_deck::{Card, Cards, Suit};
use display_as::{format_as, DisplayAs, HTML};
use robot::knowledge::score_times;
use robot::{datagen, Action, Bid, BiddingSystem, BridgeAi, GameState, PlayerName, Seat};
use serde::{Deserialize, Serialize};
use std::io::{BufRead, Write};
use std::time::{Duration, Instant};

/// `thing` as the HTML snippet that the web page would send.
fn html<T: DisplayAs<HTML>>(thing: T) -> String {
    format_as!(HTML, "" thing).into_string()
}

/// `html` as the plain text that a reader sees: tags gone, the tags of blocks
/// and table cells as spaces, and runs of spaces as one.
fn plain(html: &str) -> String {
    let mut text = String::new();
    let mut rest = html;
    while let Some(open) = rest.find('<') {
        text.push_str(&rest[..open]);
        let close = rest[open..].find('>').map_or(rest.len(), |close| open + close + 1);
        let name = rest[open + 1..close].trim_start_matches('/').split([' ', '/', '>']).next().unwrap_or("");
        if ["p", "br", "div", "tr", "td", "th", "li", "ul", "table", "summary", "details"].contains(&name) {
            text.push(' ');
        }
        rest = &rest[close..];
    }
    text.push_str(rest);
    let text = text.replace("&amp;", "&").replace("&lt;", "<").replace("&gt;", ">").replace("&quot;", "\"").replace("&#x27;", "'");
    text.split_whitespace().collect::<Vec<_>>().join(" ")
}

/// A call as it is typed: `P`, `X`, `XX`, `1C`, `3NT`.
fn bid_text(bid: Bid) -> String {
    match bid {
        Bid::Pass => "P".to_string(),
        Bid::Double => "X".to_string(),
        Bid::Redouble => "XX".to_string(),
        Bid::Suit(level, suit) => format!("{level}{}", suit.latin()),
        Bid::NT(level) => format!("{level}NT"),
    }
}

/// A card as it is typed: rank then suit, as in `AS`, `TH`, `4C`.
fn card_text(card: Card) -> String {
    format!("{}{}", card.rankchar(), card.suit().latin())
}

/// The cards, highest suit and rank first.
fn sorted(cards: Cards) -> Vec<Card> {
    let mut cards: Vec<Card> = cards.collect();
    cards.sort_by_key(|card| std::cmp::Reverse((card.suit(), card.rank())));
    cards
}

/// A hand by suits, spades first: `S AK83 H J874 D - C 973`.
fn cards_text(cards: Cards) -> String {
    let suits: Vec<String> = Suit::ALL
        .iter()
        .rev()
        .map(|&suit| {
            let ranks: String = sorted(cards.in_suit(suit)).iter().map(|card| card.rankchar()).collect();
            format!("{} {}", suit.latin(), if ranks.is_empty() { "-" } else { &ranks })
        })
        .collect();
    suits.join(" ")
}

fn parse_suit(c: char) -> Option<Suit> {
    match c {
        'C' | '♣' => Some(Suit::Clubs),
        'D' | '♦' => Some(Suit::Diamonds),
        'H' | '♥' => Some(Suit::Hearts),
        'S' | '♠' => Some(Suit::Spades),
        _ => None,
    }
}

fn parse_rank(s: &str) -> Option<u8> {
    match s {
        "A" => Some(14),
        "K" => Some(13),
        "Q" => Some(12),
        "J" => Some(11),
        "T" | "10" => Some(10),
        _ => s.parse().ok().filter(|r| (2..=9).contains(r)),
    }
}

/// A card as `AS`, `10H`, `TH` (or with the suit first, `SA`).
fn parse_card(s: &str) -> Option<Card> {
    let s = s.trim().to_uppercase();
    let (first, last) = (s.chars().next()?, s.chars().last()?);
    if let Some(suit) = parse_suit(last) {
        Some(Card::new(suit, parse_rank(&s[..s.len() - last.len_utf8()])?))
    } else {
        Some(Card::new(parse_suit(first)?, parse_rank(&s[first.len_utf8()..])?))
    }
}

/// A call as `P`, `X`, `XX`, `1C`, `3N` or `3NT`.
fn parse_bid(s: &str) -> Option<Bid> {
    let s = s.trim().to_uppercase();
    match s.as_str() {
        "P" | "PASS" => return Some(Bid::Pass),
        "X" | "DOUBLE" => return Some(Bid::Double),
        "XX" | "REDOUBLE" => return Some(Bid::Redouble),
        _ => {}
    }
    let level = s.chars().next()?.to_digit(10)? as usize;
    match &s[1..] {
        "N" | "NT" => Some(Bid::NT(level)),
        strain => {
            let mut chars = strain.chars();
            let suit = parse_suit(chars.next()?)?;
            chars.next().is_none().then_some(Bid::Suit(level, suit))
        }
    }
}

/// A seat as `north` or `n`, in any case.
fn parse_seat(s: &str) -> Option<Seat> {
    match s.to_lowercase().as_str() {
        "n" | "north" => Some(Seat::North),
        "e" | "east" => Some(Seat::East),
        "s" | "south" => Some(Seat::South),
        "w" | "west" => Some(Seat::West),
        _ => None,
    }
}

/// The seats that `--humans` names: `ns`, `ew`, `all`, `none` or seats
/// separated by commas.
fn parse_seats(s: &str) -> Option<Vec<Seat>> {
    match s.to_lowercase().as_str() {
        "ns" => Some(vec![Seat::South, Seat::North]),
        "ew" => Some(vec![Seat::West, Seat::East]),
        "all" => Some(Seat::ALL.to_vec()),
        "none" => Some(Vec::new()),
        list => list.split(',').map(parse_seat).collect(),
    }
}

/// A seat as a sentence names it, so that a reader knows what to type for
/// `--seat`.
fn seat_label(seat: Seat) -> String {
    format!("{} ({})", seat.name(), seat.long_name())
}

/// The order that the page lays the hands out in.
const DISPLAY_ORDER: [Seat; 4] = [Seat::North, Seat::West, Seat::East, Seat::South];

/// Every call, from pass up to 7NT.
fn all_calls() -> Vec<Bid> {
    let mut calls = vec![Bid::Pass, Bid::Double, Bid::Redouble];
    for level in 1..=7 {
        calls.extend(Suit::ALL.iter().map(|&suit| Bid::Suit(level, suit)));
        calls.push(Bid::NT(level));
    }
    calls
}

/// How much of the bidding advice a player is shown, which is a setting of
/// an experiment as much as of the display: a player who follows the advice
/// is partly measuring it.
#[derive(Clone, Copy, Default, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
enum Advice {
    /// The page's HTML, with a table of every bid.
    #[default]
    Full,
    /// The hand's summary and the suggested bid, as text.
    Short,
    /// None.
    None,
}

/// A deal and the moves made in it so far: all that a table file holds, and
/// the facts of the experiment that it was part of.
#[derive(Default, Serialize, Deserialize)]
struct Table {
    seed: u64,
    system: BiddingSystem,
    /// The seats that people play; the robots play the others.
    humans: Vec<Seat>,
    /// Every call and play so far, the robots' too.
    moves: Vec<Action>,
    /// What to call each of the people, such as a model and its settings, by
    /// the name of the seat.
    #[serde(default)]
    players: std::collections::BTreeMap<String, String>,
    #[serde(default)]
    advice: Advice,
    /// Whether the robots played by the play model, or at random.
    #[serde(default)]
    play_model: bool,
}

/// A table and the game that its moves have led to.
struct Session {
    table: Table,
    game: GameState<()>,
}

impl Session {
    /// The game of `table`, by playing its moves again.
    fn new(mut table: Table) -> Session {
        let (hands, dealer) = datagen::deal(table.seed);
        let mut game = GameState::<()>::new();
        game.hands = hands;
        game.original_hands = hands;
        game.dealer = dealer;
        game.system = table.system;
        // The robots read a human's opening lead as no one's convention, as
        // the server tells them to (`GameState::starting`).
        for &seat in &table.humans {
            game.names[seat] = PlayerName::Human(seat.long_name().to_string());
        }
        let moves = std::mem::take(&mut table.moves);
        let mut session = Session { table, game };
        for action in &moves {
            session.record(action);
        }
        session
    }

    /// The seat that has to call or play, or `None` when the hand is over.
    /// A declarer acts for the dummy, so the seat that acts is not always
    /// the seat that holds the card.
    fn actor(&self) -> Option<Seat> {
        self.game.turn()
    }

    /// Makes `action` and keeps it among the moves.
    fn record(&mut self, action: &Action) {
        match action {
            Action::Bid(_, bid) => {
                self.game.bids.push(*bid);
                if self.game.bidder().is_none() {
                    self.game.start_play();
                }
            }
            Action::Play(_, card) => self.game.play(*card),
            _ => return,
        }
        self.table.moves.push(action.clone());
    }

    /// Lets the robots make every move up to the first that a person has to
    /// make, or to the end of the hand.
    fn advance(&mut self) {
        let system = self.table.system;
        let mut robot: Option<BridgeAi> = None;
        while let Some(seat) = self.actor().filter(|seat| !self.table.humans.contains(seat)) {
            let robot = robot.get_or_insert_with(|| BridgeAi::with_system(system));
            let legal = self.game.could_be_played();
            let action = match robot.play(&self.game) {
                Action::Bid(_, bid) if self.game.bid_is_legal(seat, bid) => Action::Bid(seat, bid),
                Action::Play(playing, card) if legal.contains(card) => Action::Play(playing, card),
                other => {
                    println!("Error: {} chose the illegal {other:?}", seat.name());
                    if self.game.bidder().is_some() {
                        Action::Bid(seat, Bid::Pass)
                    } else {
                        Action::Play(self.game.hand_playing().unwrap(), legal.clone().next().unwrap())
                    }
                }
            };
            self.record(&action);
        }
    }

    /// What `me` is asked to type.
    fn prompt(&self, me: Seat) -> String {
        match self.game.bidder() {
            Some(_) => "Your call:".to_string(),
            None => match self.game.hand_playing() {
                Some(playing) if playing != me => format!("Card from {}'s hand:", playing.name()),
                _ => "Your card:".to_string(),
            },
        }
    }

    /// The move that `text` makes for `me`, if it is one that `me` may make.
    fn parse_action(&self, me: Seat, text: &str) -> Result<Action, String> {
        if self.actor() != Some(me) {
            return Err(format!("It is not your move: {}", self.status(me)));
        }
        if self.game.bidder().is_some() {
            let bid = parse_bid(text).ok_or("Not a call: try P, X, XX, 1C, 3NT")?;
            if self.game.bid_is_legal(me, bid) {
                Ok(Action::Bid(me, bid))
            } else {
                Err(format!("{} is not legal now", bid_text(bid)))
            }
        } else {
            let card = parse_card(text).ok_or("Not a card: try AS, TH, 10H, 4C")?;
            let playing = self.game.hand_playing().unwrap();
            if self.game.playable_cards(playing, me).playable.contains(card) {
                Ok(Action::Play(playing, card))
            } else {
                Err(format!("{} cannot be played now", card_text(card)))
            }
        }
    }

    /// Whose move it is, for anyone.
    fn whose_move(&self) -> String {
        match self.actor() {
            None => "The hand is over.".to_string(),
            Some(seat) => format!("Waiting for {}.", seat_label(seat)),
        }
    }

    /// Whose move it is, as `me` is told.
    fn status(&self, me: Seat) -> String {
        match self.actor() {
            Some(seat) if seat == me => format!(
                "It is your move, {} (--after {}). {}",
                seat_label(me),
                self.table.moves.len(),
                self.prompt(me)
            ),
            _ => self.whose_move(),
        }
    }

    /// Names the deal.  The seed deals the same hands again, so it is shown
    /// only to whoever makes the table, and to everyone when the hand is over.
    fn header(&self, show_seed: bool) {
        let seed = if show_seed { format!(" {}", self.table.seed) } else { String::new() };
        println!(
            "Deal{seed}: dealer {}, bidding system {}",
            self.game.dealer.name(),
            self.table.system.name()
        );
    }

    /// Everything about a finished hand, which nobody needs to keep secret.
    fn show_over(&self) {
        show_history(&self.game);
        show_result(&self.game);
        println!("Seed: {}", self.table.seed);
    }

    /// What `me` sees of a hand in progress.
    fn view(&self, me: Seat) {
        if self.game.bidder().is_some() {
            show_auction(&self.game);
            show_bidding(&self.game, me, self.table.advice);
        } else {
            show_play(&self.game, me);
        }
    }

    /// Everything that `me` is to see now, and whose move it is.
    fn show(&self, me: Seat) {
        if self.game.hand_done {
            self.show_over();
        } else {
            self.view(me);
        }
        println!("Status: {}", self.status(me));
    }
}

/// The auction as rows of four calls under the seats' letters, then what
/// each call that has a meaning means (the page's tooltips), as plain text.
fn show_auction(game: &GameState<()>) {
    println!("Auction, dealer {}:", game.dealer.name());
    let row = |cells: Vec<String>| println!("{}", cells.iter().map(|c| format!("{c:<5}")).collect::<String>().trim_end());
    row((0..4).map(|i| (game.dealer + i).name().to_string()).collect());
    for calls in game.bids.chunks(4) {
        row(calls.iter().map(|&bid| bid_text(bid)).collect());
    }
    for (i, &bid) in game.bids.iter().enumerate() {
        if let Some(meaning) = game.bid_convention(&game.bids[..=i]) {
            println!("{} {}: {}", (game.dealer + i).name(), bid_text(bid), plain(&html(meaning)));
        }
    }
}

/// The hand of `me` and, when it is `me`'s call, the advice (as the page
/// shows it) and the calls that may be made.
fn show_bidding(game: &GameState<()>, me: Seat, advice: Advice) {
    println!("Your hand ({}): {}", me.name(), cards_text(game.hands[me]));
    if game.bidder() != Some(me) {
        return;
    }
    if let (Some(text), true) = (game.bidding_advice(me), advice != Advice::None) {
        let text = html(text);
        if advice == Advice::Full {
            println!("<div class=\"advice\">{text}</div>");
        } else {
            // What comes before the table of every bid.
            println!("Advice: {}", plain(text.split("<table").next().unwrap_or(&text)).trim_start_matches("Bidding advice "));
        }
    }
    let legal: Vec<String> = all_calls()
        .into_iter()
        .filter(|&bid| game.bid_is_legal(me, bid))
        .map(bid_text)
        .collect();
    println!("Legal calls: {}", legal.join(" "));
}

/// The contract, the hands that `me` can see, the tricks so far and, when it
/// is `me`'s move, the cards that may be played.
fn show_play(game: &GameState<()>, me: Seat) {
    let calls: Vec<String> = game.bids.iter().map(|&bid| bid_text(bid)).collect();
    println!("Auction from {}: {}", game.dealer.name(), calls.join(" "));
    if let (Some(declarer), Some(dummy)) = (game.find_declarer(), game.dummy()) {
        println!("Declarer {}, dummy {}. Tricks: NS {}, EW {}.", declarer.name(), dummy.name(), game.ns_tricks, game.ew_tricks);
    }
    for seat in DISPLAY_ORDER {
        let label = if seat == me { " (you)" } else if Some(seat) == game.dummy() { " (dummy)" } else { "" };
        if game.hand_visible_to(seat, me) {
            println!("{}{label}: {}", seat.name(), cards_text(game.hands[seat]));
        } else {
            println!("{}{label}: {} cards", seat.name(), game.hands[seat].len());
        }
    }
    show_history(game);
    let current = game.current_trick();
    match game.lead {
        Some(lead) if !current.is_empty() => {
            let cards: Vec<String> = current.iter().enumerate().map(|(i, &card)| format!("{} {}", (lead + i).name(), card_text(card))).collect();
            println!("This trick: {}", cards.join(", "));
        }
        Some(lead) => println!("This trick: {} leads", lead.name()),
        None => {}
    }
    if let Some(playing) = game.hand_playing().filter(|_| game.turn() == Some(me)) {
        let legal: Vec<String> = sorted(game.could_be_played()).into_iter().map(card_text).collect();
        println!("Legal cards from {}'s hand: {}", playing.name(), legal.join(" "));
    }
}

/// The tricks played so far, one to a line: the cards from the leader on, and
/// the winner.
fn show_history(game: &GameState<()>) {
    for (i, (leader, cards)) in game.tricks.iter().enumerate() {
        let winner = *leader + bridge_solver::winner_so_far(cards, game.trump());
        let cards: Vec<String> = cards
            .iter()
            .enumerate()
            .map(|(j, &card)| format!("{} {}", (*leader + j).name(), card_text(card)))
            .collect();
        println!("Trick {}: {}; {} won", i + 1, cards.join(", "), winner.name());
    }
}

/// The contract of a finished hand and how it was played.
struct Played {
    bid: Bid,
    /// 1, 2 when doubled or 4 when redoubled.
    times: i32,
    level: usize,
    strain: Option<Suit>,
    declarer: Seat,
    tricks: usize,
}

impl Played {
    /// What the declaring side scores, not vulnerable, with `tricks`.
    fn declarer_score(&self, tricks: usize) -> i32 {
        score_times(self.level, self.strain, self.times, tricks)
    }

    /// [`Played::declarer_score`] for North-South.
    fn ns_score(&self, tricks: usize) -> i32 {
        let score = self.declarer_score(tricks);
        if self.declarer.is_north_south() { score } else { -score }
    }

    /// `X` or `XX` when the contract was doubled or redoubled.
    fn doubling(&self) -> &'static str {
        ["", "X", "", "XX"][self.times as usize - 1]
    }
}

/// The contract that the auction ended in and what it took, or `None` when
/// the hand was passed out or is not over.
fn played(game: &GameState<()>) -> Option<Played> {
    let last = game.bids.iter().rposition(|b| b.is_contract())?;
    let after = &game.bids[last..];
    let times = if after.contains(&Bid::Redouble) {
        4
    } else if after.contains(&Bid::Double) {
        2
    } else {
        1
    };
    let (level, strain) = match game.bids[last] {
        Bid::Suit(level, suit) => (level, Some(suit)),
        Bid::NT(level) => (level, None),
        _ => unreachable!(),
    };
    Some(Played { bid: game.bids[last], times, level, strain, declarer: game.find_declarer()?, tricks: game.declarer_tricks()? })
}

/// The result of a finished hand: every hand as dealt, the contract and the
/// score.
fn show_result(game: &GameState<()>) {
    show_auction(game);
    for seat in DISPLAY_ORDER {
        println!("{} dealt: {}", seat.name(), cards_text(game.original_hands[seat]));
    }
    match played(game) {
        Some(played) => println!(
            "Result: {}{} by {} took {} tricks. Score for North-South {}, East-West {} (not vulnerable).",
            bid_text(played.bid),
            played.doubling(),
            played.declarer.name(),
            played.tricks,
            played.ns_score(played.tricks),
            -played.ns_score(played.tricks)
        ),
        None => println!("Result: passed out."),
    }
}

/// Reads lines until `parse` accepts one; `None` when the player quits.
fn ask<T>(prompt: &str, mut parse: impl FnMut(&str) -> Result<T, String>) -> Option<T> {
    let stdin = std::io::stdin();
    loop {
        println!("{prompt}");
        std::io::stdout().flush().ok();
        let mut line = String::new();
        if stdin.lock().read_line(&mut line).ok()? == 0 || line.trim() == "q" {
            return None;
        }
        match parse(&line) {
            Ok(value) => return Some(value),
            Err(message) => println!("Error: {message}"),
        }
    }
}

/// Plays one hand at the terminal, as `humans` (none or one); `false` if the player quit.
fn play_hand(table: Table) -> bool {
    let mut session = Session::new(table);
    session.header(false);
    loop {
        session.advance();
        let Some(me) = session.actor() else { break };
        session.view(me);
        let Some(action) = ask(&session.prompt(me), |line| session.parse_action(me, line)) else {
            return false;
        };
        session.record(&action);
    }
    session.show_over();
    true
}

/// Reports a mistake of the command line or of the table and ends the
/// program, with the message where a reader of the output sees it.
fn die(message: impl std::fmt::Display, code: i32) -> ! {
    println!("Error: {message}");
    std::process::exit(code)
}

fn load(file: &str) -> Session {
    let text = std::fs::read_to_string(file).unwrap_or_else(|e| die(format!("{file}: {e}"), 1));
    let table = serde_json::from_str(&text).unwrap_or_else(|e| die(format!("{file}: {e}"), 1));
    Session::new(table)
}

/// Writes the table whole or not at all, so that a partner reading it at the
/// same moment never sees half of it.
fn save(file: &str, table: &Table) {
    let temporary = format!("{file}.tmp");
    let text = serde_json::to_string_pretty(table).unwrap();
    std::fs::write(&temporary, text)
        .and_then(|()| std::fs::rename(&temporary, file))
        .unwrap_or_else(|e| die(format!("{file}: {e}"), 1));
}

/// The number that a flag is given.
fn number(flag: &str, text: String) -> u64 {
    text.parse().unwrap_or_else(|_| die(format!("{flag} is a whole number, not {text}"), 1))
}

/// Holds the table's lock until dropped, so that one command at a time
/// changes it.
fn lock(file: &str) -> std::fs::File {
    let lock = std::fs::File::create(format!("{file}.lock")).unwrap_or_else(|e| die(format!("{file}.lock: {e}"), 1));
    lock.lock().unwrap_or_else(|e| die(format!("{file}.lock: {e}"), 1));
    lock
}

#[derive(Default)]
struct Options {
    seed: Option<u64>,
    hands: Option<u64>,
    system: BiddingSystem,
    seat: Option<Seat>,
    after: Option<usize>,
    humans: Option<Vec<Seat>>,
    wait: bool,
    timeout: Option<u64>,
    force: bool,
    advice: Option<Advice>,
    players: Vec<(Seat, String)>,
    /// What is left once the command and the flags are taken out.
    words: Vec<String>,
}

impl Options {
    fn parse(args: impl Iterator<Item = String>) -> Options {
        let mut args = args;
        let mut options = Options::default();
        while let Some(arg) = args.next() {
            let mut value = || args.next().unwrap_or_else(|| die(format!("{arg} needs a value"), 1));
            match arg.as_str() {
                "--seed" => options.seed = Some(number(&arg, value())),
                "--hands" => options.hands = Some(number(&arg, value())),
                "--timeout" => options.timeout = Some(number(&arg, value())),
                "--after" => options.after = Some(number(&arg, value()) as usize),
                "--seat" => {
                    let wanted = value();
                    options.seat = Some(parse_seat(&wanted).unwrap_or_else(|| die(format!("no seat {wanted}"), 1)));
                }
                "--humans" => {
                    let wanted = value();
                    options.humans = Some(parse_seats(&wanted).unwrap_or_else(|| die(format!("no seats {wanted}"), 1)));
                }
                "--system" => {
                    let wanted = value();
                    options.system = BiddingSystem::ALL
                        .into_iter()
                        .find(|s| s.slug() == wanted || s.name().eq_ignore_ascii_case(&wanted))
                        .unwrap_or_else(|| die(format!("unknown system {wanted}"), 1));
                }
                "--advice" => {
                    options.advice = Some(match value().as_str() {
                        "full" => Advice::Full,
                        "short" => Advice::Short,
                        "none" => Advice::None,
                        other => die(format!("--advice is full, short or none, not {other}"), 1),
                    });
                }
                "--player" => {
                    let wanted = value();
                    let (seat, label) = wanted.split_once('=').unwrap_or_else(|| die("--player is SEAT=LABEL", 1));
                    let seat = parse_seat(seat).unwrap_or_else(|| die(format!("no seat {seat}"), 1));
                    options.players.push((seat, label.to_string()));
                }
                "--wait" => options.wait = true,
                "--force" => options.force = true,
                flag if flag.starts_with("--") => die(format!("unknown flag {flag}"), 1),
                _ => options.words.push(arg),
            }
        }
        options
    }

    /// A seed, the one that was asked for or a random one.
    fn seed(&self) -> u64 {
        self.seed.unwrap_or_else(|| rand::random::<u32>().into())
    }

    /// A table of the deal of `seed` with `humans` for the people, set as the
    /// flags say.
    fn table(&self, seed: u64, humans: Vec<Seat>) -> Table {
        Table {
            seed,
            system: self.system,
            humans,
            players: self.players.iter().map(|(seat, label)| (seat.long_name().to_string(), label.clone())).collect(),
            advice: self.advice.unwrap_or_default(),
            play_model: robot::has_play_model(),
            ..Table::default()
        }
    }

    /// The table file, the first word.
    fn file(&self) -> &str {
        self.words.first().map_or_else(|| die("which table file?", 1), String::as_str)
    }

    /// The seat of `--seat`, which must be one of the table's people.
    fn seat_of(&self, session: &Session) -> Seat {
        let me = self.seat.unwrap_or_else(|| die("--seat is needed", 1));
        if !session.table.humans.contains(&me) {
            die(format!("{} is a robot's seat", seat_label(me)), 1);
        }
        me
    }
}

/// `text-game new`: a table with the robots' first moves made.
fn new_table(options: &Options) {
    let file = options.file();
    let _lock = lock(file);
    if std::path::Path::new(file).exists() && !options.force {
        die(format!("{file} exists (--force replaces it)"), 1);
    }
    let humans = options.humans.clone().unwrap_or_else(|| parse_seats("ns").unwrap());
    let mut session = Session::new(options.table(options.seed(), humans));
    session.header(true);
    session.advance();
    save(file, &session.table);
    if session.actor().is_none() {
        session.show_over();
    }
    println!("Status: {}", session.whose_move());
}

/// `text-game show`: what a seat sees, after waiting for its move if asked.
fn show_table(options: &Options) {
    let file = options.file();
    let started = Instant::now();
    let limit = Duration::from_secs(options.timeout.unwrap_or(600));
    loop {
        let session = load(file);
        if options.seat.is_none() {
            // Whoever has no seat sees only whose move it is, and the result
            // of a finished hand.
            session.header(false);
            if session.actor().is_none() {
                session.show_over();
            }
            return println!("Status: {}", session.whose_move());
        }
        let me = options.seat_of(&session);
        if !options.wait || session.actor().is_none_or(|actor| actor == me) {
            session.header(false);
            return session.show(me);
        }
        if started.elapsed() > limit {
            println!("Status: Timed out. {}", session.status(me));
            std::process::exit(2);
        }
        std::thread::sleep(Duration::from_millis(200));
    }
}

/// `text-game act`: a call or a play for a seat, then the robots' moves.
fn act(options: &Options) {
    let file = options.file();
    let lock = lock(file);
    let mut session = load(file);
    let me = options.seat_of(&session);
    // A retry of a move that was made, whose output was lost, must not make
    // the next one.
    if let Some(after) = options.after.filter(|&after| after != session.table.moves.len()) {
        die(format!("The table is not after {after} moves any more. {}", session.status(me)), 1);
    }
    let text = options.words[1..].join(" ");
    let action = session.parse_action(me, &text).unwrap_or_else(|e| die(e, 1));
    session.header(false);
    session.record(&action);
    session.advance();
    save(file, &session.table);
    drop(lock);
    session.show(me);
}

/// The strains, in the order of [`double_dummy`]'s columns.
const STRAINS: [Option<Suit>; 5] = [Some(Suit::Clubs), Some(Suit::Diamonds), Some(Suit::Hearts), Some(Suit::Spades), None];

fn strain_text(strain: Option<Suit>) -> String {
    strain.map_or("NT".to_string(), |suit| suit.latin().to_string())
}

/// The tricks that each seat's side takes as declarer, by seat and then by
/// [`STRAINS`], with best play by everyone, the opening lead too.
fn double_dummy(game: &GameState<()>) -> [[usize; 5]; 4] {
    let mut tricks = [[0; 5]; 4];
    for (column, strain) in STRAINS.into_iter().enumerate() {
        let mut solver = bridge_solver::DoubleDummy::new(strain);
        for seat in Seat::ALL {
            tricks[seat as usize][column] = datagen::before_the_lead(game.original_hands, seat, 7, &mut solver);
        }
    }
    tricks
}

/// The most that `seats` score as declarer with a contract that best play
/// makes, as the contract's text, its declarer and its score.
fn best_makeable(tricks: &[[usize; 5]; 4], seats: [Seat; 2]) -> Option<(String, Seat, i32)> {
    seats
        .into_iter()
        .flat_map(|seat| STRAINS.into_iter().enumerate().map(move |(column, strain)| (seat, strain, tricks[seat as usize][column])))
        .filter(|&(_, _, made)| made >= 7)
        .map(|(seat, strain, made)| (format!("{}{}", made - 6, strain_text(strain)), seat, score_times(made - 6, strain, 1, made)))
        .max_by_key(|&(_, _, score)| score)
}

/// `text-game result`: the facts of a finished hand as JSON, and what the
/// bidding and the play cost North-South against best play by everyone: the
/// score of the best contract that either side makes, the score of the contract
/// that was reached if it took the tricks that best play takes, and the score
/// that it did take.  A negative cost is a gain.
fn result(options: &Options) {
    let session = load(options.file());
    let game = &session.game;
    if session.actor().is_some() {
        die("The hand is not over.", 1);
    }
    let tricks = double_dummy(game);
    let ns_best = best_makeable(&tricks, [Seat::South, Seat::North]);
    let ew_best = best_makeable(&tricks, [Seat::West, Seat::East]);
    let best = match (&ns_best, &ew_best) {
        (Some(ns), Some(ew)) => Some(if ns.2 >= -ew.2 { (ns.clone(), "NS") } else { ((ew.0.clone(), ew.1, -ew.2), "EW") }),
        (Some(ns), None) => Some((ns.clone(), "NS")),
        (None, Some(ew)) => Some(((ew.0.clone(), ew.1, -ew.2), "EW")),
        (None, None) => None,
    };
    let played = played(game);
    let ns_score = played.as_ref().map_or(0, |p| p.ns_score(p.tricks));
    let column = |strain| STRAINS.iter().position(|&s| s == strain).unwrap();
    let ns_dd_score = played.as_ref().map_or(0, |p| p.ns_score(tricks[p.declarer as usize][column(p.strain)]));
    let ns_best_score = best.as_ref().map_or(0, |(best, _)| best.2);
    let table = &session.table;
    let value = serde_json::json!({
        "seed": table.seed,
        "system": table.system.name(),
        "dealer": game.dealer.name(),
        "players": table.players,
        "humans": table.humans.iter().map(|seat| seat.long_name()).collect::<Vec<_>>(),
        "advice": match table.advice { Advice::Full => "full", Advice::Short => "short", Advice::None => "none" },
        "play_model": table.play_model,
        "moves": table.moves.len(),
        "auction": game.bids.iter().map(|&bid| bid_text(bid)).collect::<Vec<_>>(),
        "contract": played.as_ref().map(|p| serde_json::json!({
            "bid": format!("{}{}", bid_text(p.bid), p.doubling()),
            "declarer": p.declarer.name(),
            "tricks": p.tricks,
            "double_dummy_tricks": tricks[p.declarer as usize][column(p.strain)],
        })),
        "ns_score": ns_score,
        "ns_double_dummy_score": ns_dd_score,
        "best_makeable": best.as_ref().map(|((bid, declarer, _), side)| serde_json::json!({
            "side": side, "bid": bid, "declarer": declarer.name(), "ns_score": ns_best_score,
        })),
        "ns_bidding_cost": ns_best_score - ns_dd_score,
        "ns_play_cost": ns_dd_score - ns_score,
    });
    println!("{}", serde_json::to_string_pretty(&value).unwrap());
}

/// `text-game play`: a game at the terminal for one person, or for none.
fn play(options: &Options) {
    let humans = match &options.humans {
        None => vec![options.seat.unwrap_or(Seat::South)],
        Some(humans) if humans.len() <= 1 => humans.clone(),
        Some(_) => die("play has one person at most: --humans none, or --seat", 1),
    };
    let seed = options.seed();
    for i in 0..options.hands.unwrap_or(1) {
        if !play_hand(options.table(seed + i, humans.clone())) {
            break;
        }
    }
}

fn main() {
    let mut args = std::env::args().skip(1).peekable();
    let command = args.next_if(|arg| ["play", "new", "show", "act", "result"].contains(&arg.as_str()));
    let options = Options::parse(args);
    match command.as_deref() {
        Some("new") => new_table(&options),
        Some("show") => show_table(&options),
        Some("act") => act(&options),
        Some("result") => result(&options),
        _ => play(&options),
    }
}
