//! Plays bridge in a terminal against robots, printing everything as the
//! HTML snippets that the web page is made of, so that a tester (a person
//! or an AI) exercises the real bidding advice, the bid meanings (the
//! tooltips) and the contract play, not a re-implementation of them.
//!
//! ```text
//! text-game [play] [--seed N] [--hands N] [--system SYSTEM] [--seat SEAT]
//! text-game new  TABLE [--seed N] [--system SYSTEM] [--humans WHO] [--force]
//! text-game show TABLE --seat SEAT [--wait] [--timeout SECONDS]
//! text-game act  TABLE --seat SEAT CALL-OR-CARD
//! ```
//!
//! `SYSTEM` is `sheets`, `sayc` or `two-over-one`, and `SEAT` is `north`,
//! `south` and so on (`n` and `s` do too).
//!
//! **`play`** (the default) is a game at the terminal: you are South (or
//! `--seat`), and the three robots are the others.  Type calls as `P`, `X`, `XX`, `1C`,
//! `2H`, `3N` or `3NT`, and cards as `AS`, `TH`, `10H` or `4C`; `q` quits.
//! With `--humans none` the robots play all four seats, for as many `--hands`
//! as you like, and nobody is asked anything.
//! When South is dummy the declarer plays South's cards, and when South is
//! declarer you play North's too.
//!
//! **`new`, `show` and `act`** are for partners who each run one command at
//! a time against a table file, so that they need no pipes or shared
//! terminal.  `--humans` says who the people are: `ns` (the default, so that
//! East and West are robots), `ew` (North and South are robots), `all` (four
//! people, two teams, no robots), `none` (robots only: `new` plays the whole
//! hand, and `show TABLE` without `--seat` shows it once it is over), or seats
//! such as `north,east`.  A table is the
//! seed, the system and the moves so far, as JSON, and every command plays
//! them again to find the position (a robot's moves are in the file, so
//! they are not chosen twice).  `new` deals and lets the robots move until
//! a partner has to; `show` prints what one seat may see and whose move it
//! is, and with `--wait` does not return until it is that seat's move or the
//! hand is over; `act` makes a call or plays a card for a seat whose move it
//! is, lets the robots move, and prints the same as `show`.  The file holds
//! every hand, so the partners keep to their own seats on trust.
//!
//! Each deal is that of a seed (`robot::datagen::deal`; random unless
//! `--seed` is given), which the header names, so that a hand that shows a
//! bug can be played again.
use bridge_deck::{Card, Suit};
use display_as::{format_as, DisplayAs, HTML};
use robot::knowledge::score_times;
use robot::{
    datagen, Action, AuctionTable, Bid, BiddingSystem, BridgeAi, GameState, PlayerName, Seat,
    TrickCards,
};
use serde::{Deserialize, Serialize};
use std::io::{BufRead, Write};
use std::time::{Duration, Instant};

/// `thing` as the HTML snippet that the web page would send.
fn html<T: DisplayAs<HTML>>(thing: T) -> String {
    format_as!(HTML, "" thing).into_string()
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
    let (n, e, s_, w) = (Seat::North, Seat::East, Seat::South, Seat::West);
    let mut seats = match s.to_lowercase().as_str() {
        "ns" => vec![s_, n],
        "ew" => vec![w, e],
        "all" => vec![s_, w, n, e],
        "none" => Vec::new(),
        list => list.split(',').map(parse_seat).collect::<Option<Vec<_>>>()?,
    };
    seats.dedup();
    Some(seats)
}

/// A seat as a sentence names it, so that a reader knows what to type for
/// `--seat`.
fn seat_label(seat: Seat) -> String {
    format!("{} ({})", seat.name(), seat.long_name())
}

/// Every call, from pass up to 7NT.
fn all_calls() -> Vec<Bid> {
    let mut calls = vec![Bid::Pass, Bid::Double, Bid::Redouble];
    for level in 1..=7 {
        calls.extend(Suit::ALL.iter().map(|&suit| Bid::Suit(level, suit)));
        calls.push(Bid::NT(level));
    }
    calls
}

/// A deal and the moves made in it so far: all that a table file holds.
#[derive(Serialize, Deserialize)]
struct Table {
    seed: u64,
    system: BiddingSystem,
    /// The seats that people play; the robots play the others.
    humans: Vec<Seat>,
    /// Every call and play so far, the robots' too.
    moves: Vec<Action>,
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
        if self.game.hand_done {
            None
        } else {
            self.game.bidder().or_else(|| self.game.turn())
        }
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

    /// [`Session::record`], and says what was done.
    fn make(&mut self, action: &Action) {
        self.record(action);
        match action {
            Action::Bid(seat, bid) => {
                println!("<div class=\"call\">{} bids {}</div>", seat.name(), html(*bid));
                if self.game.bidder().is_none() {
                    self.show_contract();
                }
            }
            Action::Play(seat, card) => {
                println!("<div class=\"play\">{} plays {}</div>", seat.name(), html(*card));
            }
            _ => {}
        }
    }

    /// Says who is declarer when the auction ends.
    fn show_contract(&self) {
        if let (Some(declarer), Some(dummy), Some(lead)) =
            (self.game.find_declarer(), self.game.dummy(), self.game.lead)
        {
            println!(
                "<div class=\"contract\">Declarer {}, dummy {}, {} leads.</div>",
                declarer.name(),
                dummy.name(),
                lead.name()
            );
        }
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
                    println!("<div class=\"error\">{} chose the illegal {other:?}</div>", seat.name());
                    if self.game.bidder().is_some() {
                        Action::Bid(seat, Bid::Pass)
                    } else {
                        Action::Play(self.game.hand_playing().unwrap(), legal.clone().next().unwrap())
                    }
                }
            };
            self.make(&action);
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
                Err(format!("{} is not legal now", html(bid)))
            }
        } else {
            let card = parse_card(text).ok_or("Not a card: try AS, TH, 10H, 4C")?;
            let playing = self.game.hand_playing().unwrap();
            if self.game.playable_cards(playing, me).playable.contains(card) {
                Ok(Action::Play(playing, card))
            } else {
                Err(format!("{} cannot be played now", html(card)))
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
            Some(seat) if seat == me => format!("It is your move, {}. {}", seat_label(me), self.prompt(me)),
            _ => self.whose_move(),
        }
    }

    fn header(&self) {
        println!(
            "<h2>Deal {}: dealer {}, bidding system {}</h2>",
            self.table.seed,
            self.game.dealer.name(),
            self.table.system.name()
        );
    }

    /// Everything about a finished hand, which nobody needs to keep secret.
    fn show_over(&self) {
        show_history(&self.game);
        show_result(&self.game);
    }

    /// Everything that `me` is to see now, and whose move it is.
    fn show(&self, me: Seat) {
        if self.game.hand_done {
            self.show_over();
        } else if self.game.bidder().is_some() {
            show_bidding(&self.game, me);
        } else {
            show_play(&self.game, me);
        }
        println!("<div class=\"status\">{}</div>", self.status(me));
    }
}

/// The auction, the hand of `me` and, when it is `me`'s call, the advice
/// and the calls that may be made.
fn show_bidding(game: &GameState<()>, me: Seat) {
    println!("<div class=\"auction\">{}</div>", html(AuctionTable(game)));
    println!(
        "<div class=\"hand\" id=\"{}\">{} (you): {}</div>",
        me.long_name(),
        me.name(),
        html(game.playable_cards(me, me))
    );
    if game.bidder() != Some(me) {
        return;
    }
    if let Some(advice) = game.bidding_advice(me) {
        println!("<div class=\"advice\">{}</div>", html(advice));
    }
    println!("<div class=\"bidboard\">");
    for bid in all_calls() {
        if !game.bid_is_legal(me, bid) {
            continue;
        }
        let tooltip = game
            .bid_convention2(bid, &game.bids)
            .map(|meaning| format!(r#"<span class="tooltip">{}</span>"#, html(meaning)));
        println!(
            r#"<button {} class="{}">{}{}</button>"#,
            html(Action::Bid(me, bid)),
            if game.bid_understood2(bid, &game.bids) { "hastooltip" } else { "" },
            html(bid),
            tooltip.unwrap_or_default()
        );
    }
    println!("</div>");
}

/// The hands as the player's page shows them to `me`, the trick and the
/// tricks so far.
fn show_play(game: &GameState<()>, me: Seat) {
    println!("<div class=\"auction\">{}</div>", html(AuctionTable(game)));
    for seat in [Seat::North, Seat::West, Seat::East, Seat::South] {
        println!(
            r#"<div class="hand" id="{}">{}: {}</div>"#,
            seat.long_name(),
            seat.name(),
            html(game.playable_cards(seat, me))
        );
    }
    if game.lead.is_some() {
        println!("<div class=\"table\">{}</div>", html(TrickCards(game)));
    }
    println!(
        "<div class=\"tricks\">NS: {}<br/>EW: {}<br/></div>",
        game.ns_tricks, game.ew_tricks
    );
    show_history(game);
}

/// The tricks played so far, each from its leader's card, which a player who
/// remembers the play knows.
fn show_history(game: &GameState<()>) {
    if game.tricks.is_empty() {
        return;
    }
    println!("<div class=\"history\">");
    for (i, (leader, cards)) in game.tricks.iter().enumerate() {
        let winner = *leader + bridge_solver::winner_so_far(cards, game.trump());
        let cards: Vec<String> = cards.iter().map(|&card| html(card)).collect();
        println!(
            "Trick {}: {} led {}; {} won<br/>",
            i + 1,
            leader.name(),
            cards.join(" "),
            winner.name()
        );
    }
    println!("</div>");
}

/// The result of a finished hand: every hand as dealt, the contract and the
/// score.
fn show_result(game: &GameState<()>) {
    println!("<div class=\"auction\">{}</div>", html(AuctionTable(game)));
    println!("<div class=\"result\">");
    for seat in [Seat::North, Seat::West, Seat::East, Seat::South] {
        println!(
            "<div class=\"hand\">{}: {}</div>",
            seat.name(),
            html(game.original_hands[seat])
        );
    }
    let contract = game.bids.iter().rposition(|b| b.is_contract());
    match (contract, game.find_declarer(), game.declarer_tricks()) {
        (Some(last), Some(declarer), Some(tricks)) => {
            let after = &game.bids[last..];
            let (times, doubling) = if after.contains(&Bid::Redouble) {
                (4, "XX")
            } else if after.contains(&Bid::Double) {
                (2, "X")
            } else {
                (1, "")
            };
            let (level, strain) = match game.bids[last] {
                Bid::Suit(level, suit) => (level, Some(suit)),
                Bid::NT(level) => (level, None),
                _ => unreachable!(),
            };
            let score = score_times(level, strain, times, tricks);
            let ns = if declarer.is_north_south() { score } else { -score };
            println!(
                "Contract {}{} by {}: {} tricks. Score for North-South {}, East-West {} (not vulnerable).",
                html(game.bids[last]),
                doubling,
                declarer.name(),
                tricks,
                ns,
                -ns
            );
        }
        _ => println!("Passed out."),
    }
    println!("</div>");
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
            Err(message) => println!("<div class=\"error\">{message}</div>"),
        }
    }
}

/// Plays one hand at the terminal, as `humans` (none or one); `false` if the player quit.
fn play_hand(seed: u64, system: BiddingSystem, humans: Vec<Seat>) -> bool {
    let mut session = Session::new(Table {
        seed,
        system,
        humans,
        moves: Vec::new(),
    });
    session.header();
    loop {
        session.advance();
        let Some(me) = session.actor() else { break };
        if session.game.bidder().is_some() {
            show_bidding(&session.game, me);
        } else {
            show_play(&session.game, me);
        }
        let Some(action) = ask(&session.prompt(me), |line| session.parse_action(me, line)) else {
            return false;
        };
        session.make(&action);
    }
    session.show_over();
    true
}

/// Reports a mistake of the command line or of the table and ends the
/// program, with the message where a reader of the output sees it.
fn die(message: impl std::fmt::Display, code: i32) -> ! {
    println!("<div class=\"error\">{message}</div>");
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

#[derive(Default)]
struct Options {
    seed: Option<u64>,
    hands: Option<u64>,
    system: BiddingSystem,
    seat: Option<Seat>,
    humans: Option<Vec<Seat>>,
    wait: bool,
    timeout: Option<u64>,
    force: bool,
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
                "--seed" => options.seed = Some(value().parse().unwrap_or_else(|_| die("--seed is a number", 1))),
                "--hands" => options.hands = Some(value().parse().unwrap_or_else(|_| die("--hands is a number", 1))),
                "--timeout" => options.timeout = Some(value().parse().unwrap_or_else(|_| die("--timeout is seconds", 1))),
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
                "--wait" => options.wait = true,
                "--force" => options.force = true,
                flag if flag.starts_with("--") => die(format!("unknown flag {flag}"), 1),
                _ => options.words.push(arg),
            }
        }
        options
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
    if std::path::Path::new(file).exists() && !options.force {
        die(format!("{file} exists (--force replaces it)"), 1);
    }
    let mut session = Session::new(Table {
        seed: options.seed.unwrap_or_else(|| rand::random::<u32>().into()),
        system: options.system,
        humans: options.humans.clone().unwrap_or_else(|| vec![Seat::South, Seat::North]),
        moves: Vec::new(),
    });
    session.header();
    session.advance();
    save(file, &session.table);
    if session.actor().is_none() {
        session.show_over();
    }
    println!("<div class=\"status\">{}</div>", session.whose_move());
}

/// `text-game show`: what a seat sees, after waiting for its move if asked.
fn show_table(options: &Options) {
    let file = options.file();
    let started = Instant::now();
    let limit = Duration::from_secs(options.timeout.unwrap_or(600));
    loop {
        let session = load(file);
        if options.seat.is_none() && session.actor().is_none() {
            session.header();
            session.show_over();
            return println!("<div class=\"status\">{}</div>", session.whose_move());
        }
        let me = options.seat_of(&session);
        if !options.wait || session.actor().is_none_or(|actor| actor == me) {
            session.header();
            return session.show(me);
        }
        if started.elapsed() > limit {
            println!("<div class=\"status\">Timed out. {}</div>", session.status(me));
            std::process::exit(2);
        }
        std::thread::sleep(Duration::from_millis(200));
    }
}

/// `text-game act`: a call or a play for a seat, then the robots' moves.
fn act(options: &Options) {
    let file = options.file();
    // Only one command changes the table at a time.
    let lock = std::fs::File::create(format!("{file}.lock")).unwrap_or_else(|e| die(format!("{file}.lock: {e}"), 1));
    lock.lock().unwrap_or_else(|e| die(format!("{file}.lock: {e}"), 1));
    let mut session = load(file);
    let me = options.seat_of(&session);
    let text = options.words[1..].join(" ");
    let action = session.parse_action(me, &text).unwrap_or_else(|e| die(e, 1));
    session.header();
    session.make(&action);
    session.advance();
    save(file, &session.table);
    drop(lock);
    session.show(me);
}

fn main() {
    let mut args = std::env::args().skip(1).peekable();
    let command = match args.peek().map(String::as_str) {
        Some("play" | "new" | "show" | "act") => args.next().unwrap(),
        _ => "play".to_string(),
    };
    let options = Options::parse(args);
    match command.as_str() {
        "new" => new_table(&options),
        "show" => show_table(&options),
        "act" => act(&options),
        _ => {
            // Without --seed, a random one; the header of each deal names it.
            let seed = options.seed.unwrap_or_else(|| rand::random::<u32>().into());
            let humans = match &options.humans {
                None => vec![options.seat.unwrap_or(Seat::South)],
                Some(humans) if humans.len() <= 1 => humans.clone(),
                Some(_) => die("play has one person at most: --humans none, or --seat", 1),
            };
            for i in 0..options.hands.unwrap_or(1) {
                if !play_hand(seed + i, options.system, humans.clone()) {
                    break;
                }
            }
        }
    }
}
