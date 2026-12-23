//! Plays bridge in a terminal against robots, so that a tester (a person or
//! an AI) exercises the real bidding advice, the bid meanings (the page's
//! tooltips) and the contract play, not a re-implementation of them.  The
//! advice is printed as plain text (`--advice html` has the HTML snippet that
//! the web page is made of); the rest (auction, hands, tricks, legal calls and
//! cards) is compact text.
//!
//! ```text
//! text-game [play] [--seed N] [--board N] [--hands N] [--system SYSTEM] [--seat SEAT]
//! text-game new  TABLE [--seed N] [--board N] [--system SYSTEM] [--humans WHO] [--force]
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
//! The seed deals the hands and fixes the dealer, so `new` prints it for whoever makes the table
//! and the other commands only when the hand is over.
//!
//! For experiments, `--advice full|html|short|hover|none` sets how much of the
//! bidding advice is shown, `--player SEAT=LABEL` names who plays a seat in the table
//! file, and `result` prints a finished hand as JSON: the contract and the
//! scores.  `new --persona NAME [--replay N] [--temperature T]` has one of the
//! robots with names ([`Persona`]) play the people's seats at once, with other
//! luck in the cards for each replay.
use bridge_deck::{Card, Suit};
use display_as::{format_as, DisplayAs, HTML};
use robot::{datagen, Action, Bid, BiddingSystem, BridgeAi, Contract, GameState, Persona, PersonaPlayer, PlayerName, Seat};
use serde::{Deserialize, Serialize};
use std::hash::{Hash, Hasher};
use std::io::{BufRead, Write};
use std::time::{Duration, Instant};

/// `thing` as the HTML snippet that the web page would send.
fn html<T: DisplayAs<HTML>>(thing: T) -> String {
    format_as!(HTML, "" thing).into_string()
}

/// `html` as the plain text that a reader sees, on one line: tags gone, the
/// tags of blocks and table cells as spaces, and runs of spaces as one.
fn plain(html: &str) -> String {
    plain_text(html, false)
}

/// `html` as the plain text that a reader sees, a line for each paragraph and
/// each row of a table (the row's heading and a colon, then its cells).
fn plain_lines(html: &str) -> String {
    plain_text(html, true)
}

fn plain_text(html: &str, lines: bool) -> String {
    let mut text = String::new();
    let mut rest = html;
    while let Some(open) = rest.find('<') {
        text.push_str(&rest[..open]);
        let close = rest[open..].find('>').map_or(rest.len(), |close| open + close + 1);
        let tag = rest[open + 1..close].trim_end_matches('>');
        let closing = tag.starts_with('/');
        let name = tag.trim_start_matches('/').split([' ', '/']).next().unwrap_or("");
        if lines && closing && name == "th" {
            text.push(':');
        }
        if ["p", "br", "div", "tr", "li", "ul", "table", "summary", "details"].contains(&name) && lines {
            text.push('\n');
        } else if ["p", "br", "div", "tr", "td", "th", "li", "ul", "table", "summary", "details"].contains(&name) {
            text.push(' ');
        }
        rest = &rest[close..];
    }
    text.push_str(rest);
    let text = text.replace("&amp;", "&").replace("&lt;", "<").replace("&gt;", ">").replace("&quot;", "\"").replace("&#x27;", "'");
    let one_line = |line: &str| line.split_whitespace().collect::<Vec<_>>().join(" ");
    if lines {
        text.lines().map(one_line).filter(|line| !line.is_empty()).collect::<Vec<_>>().join("\n")
    } else {
        one_line(&text)
    }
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

/// How much of the bidding advice a player is shown, which is a setting of
/// an experiment as much as of the display: a player who follows the advice
/// is partly measuring it.
#[derive(Clone, Copy, Default, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
enum Advice {
    /// All of the advice as plain text: the hand's summary, the suggested
    /// bid, and a table of every bid, and what each call made shows.
    #[default]
    Full,
    /// The page's HTML snippet of the advice, as `Full` has it as text.
    Html,
    /// The hand's summary and the suggested bid, as text, and what each call
    /// made shows.
    Short,
    /// Only what a call means (the page's tooltips): of each call made, by
    /// either side, and of each call that may be made now.
    Hover,
    /// The bare auction.
    None,
}

impl Advice {
    /// Whether the calls made are shown with what they show: the page's
    /// tooltips on the auction.
    fn explains_calls(self) -> bool {
        self != Advice::None
    }
}

/// A deal and the moves made in it so far: all that a table file holds, and
/// the facts of the experiment that it was part of.
#[derive(Default, Serialize, Deserialize)]
struct Table {
    seed: u64,
    /// The board, which gives the vulnerability (see
    /// [`robot::Vulnerability::of_board`]).  A table saved without one is not
    /// vulnerable, as board 1 is.
    #[serde(default = "first_board")]
    board: u32,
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

/// The number of the first board, where nobody is vulnerable.
fn first_board() -> u32 {
    1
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
        game.board = table.board;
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
            let action = robot.get_or_insert_with(|| BridgeAi::with_system(system)).play(&self.game);
            self.record_legal(seat, action);
        }
    }

    /// Records what the robot or persona in `seat` chose, or something legal
    /// if that is not.
    fn record_legal(&mut self, seat: Seat, action: Action) {
        let legal = self.game.could_be_played();
        let action = match action {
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

    /// Plays the hand to its end with `persona` in the seats of the people.
    fn play_out(&mut self, persona: &mut PersonaPlayer) {
        while let Some(seat) = self.actor() {
            if self.table.humans.contains(&seat) {
                let action = persona.play(&self.game);
                self.record_legal(seat, action);
            } else {
                self.advance();
            }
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
            if self.game.could_be_played().contains(card) {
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

    /// Whether `me` is the dummy of a hand being played, whose cards the
    /// declarer plays, so that `me` has no more moves to make or wait for.
    fn sits_out(&self, me: Seat) -> bool {
        self.game.bidder().is_none() && self.actor().is_some() && self.game.dummy() == Some(me)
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
            Some(_) if self.sits_out(me) => format!(
                "You are dummy: {} plays your cards, so you have nothing more to do.",
                seat_label(me + 2)
            ),
            _ => self.whose_move(),
        }
    }

    /// Names the deal.  The seed deals the same hands again, so it is shown
    /// only to whoever makes the table, and to everyone when the hand is over.
    fn header(&self, show_seed: bool) {
        let seed = if show_seed { format!(" {}", self.table.seed) } else { String::new() };
        println!(
            "Deal{seed}: {}, dealer {}, bidding system {}",
            self.game.vulnerability().text(),
            self.game.dealer.name(),
            self.table.system.name()
        );
    }

    /// Everything about a finished hand, which nobody needs to keep secret.
    fn show_over(&self) {
        show_history(&self.game);
        show_result(&self.game, self.table.advice);
        println!("Seed: {}", self.table.seed);
    }

    /// What `me` sees of a hand in progress.
    fn view(&self, me: Seat) {
        if self.game.bidder().is_some() {
            show_auction(&self.game, self.table.advice);
            show_bidding(&self.game, me, self.table.advice);
        } else {
            show_play(&self.game, me);
        }
    }

    /// What anyone may see: the result of a finished hand, and whose move
    /// it is.
    fn show_anyone(&self) {
        if self.actor().is_none() {
            self.show_over();
        }
        println!("Status: {}", self.whose_move());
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

/// The auction as rows of four calls under the seats' letters, then, unless
/// `advice` is none, what each call that has a meaning means (the page's
/// tooltips), as plain text.
fn show_auction(game: &GameState<()>, advice: Advice) {
    println!("Auction, dealer {}:", game.dealer.name());
    let row = |cells: Vec<String>| println!("{}", cells.iter().map(|c| format!("{c:<5}")).collect::<String>().trim_end());
    row((0..4).map(|i| (game.dealer + i).name().to_string()).collect());
    for calls in game.bids.chunks(4) {
        row(calls.iter().map(|&bid| bid_text(bid)).collect());
    }
    for (i, &bid) in game.bids.iter().enumerate().filter(|_| advice.explains_calls()) {
        if let Some(meaning) = game.bid_convention(&game.bids[..=i]) {
            println!("{} {}: {}", (game.dealer + i).name(), bid_text(bid), plain(&html(meaning)));
        }
    }
}

/// The hand of `me` and, when it is `me`'s call, the advice (as the page
/// shows it) and the calls that may be made.
fn show_bidding(game: &GameState<()>, me: Seat, advice: Advice) {
    println!("Your hand ({}): {}", me.name(), datagen::hand_text(game.hands[me]));
    if game.bidder() != Some(me) {
        return;
    }
    if let Some(text) = game.bidding_advice(me) {
        let text = html(text);
        match advice {
            Advice::Full => println!("Advice:\n{}", plain_lines(&text).trim_start_matches("Bidding advice").trim_start()),
            Advice::Html => println!("<div class=\"advice\">{text}</div>"),
            // What comes before the table of every bid.
            Advice::Short => println!("Advice: {}", plain(text.split("<table").next().unwrap_or(&text)).trim_start_matches("Bidding advice ")),
            Advice::Hover | Advice::None => {}
        }
    }
    let legal: Vec<Bid> = robot::legal_bids(&game.bids).into_iter().collect();
    if advice == Advice::Hover {
        // What each call would show, as its tooltip on the page's button.
        println!("What each call would mean:");
        for &bid in &legal {
            if let Some(meaning) = game.bid_convention2(bid, &game.bids) {
                println!("{}: {}", bid_text(bid), plain(&html(meaning)));
            }
        }
    }
    let names: Vec<String> = legal.iter().map(|&bid| bid_text(bid)).collect();
    println!("Legal calls: {}", names.join(" "));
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
            println!("{}{label}: {}", seat.name(), datagen::hand_text(game.hands[seat]));
        } else {
            println!("{}{label}: {} cards", seat.name(), game.hands[seat].len());
        }
    }
    show_history(game);
    let current = game.current_trick();
    match game.lead {
        Some(lead) if !current.is_empty() => println!("This trick: {}", trick_text(lead, current)),
        Some(lead) => println!("This trick: {} leads", lead.name()),
        None => {}
    }
    if let Some(playing) = game.hand_playing().filter(|_| game.turn() == Some(me)) {
        let legal: Vec<String> = game.could_be_played().rev().map(card_text).collect();
        println!("Legal cards from {}'s hand: {}", playing.name(), legal.join(" "));
    }
}

/// The cards of a trick from `leader` on, as in `N QD, E 2D, S 4D`.
fn trick_text(leader: Seat, cards: &[Card]) -> String {
    let cards: Vec<String> = cards.iter().enumerate().map(|(i, &card)| format!("{} {}", (leader + i).name(), card_text(card))).collect();
    cards.join(", ")
}

/// The tricks played so far, one to a line: the cards from the leader on, and
/// the winner.
fn show_history(game: &GameState<()>) {
    for (i, (leader, cards)) in game.tricks.iter().enumerate() {
        let winner = *leader + bridge_solver::winner_so_far(cards, game.trump());
        println!("Trick {}: {}; {} won", i + 1, trick_text(*leader, cards), winner.name());
    }
}

/// A contract as `4H`, `4HX` or `4HXX`.
fn contract_text(contract: Contract) -> String {
    bid_text(contract.bid) + &contract.doubling.map_or(String::new(), bid_text)
}

/// The result of a finished hand: every hand as dealt, the contract and the
/// score.
fn show_result(game: &GameState<()>, advice: Advice) {
    show_auction(game, advice);
    for seat in DISPLAY_ORDER {
        println!("{} dealt: {}", seat.name(), datagen::hand_text(game.original_hands[seat]));
    }
    match game.contract() {
        Some(contract) => println!(
            "Result: {} by {} took {} tricks. Score for North-South {}, East-West {} ({}).",
            contract_text(contract),
            contract.declarer.name(),
            contract.tricks,
            contract.score_for(Seat::North),
            contract.score_for(Seat::East),
            game.vulnerability().text()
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
fn die(message: impl std::fmt::Display) -> ! {
    println!("Error: {message}");
    std::process::exit(1)
}

fn load(file: &str) -> Session {
    let text = std::fs::read_to_string(file).unwrap_or_else(|e| die(format!("{file}: {e}")));
    let table = serde_json::from_str(&text).unwrap_or_else(|e| die(format!("{file}: {e}")));
    Session::new(table)
}

/// Writes the table whole or not at all, so that a partner reading it at the
/// same moment never sees half of it.
fn save(file: &str, table: &Table) {
    let temporary = format!("{file}.tmp");
    let text = serde_json::to_string_pretty(table).unwrap();
    std::fs::write(&temporary, text)
        .and_then(|()| std::fs::rename(&temporary, file))
        .unwrap_or_else(|e| die(format!("{file}: {e}")));
}

/// The number that a flag is given.
fn number(flag: &str, text: String) -> u64 {
    text.parse().unwrap_or_else(|_| die(format!("{flag} is a whole number, not {text}")))
}

/// Holds the table's lock until dropped, so that one command at a time
/// changes it.
fn lock(file: &str) -> std::fs::File {
    let lock = std::fs::File::create(format!("{file}.lock")).unwrap_or_else(|e| die(format!("{file}.lock: {e}")));
    lock.lock().unwrap_or_else(|e| die(format!("{file}.lock: {e}")));
    lock
}

#[derive(Default)]
struct Options {
    seed: Option<u64>,
    board: Option<u32>,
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
    persona: Option<&'static Persona>,
    replay: u64,
    temperature: Option<f64>,
    /// What is left once the command and the flags are taken out.
    words: Vec<String>,
}

impl Options {
    fn parse(args: impl Iterator<Item = String>) -> Options {
        let mut args = args;
        let mut options = Options::default();
        while let Some(arg) = args.next() {
            let mut value = || args.next().unwrap_or_else(|| die(format!("{arg} needs a value")));
            match arg.as_str() {
                "--seed" => options.seed = Some(number(&arg, value())),
                "--board" => options.board = Some(number(&arg, value()).max(1) as u32),
                "--hands" => options.hands = Some(number(&arg, value())),
                "--timeout" => options.timeout = Some(number(&arg, value())),
                "--after" => options.after = Some(number(&arg, value()) as usize),
                "--seat" => {
                    let wanted = value();
                    options.seat = Some(parse_seat(&wanted).unwrap_or_else(|| die(format!("no seat {wanted}"))));
                }
                "--humans" => {
                    let wanted = value();
                    options.humans = Some(parse_seats(&wanted).unwrap_or_else(|| die(format!("no seats {wanted}"))));
                }
                "--system" => {
                    let wanted = value();
                    options.system = BiddingSystem::ALL
                        .into_iter()
                        .find(|s| s.slug() == wanted || s.name().eq_ignore_ascii_case(&wanted))
                        .unwrap_or_else(|| die(format!("unknown system {wanted}")));
                }
                "--advice" => {
                    options.advice = Some(match value().as_str() {
                        "full" => Advice::Full,
                        "html" => Advice::Html,
                        "short" => Advice::Short,
                        "hover" => Advice::Hover,
                        "none" => Advice::None,
                        other => die(format!("--advice is full, html, short, hover or none, not {other}")),
                    });
                }
                "--player" => {
                    let wanted = value();
                    let (seat, label) = wanted.split_once('=').unwrap_or_else(|| die("--player is SEAT=LABEL"));
                    let seat = parse_seat(seat).unwrap_or_else(|| die(format!("no seat {seat}")));
                    options.players.push((seat, label.to_string()));
                }
                "--persona" => {
                    let wanted = value();
                    options.persona = Some(Persona::named(&wanted).unwrap_or_else(|| die(format!("no persona {wanted}"))));
                }
                "--replay" => options.replay = number(&arg, value()),
                "--temperature" => {
                    let wanted = value();
                    let temperature = wanted.parse().ok().filter(|t: &f64| t.is_finite() && *t >= 0.0);
                    options.temperature = Some(temperature.unwrap_or_else(|| die(format!("--temperature is a number from 0, not {wanted}"))));
                }
                "--wait" => options.wait = true,
                "--force" => options.force = true,
                flag if flag.starts_with("--") => die(format!("unknown flag {flag}")),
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
            board: self.board.unwrap_or_else(|| datagen::board_of_deal(seed)),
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
        self.words.first().map_or_else(|| die("which table file?"), String::as_str)
    }

    /// The seat of `--seat`, which must be one of the table's people.
    fn seat_of(&self, session: &Session) -> Seat {
        let me = self.seat.unwrap_or_else(|| die("--seat is needed"));
        if !session.table.humans.contains(&me) {
            die(format!("{} is a robot's seat", seat_label(me)));
        }
        me
    }
}

/// `text-game new`: a table with the robots' first moves made, or with
/// `--persona`, the whole hand played, with the persona in the people's seats.
fn new_table(options: &Options) {
    let file = options.file();
    let _lock = lock(file);
    if std::path::Path::new(file).exists() && !options.force {
        die(format!("{file} exists (--force replaces it)"));
    }
    let humans = options.humans.clone().unwrap_or_else(|| parse_seats("ns").unwrap());
    let mut session = Session::new(options.table(options.seed(), humans));
    session.header(true);
    session.advance();
    if let Some(persona) = options.persona {
        // The luck of the deal, the side and the replay, the same for every
        // persona, so that they differ by how they play and not by it.
        let mut hasher = std::hash::DefaultHasher::new();
        let north_south = session.table.humans.first().is_some_and(|seat| seat.is_north_south());
        (session.table.seed, north_south, options.replay).hash(&mut hasher);
        let temperature = options.temperature.unwrap_or(Persona::TEMPERATURE);
        session.play_out(&mut PersonaPlayer::new(persona, session.table.system, temperature, hasher.finish()));
    }
    save(file, &session.table);
    session.show_anyone();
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
            return session.show_anyone();
        }
        let me = options.seat_of(&session);
        // The dummy waits for nothing: its partner plays its cards.
        if !options.wait || session.actor().is_none_or(|actor| actor == me) || session.sits_out(me) {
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
        die(format!("The table is not after {after} moves any more. {}", session.status(me)));
    }
    let text = options.words[1..].join(" ");
    let action = session.parse_action(me, &text).unwrap_or_else(|e| die(e));
    session.header(false);
    session.record(&action);
    session.advance();
    save(file, &session.table);
    drop(lock);
    session.show(me);
}

/// `text-game result`: the facts of a finished hand as JSON: who played it,
/// the auction, the contract and the score; or, for a hand that is not
/// over, only whose move it is, so that a program never reads the text that
/// players read.
fn result(options: &Options) {
    let session = load(options.file());
    if let Some(seat) = session.actor() {
        let value = serde_json::json!({ "over": false, "to_move": seat.long_name() });
        return println!("{}", serde_json::to_string_pretty(&value).unwrap());
    }
    let game = &session.game;
    let contract = game.contract();
    let table = &session.table;
    let value = serde_json::json!({
        "over": true,
        "seed": table.seed,
        "board": game.board,
        "vulnerability": game.vulnerability().text(),
        "system": table.system.name(),
        "dealer": game.dealer.name(),
        "players": table.players,
        "humans": table.humans.iter().map(|seat| seat.long_name()).collect::<Vec<_>>(),
        "advice": table.advice,
        "play_model": table.play_model,
        "moves": table.moves.len(),
        "auction": game.bids.iter().map(|&bid| bid_text(bid)).collect::<Vec<_>>(),
        "contract": contract.map(|c| serde_json::json!({
            "bid": contract_text(c),
            "declarer": c.declarer.name(),
            "tricks": c.tricks,
            "vulnerable": c.vulnerable,
        })),
        "ns_score": contract.map_or(0, |c| c.score_for(Seat::North)),
    });
    println!("{}", serde_json::to_string_pretty(&value).unwrap());
}

/// `text-game play`: a game at the terminal for one person, or for none.
fn play(options: &Options) {
    let humans = match &options.humans {
        None => vec![options.seat.unwrap_or(Seat::South)],
        Some(humans) if humans.len() <= 1 => humans.clone(),
        Some(_) => die("play has one person at most: --humans none, or --seat"),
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn advice_is_plain_text_a_line_to_a_paragraph_and_a_row() {
        let html = "<details><summary>Bidding advice</summary><p>Your hand: 16 &amp; more.</p>\
            <table><tr><th>NT</th><td><p><strong>3NT</strong> game.</p><p><strong>1NT</strong> Opening.</p></td></tr>\
            <tr><th>Other</th><td><p>2C strong.</p></td></tr></table></details>";
        assert_eq!(plain_lines(html), "Bidding advice\nYour hand: 16 & more.\nNT:\n3NT game.\n1NT Opening.\nOther:\n2C strong.");
        assert_eq!(plain(html), "Bidding advice Your hand: 16 & more. NT 3NT game. 1NT Opening. Other 2C strong.");
    }
}
