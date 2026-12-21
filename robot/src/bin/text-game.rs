//! Plays bridge in a terminal, as South against three robots, printing
//! everything as the HTML snippets that the web page is made of, so that a
//! tester (human or AI) exercises the real bidding advice, the bid meanings
//! (the tooltips) and the contract play, not a re-implementation of them.
//!
//! ```text
//! text-game [--seed N] [--hands N] [--system sheets|sayc|two-over-one]
//! ```
//!
//! Each hand is the deal of a seed (`robot::datagen::deal`; random unless
//! `--seed` is given), which the
//! header names, so that a hand that shows a bug can be played again.
//! Type calls as `P`, `X`, `XX`, `1C`, `2H`, `3N` or `3NT`, and cards as
//! `AS`, `TH`, `10H` or `4C`; `q` quits.  When South is dummy the declarer
//! plays South's cards, and when South is declarer you play North's too.
use bridge_deck::{Card, Suit};
use display_as::{format_as, DisplayAs, HTML};
use robot::knowledge::score_times;
use robot::{
    datagen, Action, AuctionTable, Bid, BiddingSystem, BridgeAi, GameState, Seat, TrickCards,
};
use std::io::{BufRead, Write};

const ME: Seat = Seat::South;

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

/// Every call, from pass up to 7NT.
fn all_calls() -> Vec<Bid> {
    let mut calls = vec![Bid::Pass, Bid::Double, Bid::Redouble];
    for level in 1..=7 {
        calls.extend(Suit::ALL.iter().map(|&suit| Bid::Suit(level, suit)));
        calls.push(Bid::NT(level));
    }
    calls
}

/// The four hands, as the player's page shows them to `ME`.
fn show_hands(game: &GameState<()>) {
    let viewer = game.turn().unwrap_or(ME);
    for seat in [Seat::North, Seat::West, Seat::East, Seat::South] {
        println!(
            r#"<div class="hand" id="{}">{}: {}</div>"#,
            seat.long_name(),
            seat.name(),
            html(game.playable_cards(seat, viewer))
        );
    }
}

fn show_bidding_prompt(game: &GameState<()>) {
    println!("<div class=\"auction\">{}</div>", html(AuctionTable(game)));
    println!(
        "<div class=\"hand\" id=\"south\">South (you): {}</div>",
        html(game.playable_cards(ME, ME))
    );
    if let Some(advice) = game.bidding_advice(ME) {
        println!("<div class=\"advice\">{}</div>", html(advice));
    }
    println!("<div class=\"bidboard\">");
    for bid in all_calls() {
        if !game.bid_is_legal(ME, bid) {
            continue;
        }
        let tooltip = game
            .bid_convention2(bid, &game.bids)
            .map(|meaning| format!(r#"<span class="tooltip">{}</span>"#, html(meaning)));
        println!(
            r#"<button {} class="{}">{}{}</button>"#,
            html(Action::Bid(ME, bid)),
            if tooltip.is_some() { "hastooltip" } else { "" },
            html(bid),
            tooltip.unwrap_or_default()
        );
    }
    println!("</div>");
}

fn show_play_prompt(game: &GameState<()>) {
    println!("<div class=\"auction\">{}</div>", html(AuctionTable(game)));
    show_hands(game);
    if game.lead.is_some() {
        println!("<div class=\"table\">{}</div>", html(TrickCards(game)));
    }
    println!(
        "<div class=\"tricks\">NS: {}<br/>EW: {}<br/></div>",
        game.ns_tricks, game.ew_tricks
    );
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

/// The result of a finished hand, from the declarer's side's point of view.
fn show_result(game: &GameState<()>) {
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
            let score = score_times(level, strain, times, tricks);
            let ns = if declarer.is_north_south() { score } else { -score };
            println!(
                "Contract {}{} by {}: {} tricks. Score for North-South {} (not vulnerable).",
                html(game.bids[last]),
                ["", "X", "", "XX"][times as usize - 1],
                declarer.name(),
                tricks,
                ns
            );
        }
        _ => println!("Passed out."),
    }
    println!("</div>");
}

/// Plays one hand; `false` if the player quit.
fn play_hand(seed: u64, system: BiddingSystem) -> bool {
    let (hands, dealer) = datagen::deal(seed);
    let mut game = GameState::<()>::new();
    game.hands = hands;
    game.original_hands = hands;
    game.dealer = dealer;
    game.system = system;
    let mut robot = BridgeAi::with_system(system);
    println!(
        "<h2>Deal {seed}: dealer {}, bidding system {}</h2>",
        dealer.name(),
        system.name()
    );

    while let Some(seat) = game.bidder() {
        let bid = if seat == ME {
            show_bidding_prompt(&game);
            let Some(bid) = ask("Your call:", |line| {
                let bid = parse_bid(line).ok_or("Not a call: try P, X, XX, 1C, 3NT")?;
                if game.bid_is_legal(ME, bid) {
                    Ok(bid)
                } else {
                    Err(format!("{} is not legal now", html(bid)))
                }
            }) else {
                return false;
            };
            bid
        } else {
            match robot.play(&game) {
                Action::Bid(_, bid) if game.bid_is_legal(seat, bid) => bid,
                other => {
                    println!("<div class=\"error\">{} made the illegal {other:?}</div>", seat.name());
                    Bid::Pass
                }
            }
        };
        println!("<div class=\"call\">{} bids {}</div>", seat.name(), html(bid));
        game.bids.push(bid);
        if game.bids.len() > 3 && game.bids[game.bids.len() - 3..] == [Bid::Pass; 3] {
            game.start_play();
        }
    }
    if let Some(declarer) = game.find_declarer() {
        println!(
            "<div class=\"contract\">Declarer {}, dummy {}, {} leads.</div>",
            declarer.name(),
            declarer.next().next().name(),
            game.lead.unwrap().name()
        );
    }

    while !game.hand_done {
        let (Some(turn), Some(playing)) = (game.turn(), game.hand_playing()) else {
            println!("<div class=\"error\">Nobody's turn, but the hand is not done.</div>");
            return true;
        };
        let legal = game.could_be_played();
        let card = if turn == ME {
            show_play_prompt(&game);
            let prompt = if playing == ME {
                "Your card:".to_string()
            } else {
                format!("Card from {}'s hand:", playing.name())
            };
            let Some(card) = ask(&prompt, |line| {
                let card = parse_card(line).ok_or("Not a card: try AS, TH, 10H, 4C")?;
                if legal.contains(card) {
                    Ok(card)
                } else {
                    Err(format!("{} cannot be played now", html(card)))
                }
            }) else {
                return false;
            };
            card
        } else {
            match robot.play(&game) {
                Action::Play(_, card) if legal.contains(card) => card,
                other => {
                    println!("<div class=\"error\">{} chose the illegal {other:?}</div>", turn.name());
                    legal.clone().next().unwrap()
                }
            }
        };
        println!("<div class=\"play\">{} plays {}</div>", playing.name(), html(card));
        game.play(card);
    }
    show_result(&game);
    true
}

fn main() {
    let mut args = std::env::args().skip(1);
    // Without --seed, a random one; the header of each deal names it.
    let mut seed: u64 = rand::random::<u32>().into();
    let mut hands = 1u64;
    let mut system = BiddingSystem::default();
    while let Some(flag) = args.next() {
        let mut value = || args.next().unwrap_or_else(|| panic!("{flag} needs a value"));
        match flag.as_str() {
            "--seed" => seed = value().parse().expect("--seed"),
            "--hands" => hands = value().parse().expect("--hands"),
            "--system" => {
                let wanted = value();
                system = BiddingSystem::ALL
                    .into_iter()
                    .find(|s| s.slug() == wanted || s.name().eq_ignore_ascii_case(&wanted))
                    .unwrap_or_else(|| panic!("unknown system {wanted}"));
            }
            other => panic!("unknown flag {other}"),
        }
    }
    for i in 0..hands {
        if !play_hand(seed + i, system) {
            break;
        }
    }
}
