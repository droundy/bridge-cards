//! A player of the fast-training contest (see `robot::contest`) whose cards
//! are chosen by people, or by Claudes, through files, so that a team can
//! play as an entry.
//!
//! ```text
//! contest-seat DIR
//! ```
//!
//! speaks the protocol of `contest-player`.  For each card it is asked for,
//! it writes the game as the player to play sees it to
//! `DIR/ROLE/question.txt`, where ROLE is `declarer` (who plays the dummy's
//! cards too), `left` (the defender on declarer's left) or `right`, and waits
//! for the card in `DIR/ROLE/answer.txt` (see `contest-play`).  It writes
//! the same as JSON (`contest::view`) to `DIR/ROLE/question.json`, for
//! `contest/seat-page.py`, and the game itself (its hidden hands dealt again)
//! to `DIR/ROLE/game.json`, for abridge's `contest-seat-page`.  An answer
//! that is not a legal card is refused in the question, which is written
//! again.  When the games end it writes `DIR/finished`.

use robot::contest;
use robot::GameState;
use std::io::{BufRead, Write};
use std::path::Path;
use std::time::Duration;

fn main() {
    let dir = std::env::args().nth(1).expect("usage: contest-seat DIR");
    let dir = Path::new(&dir);
    for role in ["declarer", "left", "right"] {
        std::fs::create_dir_all(dir.join(role)).unwrap();
    }
    let _ = std::fs::remove_file(dir.join("finished"));
    let mut out = std::io::stdout().lock();
    let mut number = 0;
    for line in std::io::stdin().lock().lines() {
        let game: GameState<()> = serde_json::from_str(&line.expect("a line")).expect("a game");
        let viewer = game.turn().unwrap();
        let declarer = game.find_declarer().unwrap();
        let role = if viewer == declarer {
            "declarer"
        } else if viewer == declarer + 1 {
            "left"
        } else {
            "right"
        };
        let here = dir.join(role);
        let (question, answer) = (here.join("question.txt"), here.join("answer.txt"));
        let _ = std::fs::remove_file(&answer);
        number += 1;
        let mut note = String::new();
        let card = loop {
            let text = format!("Question {number}{note}\n{}", contest::render(&game));
            let mut view = contest::view(&game);
            view["question"] = number.into();
            view["note"] = note.clone().into();
            std::fs::write(here.join("game.json.tmp"), serde_json::to_string(&game).unwrap()).unwrap();
            std::fs::rename(here.join("game.json.tmp"), here.join("game.json")).unwrap();
            std::fs::write(here.join("question.json.tmp"), view.to_string()).unwrap();
            std::fs::rename(here.join("question.json.tmp"), here.join("question.json")).unwrap();
            std::fs::write(here.join("question.tmp"), text).unwrap();
            std::fs::rename(here.join("question.tmp"), &question).unwrap();
            while !answer.exists() {
                std::thread::sleep(Duration::from_millis(200));
            }
            std::thread::sleep(Duration::from_millis(50));
            let text = std::fs::read_to_string(&answer).unwrap_or_default();
            match contest::parse_card(&text) {
                Some(card) if game.could_be_played().contains(card) => {
                    // The question goes before the answer, so that nobody
                    // answers it twice.
                    let _ = std::fs::remove_file(here.join("game.json"));
                    let _ = std::fs::remove_file(here.join("question.json"));
                    let _ = std::fs::remove_file(&question);
                    let _ = std::fs::remove_file(&answer);
                    break card;
                }
                _ => note = format!(" (\"{}\" is not a legal card; try again)", text.trim()),
            }
            let _ = std::fs::remove_file(&answer);
        };
        writeln!(out, "{}", serde_json::to_string(&card).unwrap()).unwrap();
        out.flush().unwrap();
    }
    std::fs::write(dir.join("finished"), "").unwrap();
}
