//! Plays a seat of a team in the fast-training contest, through the files of
//! `contest-seat`.
//!
//! ```text
//! contest-play DIR ROLE              # play: show each question, read a card
//! contest-play DIR ROLE --next [S]   # wait up to S seconds (600) for a
//!                                    # question, show it and stop
//! contest-play DIR ROLE --answer CARD
//! ```
//!
//! ROLE is `declarer`, `left` or `right`.  A card is written as `SA`, `AS`,
//! `10H` and so on.  `--next` exits with 3 if no question came, and with 4 if
//! the games are over.

use std::io::{BufRead, Write};
use std::path::Path;
use std::time::{Duration, Instant};

/// Waits up to `limit` for a question in `here`, and gives its text.
fn next_question(dir: &Path, here: &Path, limit: Duration, after: &str) -> Result<String, i32> {
    let started = Instant::now();
    loop {
        if let Ok(text) = std::fs::read_to_string(here.join("question.txt")) {
            if text != after && !here.join("answer.txt").exists() {
                return Ok(text);
            }
        }
        if dir.join("finished").exists() {
            return Err(4);
        }
        if started.elapsed() > limit {
            return Err(3);
        }
        std::thread::sleep(Duration::from_millis(200));
    }
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    if args.len() < 2 {
        eprintln!("usage: contest-play DIR ROLE [--next [SECONDS] | --answer CARD]");
        std::process::exit(2);
    }
    let dir = Path::new(&args[0]);
    let here = dir.join(&args[1]);
    match args.get(2).map(String::as_str) {
        Some("--answer") => {
            std::fs::write(here.join("answer.txt"), args.get(3).expect("a card")).unwrap();
        }
        Some("--next") => {
            let seconds = args.get(3).map_or(600, |s| s.parse().unwrap());
            match next_question(dir, &here, Duration::from_secs(seconds), "") {
                Ok(text) => print!("{text}"),
                Err(code) => {
                    eprintln!("{}", if code == 4 { "the games are over" } else { "no question yet" });
                    std::process::exit(code);
                }
            }
        }
        _ => {
            let mut last = String::new();
            let stdin = std::io::stdin();
            loop {
                match next_question(dir, &here, Duration::from_secs(24 * 3600), &last) {
                    Ok(text) => {
                        println!("\n{text}");
                        print!("Your card: ");
                        std::io::stdout().flush().unwrap();
                        let mut line = String::new();
                        if stdin.lock().read_line(&mut line).unwrap() == 0 {
                            return;
                        }
                        std::fs::write(here.join("answer.txt"), line.trim()).unwrap();
                        last = text;
                        // Wait for the seat to take the answer.
                        while here.join("answer.txt").exists() {
                            std::thread::sleep(Duration::from_millis(100));
                        }
                    }
                    Err(_) => {
                        println!("The games are over.");
                        return;
                    }
                }
            }
        }
    }
}
