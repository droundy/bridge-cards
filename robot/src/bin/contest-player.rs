//! Plays an entry of the fast-training contest (see `robot::contest`).
//!
//! ```text
//! contest-player DECLARER NOTRUMP TRUMPS
//! ```
//!
//! takes the files of the entry's three play models (see
//! `robot::contest::read_model`), then reads a game a line from its standard
//! input, as the JSON of a `GameState`, and writes for each the JSON of the
//! card to play.  The games are scrambled (see `robot::contest::scramble`):
//! the hands that the player to play cannot see are not the real ones.

use robot::contest::Player;
use robot::GameState;
use std::io::{BufRead, Write};

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let [declarer, notrump, trumps] = args.as_slice() else {
        eprintln!("usage: contest-player DECLARER NOTRUMP TRUMPS");
        std::process::exit(2);
    };
    let player = Player::read(declarer, notrump, trumps);
    let mut out = std::io::stdout().lock();
    for line in std::io::stdin().lock().lines() {
        let game: GameState<()> = serde_json::from_str(&line.expect("a line")).expect("a game");
        writeln!(out, "{}", serde_json::to_string(&player.card(&game)).unwrap()).unwrap();
        out.flush().unwrap();
    }
}
