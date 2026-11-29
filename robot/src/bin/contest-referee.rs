//! Plays the fast-training contest (see `robot::contest`) and scores it by
//! matchpoints.
//!
//! ```text
//! contest-referee ENTRIES [--deals 2000] [--seed 1] [--workers 8]
//!     [--host big] [--out FILE] [--plays FILE] [--games FILE]
//! ```
//!
//! `ENTRIES` has a line for each entry: its name and then the command that
//! runs its player, such as `big target/release/contest-player m.txt m.txt
//! m.txt`, the words separated by spaces.  Each worker runs a player of every
//! entry and plays its share of the deals, every deal at a table for each
//! ordered pair of entries, one declaring and one defending.  An entry whose
//! name starts with `~` is a guest, such as people playing through
//! `contest-seat`: it plays only against the entry `--host`, declaring and
//! defending (or only declaring, or only defending, with `--guests declare`
//! or `--guests defend`), and is scored against every result at those
//! tables.  A player
//! that gives a card that is not legal, or no card, has the lowest legal card
//! played for it, which is counted as a foul.  With `--out`, the tricks of
//! every table are written to `FILE`, a line for each deal, and with
//! `--plays`, every deal and the play at each table, as a line of JSON for
//! each deal, for `contest-viewer.html`.  With `--games`, each table that a
//! guest plays at is added to `FILE` as soon as it ends, as the game's JSON on
//! a line, so that a guest's page can show how the deal ended.

use rand::rngs::StdRng;
use rand::SeedableRng;
use robot::contest;
use robot::GameState;
use std::io::{BufRead, BufReader, Write};
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};
use std::time::{Duration, Instant};

/// A running player of an entry.
struct Process {
    child: Child,
    /// The player's input, taken when it is dropped so that it sees the end.
    input: Option<ChildStdin>,
    output: BufReader<ChildStdout>,
}

impl Process {
    fn spawn(command: &[String]) -> Process {
        let mut child = Command::new(&command[0])
            .args(&command[1..])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap_or_else(|e| panic!("{}: {e}", command[0]));
        let input = child.stdin.take().unwrap();
        let output = BufReader::new(child.stdout.take().unwrap());
        Process { child, input: Some(input), output }
    }

    /// The card that the player chooses in `game`, if it gives one.
    fn ask(&mut self, game: &GameState<()>) -> Option<bridge_deck::Card> {
        let input = self.input.as_mut()?;
        writeln!(input, "{}", serde_json::to_string(game).unwrap()).ok()?;
        input.flush().ok()?;
        let mut line = String::new();
        self.output.read_line(&mut line).ok()?;
        serde_json::from_str(line.trim()).ok()
    }
}

impl Drop for Process {
    fn drop(&mut self) {
        // Closing its input lets a player finish (a seat writes `finished`)
        // before it is killed.
        drop(self.input.take());
        let started = Instant::now();
        while started.elapsed() < Duration::from_secs(2) {
            if let Ok(Some(_)) = self.child.try_wait() {
                return;
            }
            std::thread::sleep(Duration::from_millis(20));
        }
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// A table that was played: the declarer's tricks and the cards in the
/// order they were played.
type Table = Option<(usize, Vec<bridge_deck::Card>)>;

/// What a worker found: for each of its deals, the deal's number and its
/// tables; and for each entry, its fouls, the time it took to choose, and
/// how many cards it was asked for.
type Found = (Vec<(usize, Vec<Vec<Table>>)>, Vec<usize>, Vec<Duration>, Vec<usize>);

fn main() {
    let mut args = std::env::args().skip(1);
    let mut entries_file = None;
    let (mut count, mut seed, mut workers, mut out, mut plays, mut host) = (2000, 1u64, 8, None, None, "big".to_string());
    let mut guests_play = "both".to_string();
    let mut games = None;
    while let Some(arg) = args.next() {
        let mut value = || args.next().unwrap_or_else(|| panic!("{arg} needs a value"));
        match arg.as_str() {
            "--deals" => count = value().parse().unwrap(),
            "--seed" => seed = value().parse().unwrap(),
            "--workers" => workers = value().parse().unwrap(),
            "--out" => out = Some(value()),
            "--plays" => plays = Some(value()),
            "--host" => host = value(),
            "--guests" => guests_play = value(),
            "--games" => games = Some(value()),
            _ => entries_file = Some(arg),
        }
    }
    let entries_file = entries_file.expect("usage: contest-referee ENTRIES [--deals N] [--seed S] [--workers W] [--host NAME] [--out FILE] [--plays FILE] [--games FILE]");
    let entries: Vec<(String, Vec<String>)> = std::fs::read_to_string(&entries_file)
        .unwrap()
        .lines()
        .filter(|line| !line.trim().is_empty() && !line.starts_with('#'))
        .map(|line| {
            let mut words = line.split_whitespace().map(String::from);
            (words.next().unwrap(), words.collect())
        })
        .collect();
    let n = entries.len();
    let guest: Vec<bool> = entries.iter().map(|e| e.0.starts_with('~')).collect();
    let host = entries.iter().position(|e| e.0 == host);
    assert!(host.is_some() || !guest.contains(&true), "guests need a host");
    // Whether entry a declares against entry b.
    let (declare, defend) = (guests_play != "defend", guests_play != "declare");
    let plays_at = |a: usize, b: usize| {
        (!guest[a] && !guest[b]) || (declare && guest[a] && Some(b) == host) || (defend && guest[b] && Some(a) == host)
    };
    if guest.contains(&true) && workers > 1 {
        eprintln!("guests play at one worker, so that their seats see one question at a time");
        workers = 1;
    }
    let started = Instant::now();
    let deals: Vec<String> = contest::deals(seed, count).iter().map(|g| serde_json::to_string(g).unwrap()).collect();
    eprintln!("{} deals bid in {:.1?}", deals.len(), started.elapsed());
    let found: Vec<Found> = std::thread::scope(|scope| {
        let handles: Vec<_> = (0..workers)
            .map(|w| {
                let (entries, deals, guest, plays_at, games) = (&entries, &deals, &guest, &plays_at, &games);
                scope.spawn(move || {
                    let mut players: Vec<Process> = entries.iter().map(|(_, command)| Process::spawn(command)).collect();
                    let mut fouls = vec![0; n];
                    let mut time = vec![Duration::ZERO; n];
                    let mut asks = vec![0; n];
                    let mut results = Vec::new();
                    for d in (w..deals.len()).step_by(workers) {
                        let mut tables: Vec<Vec<Table>> = vec![vec![None; n]; n];
                        for (a, row) in tables.iter_mut().enumerate() {
                            for (b, table) in row.iter_mut().enumerate().filter(|&(b, _)| plays_at(a, b)) {
                                let mut rng = StdRng::seed_from_u64(seed.wrapping_mul(1_000_003) + (d * n * n + a * n + b) as u64);
                                let mut game: GameState<()> = serde_json::from_str(&deals[d]).unwrap();
                                let declarer = game.find_declarer().unwrap();
                                let mut cards = Vec::new();
                                while !game.hand_done {
                                    let mut legal = game.could_be_played();
                                    let card = if legal.len() == 1 {
                                        legal.next().unwrap()
                                    } else {
                                        let e = if game.turn() == Some(declarer) { a } else { b };
                                        let seen = contest::scramble(&game, &mut rng);
                                        let asked = Instant::now();
                                        let answer = players[e].ask(&seen);
                                        time[e] += asked.elapsed();
                                        asks[e] += 1;
                                        match answer {
                                            Some(card) if legal.contains(card) => card,
                                            _ => {
                                                fouls[e] += 1;
                                                legal.next().unwrap()
                                            }
                                        }
                                    };
                                    cards.push(card);
                                    game.play(card);
                                }
                                if let Some(games) = games.as_ref().filter(|_| guest[a] || guest[b]) {
                                    let mut file = std::fs::OpenOptions::new().create(true).append(true).open(games).unwrap();
                                    writeln!(file, "{}", serde_json::to_string(&game).unwrap()).unwrap();
                                }
                                *table = Some((contest::declarer_tricks(&game), cards));
                            }
                        }
                        if guest.contains(&true) {
                            eprintln!("deal {} of {} played", d + 1, deals.len());
                        }
                        results.push((d, tables));
                    }
                    (results, fouls, time, asks)
                })
            })
            .collect();
        handles.into_iter().map(|h| h.join().unwrap()).collect()
    });
    let mut deals_played: Vec<(usize, Vec<Vec<Table>>)> = found.iter().flat_map(|f| f.0.clone()).collect();
    deals_played.sort_by_key(|t| t.0);
    let fouls: Vec<usize> = (0..n).map(|e| found.iter().map(|f| f.1[e]).sum()).collect();
    let time: Vec<Duration> = (0..n).map(|e| found.iter().map(|f| f.2[e]).sum()).collect();
    let asks: Vec<usize> = (0..n).map(|e| found.iter().map(|f| f.3[e]).sum()).collect();
    let names: Vec<&str> = entries.iter().map(|e| e.0.as_str()).collect();
    if let Some(out) = out {
        let mut file = std::fs::File::create(out).unwrap();
        writeln!(file, "# board contract, then the declarer's tricks (- if not played), a row for each declaring entry, in the order: {}", names.join(" ")).unwrap();
        for (d, t) in &deals_played {
            let game: GameState<()> = serde_json::from_str(&deals[*d]).unwrap();
            let rows: Vec<String> = t
                .iter()
                .map(|row| row.iter().map(|x| x.as_ref().map_or("-".to_string(), |x| x.0.to_string())).collect::<Vec<_>>().join(" "))
                .collect();
            writeln!(file, "{} {} | {}", d + 1, contest::contract(&game).replace(' ', "_"), rows.join(" | ")).unwrap();
        }
    }
    if let Some(plays) = plays {
        let mut file = std::fs::File::create(plays).unwrap();
        for (d, t) in &deals_played {
            let game: GameState<()> = serde_json::from_str(&deals[*d]).unwrap();
            let tables: Vec<Vec<serde_json::Value>> = t
                .iter()
                .map(|row| {
                    row.iter()
                        .map(|x| match x {
                            None => serde_json::Value::Null,
                            Some((tricks, cards)) => serde_json::json!({
                                "tricks": tricks,
                                "play": cards.iter().map(|&c| contest::card_text(c)).collect::<Vec<_>>().join(" "),
                            }),
                        })
                        .collect()
                })
                .collect();
            let seats = [robot::Seat::North, robot::Seat::East, robot::Seat::South, robot::Seat::West];
            let line = serde_json::json!({
                "board": d + 1,
                "dealer": format!("{:?}", game.dealer),
                "hands": seats.iter().map(|&s| (format!("{s:?}"), serde_json::Value::from(contest::hand_text(game.hands[s])))).collect::<serde_json::Map<String, serde_json::Value>>(),
                "auction": game.bids.iter().map(|&b| contest::call_text(b)).collect::<Vec<_>>(),
                "declarer": format!("{:?}", game.find_declarer().unwrap()),
                "contract": contest::contract(&game),
                "entries": names,
                "tables": tables,
            });
            writeln!(file, "{line}").unwrap();
        }
    }
    let tables: Vec<Vec<Vec<Option<usize>>>> =
        deals_played.iter().map(|(_, t)| t.iter().map(|row| row.iter().map(|x| x.as_ref().map(|x| x.0)).collect()).collect()).collect();
    let scores = contest::matchpoints(&tables);
    let stats = |x: &[f64]| {
        if x.len() < 2 {
            return (100.0 * x.iter().sum::<f64>() / x.len().max(1) as f64, f64::NAN);
        }
        let m = x.iter().sum::<f64>() / x.len() as f64;
        let v = x.iter().map(|y| (y - m).powi(2)).sum::<f64>() / (x.len() as f64 - 1.0);
        (100.0 * m, 100.0 * (v / x.len() as f64).sqrt())
    };
    let total = |e: usize| {
        let (d, f) = &scores[e];
        (stats(d).0 + stats(f).0) / 2.0
    };
    // The mean of the declarer's tricks at the tables of an entry.
    let mean = |cells: Vec<Option<usize>>| {
        let cells: Vec<usize> = cells.into_iter().flatten().collect();
        cells.iter().sum::<usize>() as f64 / cells.len().max(1) as f64
    };
    println!("{} deals, seed {seed}, {} entries, in {:.1?}", tables.len(), n, started.elapsed());
    println!("{:<12} {:>8} {:>16} {:>16} {:>9} {:>9} {:>6} {:>10}", "entry", "total %", "declarer %", "defence %", "decl tr", "def tr", "fouls", "ms/card");
    let mut order: Vec<usize> = (0..n).collect();
    order.sort_by(|&x, &y| total(y).partial_cmp(&total(x)).unwrap());
    for e in order {
        let (d, f) = (stats(&scores[e].0), stats(&scores[e].1));
        let decl = mean(tables.iter().flat_map(|t| t[e].clone()).collect());
        let def = mean(tables.iter().flat_map(|t| t.iter().map(|row| row[e]).collect::<Vec<_>>()).collect());
        println!(
            "{:<12} {:>8.2} {:>9.2} ±{:>4.2} {:>9.2} ±{:>4.2} {:>9.3} {:>9.3} {:>6} {:>10.3}",
            names[e],
            total(e),
            d.0,
            d.1,
            f.0,
            f.1,
            decl,
            def,
            fouls[e],
            time[e].as_secs_f64() * 1000.0 / asks[e].max(1) as f64
        );
    }
}
