//! Plays the fast-training contest (see `robot::contest`) and scores it by
//! matchpoints.
//!
//! ```text
//! contest-referee ENTRIES [--deals 2000] [--seed 1] [--workers 8] [--out FILE]
//! ```
//!
//! `ENTRIES` has a line for each entry: its name and then the command that
//! runs its player, such as `big target/release/contest-player m.txt m.txt
//! m.txt`, the words separated by spaces.  Each worker runs a player of every
//! entry and plays its share of the deals, every deal at a table for each
//! ordered pair of entries, one declaring and one defending.  A player that
//! gives a card that is not legal, or no card, has the lowest legal card
//! played for it, which is counted as a foul.  With `--out`, the tricks of
//! every table are written to `FILE`, a line for each deal.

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
    input: ChildStdin,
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
        Process { child, input, output }
    }

    /// The card that the player chooses in `game`, if it gives one.
    fn ask(&mut self, game: &GameState<()>) -> Option<bridge_deck::Card> {
        writeln!(self.input, "{}", serde_json::to_string(game).unwrap()).ok()?;
        self.input.flush().ok()?;
        let mut line = String::new();
        self.output.read_line(&mut line).ok()?;
        serde_json::from_str(line.trim()).ok()
    }
}

impl Drop for Process {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// What a worker found: for each of its deals, the deal's number and the
/// declarer's tricks at each table; and for each entry, its fouls and the
/// time it took to choose, and how many cards it was asked for.
type Found = (Vec<(usize, Vec<Vec<usize>>)>, Vec<usize>, Vec<Duration>, Vec<usize>);

fn main() {
    let mut args = std::env::args().skip(1);
    let mut entries_file = None;
    let (mut count, mut seed, mut workers, mut out) = (2000, 1u64, 8, None);
    while let Some(arg) = args.next() {
        let mut value = || args.next().unwrap_or_else(|| panic!("{arg} needs a value"));
        match arg.as_str() {
            "--deals" => count = value().parse().unwrap(),
            "--seed" => seed = value().parse().unwrap(),
            "--workers" => workers = value().parse().unwrap(),
            "--out" => out = Some(value()),
            _ => entries_file = Some(arg),
        }
    }
    let entries_file = entries_file.expect("usage: contest-referee ENTRIES [--deals N] [--seed S] [--workers W] [--out FILE]");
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
    let started = Instant::now();
    let deals: Vec<String> = contest::deals(seed, count).iter().map(|g| serde_json::to_string(g).unwrap()).collect();
    eprintln!("{} deals bid in {:.1?}", deals.len(), started.elapsed());
    let found: Vec<Found> = std::thread::scope(|scope| {
        let handles: Vec<_> = (0..workers)
            .map(|w| {
                let (entries, deals) = (&entries, &deals);
                scope.spawn(move || {
                    let mut players: Vec<Process> = entries.iter().map(|(_, command)| Process::spawn(command)).collect();
                    let mut fouls = vec![0; n];
                    let mut time = vec![Duration::ZERO; n];
                    let mut asks = vec![0; n];
                    let mut results = Vec::new();
                    for d in (w..deals.len()).step_by(workers) {
                        let mut tricks = vec![vec![0; n]; n];
                        for (a, row) in tricks.iter_mut().enumerate() {
                            for (b, result) in row.iter_mut().enumerate() {
                                let mut rng = StdRng::seed_from_u64(seed.wrapping_mul(1_000_003) + (d * n * n + a * n + b) as u64);
                                let mut game: GameState<()> = serde_json::from_str(&deals[d]).unwrap();
                                let declarer = game.find_declarer().unwrap();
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
                                    game.play(card);
                                }
                                *result = contest::declarer_tricks(&game);
                            }
                        }
                        results.push((d, tricks));
                    }
                    (results, fouls, time, asks)
                })
            })
            .collect();
        handles.into_iter().map(|h| h.join().unwrap()).collect()
    });
    let mut tricks: Vec<(usize, Vec<Vec<usize>>)> = found.iter().flat_map(|f| f.0.clone()).collect();
    tricks.sort_by_key(|t| t.0);
    let fouls: Vec<usize> = (0..n).map(|e| found.iter().map(|f| f.1[e]).sum()).collect();
    let time: Vec<Duration> = (0..n).map(|e| found.iter().map(|f| f.2[e]).sum()).collect();
    let asks: Vec<usize> = (0..n).map(|e| found.iter().map(|f| f.3[e]).sum()).collect();
    if let Some(out) = out {
        let mut file = std::fs::File::create(out).unwrap();
        writeln!(file, "# board contract, then the declarer's tricks, a row for each declaring entry, in the order: {}", entries.iter().map(|e| e.0.as_str()).collect::<Vec<_>>().join(" ")).unwrap();
        for (d, t) in &tricks {
            let game: GameState<()> = serde_json::from_str(&deals[*d]).unwrap();
            let rows: Vec<String> = t.iter().map(|row| row.iter().map(|x| x.to_string()).collect::<Vec<_>>().join(" ")).collect();
            writeln!(file, "{} {} | {}", d + 1, contest::contract(&game).replace(' ', "_"), rows.join(" | ")).unwrap();
        }
    }
    let tables: Vec<Vec<Vec<usize>>> = tricks.into_iter().map(|t| t.1).collect();
    let scores = contest::matchpoints(&tables);
    let stats = |x: &[f64]| {
        let m = x.iter().sum::<f64>() / x.len() as f64;
        let v = x.iter().map(|y| (y - m).powi(2)).sum::<f64>() / (x.len() as f64 - 1.0);
        (100.0 * m, 100.0 * (v / x.len() as f64).sqrt())
    };
    println!("{} deals, seed {seed}, {} entries, in {:.1?}", tables.len(), n, started.elapsed());
    println!("{:<12} {:>16} {:>16} {:>16} {:>9} {:>9} {:>6} {:>10}", "entry", "total %", "declarer %", "defence %", "decl tr", "def tr", "fouls", "ms/card");
    let mut order: Vec<usize> = (0..n).collect();
    let total = |e: usize| {
        let (d, f) = &scores[e];
        d.iter().zip(f).map(|(x, y)| (x + y) / 2.0).collect::<Vec<f64>>()
    };
    order.sort_by(|&x, &y| stats(&total(y)).0.partial_cmp(&stats(&total(x)).0).unwrap());
    for e in order {
        let (t, d, f) = (stats(&total(e)), stats(&scores[e].0), stats(&scores[e].1));
        let decl = tables.iter().map(|t| t[e].iter().sum::<usize>() as f64 / n as f64).sum::<f64>() / tables.len() as f64;
        let def = tables.iter().map(|t| t.iter().map(|row| row[e]).sum::<usize>() as f64 / n as f64).sum::<f64>() / tables.len() as f64;
        println!(
            "{:<12} {:>9.2} ±{:>4.2} {:>9.2} ±{:>4.2} {:>9.2} ±{:>4.2} {:>9.3} {:>9.3} {:>6} {:>10.3}",
            entries[e].0, t.0, t.1, d.0, d.1, f.0, f.1, decl, def, fouls[e], time[e].as_secs_f64() * 1000.0 / asks[e].max(1) as f64
        );
    }
}
